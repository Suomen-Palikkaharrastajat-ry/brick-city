module SimTest exposing (suite)

{-| Sim mode phase 2: the clock, the budget, saving and loading, and the
flows from the main menu to a Sim city (`City.Sim`, `Main`, `Pages.Build`).
-}

import City.Economy as Economy
import City.Persistence as Persistence
import City.Sim as Sim
import City.Templates as Templates exposing (CityPreset(..))
import City.Types exposing (ElementCategory(..), GameMode(..), RoomConnection(..), RoomRole(..), SimRules, SimSpeed(..), SimState, ViewMode(..))
import Dict
import Expect
import I18n exposing (Language(..))
import Json.Encode as Encode
import Main exposing (Flags, Model, Msg(..))
import Pages.Build as Build
import Pages.CityView as CityView
import Test exposing (Test, describe, test)


baseFlags : Flags
baseFlags =
    { savedAudioMuted = True
    , savedCityJson = ""
    , savedCitySavedAt = 0
    , initialRoomId = ""
    , ldrawBase = "/raw"
    , ldrawFallbackBase = "/raw"
    , initialHash = ""
    , predecodedInitialBytes = Nothing
    , language = "fi"
    , supportsPointerEvents = True
    , baseUrl = "https://kaupunki.palikkaharrastajat.fi/"
    , coarsePointer = False
    , qualityMode = "auto"
    , qualityTier = "high"
    , devicePixelRatio = 1.0
    , safeMode = False
    }


run : List Msg -> Model -> Model
run msgs model =
    List.foldl (\msg m -> Tuple.first (Main.update msg m)) model msgs


{-| A new, empty Sim city with lot (0, 0) selected.
-}
newSimCity : Model
newSimCity =
    Tuple.first (Main.init baseFlags)
        |> run [ MenuSetSimMode True, MenuPickPreset BlankCanvas, StartNewCity ]
        |> (\m -> { m | selectedLot = Just { row = 0, col = 0 } })


withFunds : Int -> Model -> Model
withFunds funds model =
    let
        city =
            model.city
    in
    case city.mode of
        Sim state ->
            { model | city = { city | mode = Sim { state | funds = funds } } }

        Sandbox ->
            model


fundsOf : Model -> Maybe Int
fundsOf model =
    Sim.simState model.city |> Maybe.map .funds


{-| `seconds` of animation frames (frames are capped at 50 ms).
-}
frames : Float -> List Msg
frames seconds =
    List.repeat (round (seconds / 0.05)) (AnimationTick 50)


state0 : SimState
state0 =
    Sim.newState


emptyCity : Language -> City.Types.CityGrid
emptyCity lang =
    Templates.cityFromPreset lang BlankCanvas "Testi" 4


suite : Test
suite =
    describe "Sim mode"
        [ describe "clock"
            [ test "one month passes every 4 s at normal speed" <|
                \_ ->
                    Sim.runClock 4.0 0 (emptyCity Fi) state0
                        |> (\r -> ( r.months, r.state.month ))
                        |> Expect.equal ( 1, 1 )
            , test "nothing passes while paused" <|
                \_ ->
                    Sim.runClock 60 0 (emptyCity Fi) { state0 | speed = Paused }
                        |> .months
                        |> Expect.equal 0
            , test "2× speed takes 2 s per month" <|
                \_ ->
                    Sim.runClock 2.0 0 (emptyCity Fi) { state0 | speed = Fast }
                        |> .months
                        |> Expect.equal 1
            , test "time below a month is carried over" <|
                \_ ->
                    Sim.runClock 3.0 0 (emptyCity Fi) state0
                        |> (\r -> ( r.months, r.carry ))
                        |> Expect.equal ( 0, 3.0 )
            , test "a month records the budget in history" <|
                \_ ->
                    Sim.step (emptyCity Fi) { state0 | funds = 1234 }
                        |> .history
                        |> Expect.equal [ 1234 ]
            , test "month 13 is January of year 2" <|
                \_ ->
                    { state0 | month = 12 }
                        |> (\s -> ( Sim.monthOfYear s, Sim.year s ))
                        |> Expect.equal ( 1, 2 )
            ]
        , describe "charging"
            [ test "spending within the budget goes through" <|
                \_ ->
                    case Sim.tryCharge 500 state0 of
                        Sim.Charged s ->
                            Expect.equal (Sim.config.startingFunds - 500) s.funds

                        Sim.CannotAfford _ ->
                            Expect.fail "expected the charge to go through"
            , test "spending more than the budget is refused" <|
                \_ ->
                    Sim.tryCharge 50 { state0 | funds = 10 }
                        |> Expect.equal (Sim.CannotAfford { cost = 50, funds = 10 })
            , test "a refund goes through even when broke" <|
                \_ ->
                    case Sim.tryCharge -20 { state0 | funds = 0 } of
                        Sim.Charged s ->
                            Expect.equal 20 s.funds

                        Sim.CannotAfford _ ->
                            Expect.fail "expected the refund"
            ]
        , describe "saving and loading"
            [ test "a Sim city round-trips through JSON" <|
                \_ ->
                    let
                        city =
                            emptyCity Fi
                                |> (\c ->
                                        { c
                                            | mode =
                                                Sim
                                                    { state0
                                                        | funds = 777
                                                        , month = 14
                                                        , speed = Fastest
                                                        , history = [ 800, 790 ]
                                                        , lots = Dict.fromList [ ( ( 1, 2 ), { category = Residential, occupants = 9 } ) ]
                                                        , demand = { residential = 0.5, commercial = -0.25, industrial = 1 }
                                                        , lastIncome = 12
                                                        , lastUpkeep = 4
                                                    }
                                        }
                                   )
                    in
                    Persistence.encodeCityJson city
                        |> Persistence.decodeCityJson
                        |> Result.map .mode
                        |> Expect.equal (Ok city.mode)
            , test "a free-build city has no sim field and loads as Sandbox" <|
                \_ ->
                    let
                        json =
                            Persistence.encodeCityJson (emptyCity Fi)
                    in
                    Expect.all
                        [ \_ -> Expect.equal False (String.contains "\"sim\"" json)
                        , \_ -> Expect.equal (Ok Sandbox) (Result.map .mode (Persistence.decodeCityJson json))
                        ]
                        ()
            ]
        , describe "playing"
            [ test "a new Sim city starts on 4×4 with the starting budget" <|
                \_ ->
                    Tuple.first (Main.init baseFlags)
                        |> run [ MenuPickGridSize 8, MenuSetSimMode True, StartNewCity ]
                        |> (\m -> ( m.city.cols, fundsOf m ))
                        |> Expect.equal ( 4, Just Sim.config.startingFunds )
            , test "a free-build city has no budget" <|
                \_ ->
                    Tuple.first (Main.init baseFlags)
                        |> run [ StartNewCity ]
                        |> fundsOf
                        |> Expect.equal Nothing
            , test "stamping a template charges its brick value" <|
                \_ ->
                    newSimCity
                        |> run [ StampTemplate Templates.microHouse ]
                        |> fundsOf
                        |> Expect.equal (Just (Sim.config.startingFunds - Economy.documentCost Templates.microHouse.document))
            , test "a template the city can't afford is not placed" <|
                \_ ->
                    newSimCity
                        |> withFunds 10
                        |> run [ StampTemplate Templates.microHouse ]
                        |> (\m -> ( Dict.member ( 0, 0 ) m.city.lots, fundsOf m, m.toast /= Nothing ))
                        |> Expect.equal ( False, Just 10, True )
            , test "clearing a lot refunds half its value" <|
                \_ ->
                    let
                        price =
                            Economy.documentCost Templates.microHouse.document
                    in
                    newSimCity
                        |> run [ StampTemplate Templates.microHouse, ClearSelectedLot ]
                        |> fundsOf
                        |> Expect.equal (Just (Sim.config.startingFunds - price + price // 2))
            , test "the grid of a Sim city can't be resized" <|
                \_ ->
                    newSimCity
                        |> run [ ResizeGrid 6 ]
                        |> (\m -> m.city.cols)
                        |> Expect.equal 4
            , test "months pass on the city page" <|
                \_ ->
                    newSimCity
                        |> run (frames 8.5)
                        |> (\m -> Sim.simState m.city |> Maybe.map .month)
                        |> Expect.equal (Just 2)
            , test "the clock stops in the editor" <|
                \_ ->
                    newSimCity
                        |> run (EditSelectedLot :: frames 8.5)
                        |> (\m -> ( m.viewMode, Sim.simState m.city |> Maybe.map .month ))
                        |> Expect.equal ( LotEditorPage, Just 0 )
            , test "pausing stops the clock" <|
                \_ ->
                    newSimCity
                        |> run (SetSimSpeed Paused :: frames 8.5)
                        |> (\m -> Sim.simState m.city |> Maybe.map .month)
                        |> Expect.equal (Just 0)
            , test "the editor refuses to save an edit the city can't afford" <|
                \_ ->
                    newSimCity
                        |> withFunds 5
                        |> run
                            [ EditSelectedLot
                            , BuildMsg (Build.ApplyTemplate Templates.microHouse)
                            , BuildMsg Build.Finish
                            ]
                        |> (\m -> ( m.viewMode, Dict.member ( 0, 0 ) m.city.lots, fundsOf m ))
                        |> Expect.equal ( LotEditorPage, False, Just 5 )
            , test "saving from the editor charges the edit" <|
                \_ ->
                    newSimCity
                        |> run
                            [ EditSelectedLot
                            , BuildMsg (Build.ApplyTemplate Templates.microHouse)
                            , BuildMsg Build.Finish
                            ]
                        |> (\m -> ( m.viewMode, fundsOf m ))
                        |> Expect.equal ( CityPage, Just (Sim.config.startingFunds - Economy.documentCost Templates.microHouse.document) )
            ]
        , describe "opt-in Phase 4 rules"
            [ test "all optional Phase 4 rules default to False and Main Menu passes toggled rules into the new city" <|
                \_ ->
                    let
                        customRules : SimRules
                        customRules =
                            { landValue = True, bankruptcy = True, milestones = True, rezoningFee = True }

                        m =
                            Tuple.first (Main.init baseFlags)
                                |> run [ MenuSetSimMode True, MenuSetSimRules customRules, MenuPickPreset BlankCanvas, StartNewCity ]
                    in
                    Expect.all
                        [ \_ -> Expect.equal Sim.defaultRules { landValue = False, bankruptcy = False, milestones = False, rezoningFee = False }
                        , \_ -> Expect.equal (Just customRules) (Sim.simState m.city |> Maybe.map .rules)
                        ]
                        ()
            , test "bankruptcy triggers after 6 consecutive months in debt when enabled, freezes step, and clears on loan" <|
                \_ ->
                    let
                        bankruptcyRules =
                            { landValue = False, bankruptcy = True, milestones = False, rezoningFee = False }

                        roadCity =
                            Templates.cityFromPreset Fi BlankCanvas "Debt" 4
                                |> (\c -> { c | lots = Dict.fromList [ ( ( 0, 0 ), Templates.elementFromTemplate Fi 1 "t" 0 Templates.straightRoad ) ] })

                        stepN n s =
                            List.foldl (\_ acc -> Sim.step roadCity acc) s (List.range 1 n)

                        inDebt =
                            Sim.newStateWithRules bankruptcyRules
                                |> (\s -> { s | funds = -10 })
                                |> stepN 6

                        afterFreeze =
                            Sim.step roadCity inDebt

                        rescued =
                            Sim.takeBailoutLoan inDebt

                        disabledInDebt =
                            Sim.newState
                                |> (\s -> { s | funds = -10 })
                                |> stepN 8
                    in
                    Expect.all
                        [ \_ -> Expect.equal True inDebt.bankrupt
                        , \_ -> Expect.equal 6 inDebt.monthsInDebt
                        , \_ -> Expect.equal Paused inDebt.speed
                        , \_ -> Expect.equal inDebt.month afterFreeze.month
                        , \_ -> Expect.equal False rescued.bankrupt
                        , \_ -> Expect.equal 0 rescued.monthsInDebt
                        , \_ -> Expect.equal Sim.config.bailoutLoan rescued.funds
                        , \_ -> Expect.equal False disabledInDebt.bankrupt
                        ]
                        ()
            , test "positive month resets monthsInDebt" <|
                \_ ->
                    let
                        bankruptcyRules =
                            { landValue = False, bankruptcy = True, milestones = False, rezoningFee = False }

                        empty =
                            emptyCity Fi

                        recovered =
                            Sim.newStateWithRules bankruptcyRules
                                |> (\s -> { s | funds = 10, monthsInDebt = 4 })
                                |> Sim.step empty
                    in
                    Expect.equal ( 0, False ) ( recovered.monthsInDebt, recovered.bankrupt )
            , test "milestones award bonus once, unlock larger grid, and grow the city when enabled" <|
                \_ ->
                    let
                        msRules =
                            { landValue = False, bankruptcy = False, milestones = True, rezoningFee = False }

                        m0 =
                            Tuple.first (Main.init baseFlags)
                                |> run [ MenuSetSimMode True, MenuSetSimRules msRules, MenuPickPreset BlankCanvas, StartNewCity ]

                        houseLots =
                            List.range 0 3
                                |> List.map (\c -> ( ( 1, c ), Templates.elementFromTemplate Fi (c + 10) "t" 0 Templates.highRise ))
                                |> List.map (\( k, el ) -> ( k, { el | category = Residential } ))
                                |> List.append
                                    (List.range 0 3
                                        |> List.map (\c -> ( ( 0, c ), Templates.elementFromTemplate Fi c "t" 0 Templates.straightRoad ))
                                    )
                                |> Dict.fromList

                        msCity =
                            let
                                c0 =
                                    m0.city
                            in
                            { c0 | lots = houseLots }

                        stateReady =
                            Sim.newStateWithRules msRules
                                |> (\s ->
                                        { s
                                            | lots =
                                                List.range 0 3
                                                    |> List.map (\c -> ( ( 1, c ), { category = Residential, occupants = 30 } ))
                                                    |> Dict.fromList
                                        }
                                   )

                        afterOne =
                            Sim.step msCity stateReady

                        afterTwo =
                            Sim.step msCity afterOne
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ "town" ] afterOne.reachedMilestones
                        , \_ -> Expect.equal [ "town" ] afterTwo.reachedMilestones
                        , \_ -> Expect.equal 5 (Sim.maxUnlockedGridSize afterOne)
                        , \_ -> Expect.equal 4 (Sim.maxUnlockedGridSize (Sim.step msCity { stateReady | rules = Sim.defaultRules }))
                        , \_ -> Expect.equal (afterOne.funds - afterOne.lastIncome + afterOne.lastUpkeep - stateReady.funds) 500
                        ]
                        ()
            , test "rezoning fee charges only when changing a built lot's category and rule is enabled" <|
                \_ ->
                    let
                        rzRules =
                            { landValue = False, bankruptcy = False, milestones = False, rezoningFee = True }

                        m0 =
                            Tuple.first (Main.init baseFlags)
                                |> run [ MenuSetSimMode True, MenuSetSimRules rzRules, MenuPickPreset BlankCanvas, StartNewCity ]
                                |> (\m -> { m | selectedLot = Just { row = 0, col = 0 } })
                                |> run [ StampTemplate Templates.microHouse ]

                        fundsAfterStamp =
                            fundsOf m0 |> Maybe.withDefault 0

                        afterRezone =
                            m0
                                |> run
                                    [ EditSelectedLot
                                    , BuildMsg (Build.CategoryChanged Commercial)
                                    , BuildMsg Build.Finish
                                    ]

                        afterSameZone =
                            m0
                                |> run
                                    [ EditSelectedLot
                                    , BuildMsg Build.Finish
                                    ]

                        disabledAfterRezone =
                            newSimCity
                                |> run [ StampTemplate Templates.microHouse ]
                                |> (\m ->
                                        let
                                            before =
                                                fundsOf m |> Maybe.withDefault 0

                                            after =
                                                m
                                                    |> run
                                                        [ EditSelectedLot
                                                        , BuildMsg (Build.CategoryChanged Commercial)
                                                        , BuildMsg Build.Finish
                                                        ]
                                        in
                                        ( before, fundsOf after |> Maybe.withDefault 0 )
                                   )
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Just (fundsAfterStamp - Sim.config.rezoningFee)) (fundsOf afterRezone)
                        , \_ -> Expect.equal (Just fundsAfterStamp) (fundsOf afterSameZone)
                        , \_ -> Expect.equal (Tuple.first disabledAfterRezone) (Tuple.second disabledAfterRezone)
                        ]
                        ()
            , test "legacy Phase 2/3 Sim JSON decodes cleanly with opt-in rules defaulted to False" <|
                \_ ->
                    let
                        legacyJson =
                            """{"cityName":"Old Sim","cols":4,"rows":4,"version":1,"lots":{},"sim":{"funds":1500,"month":3,"speed":"normal","history":[1500]}}"""
                    in
                    case Persistence.decodeCityJson legacyJson of
                        Ok city ->
                            case city.mode of
                                Sim s ->
                                    Expect.all
                                        [ \_ -> Expect.equal 1500 s.funds
                                        , \_ -> Expect.equal 3 s.month
                                        , \_ -> Expect.equal Sim.defaultRules s.rules
                                        , \_ -> Expect.equal [] s.popHistory
                                        , \_ -> Expect.equal 0 s.monthsInDebt
                                        , \_ -> Expect.equal False s.bankrupt
                                        , \_ -> Expect.equal [] s.reachedMilestones
                                        ]
                                        ()

                                Sandbox ->
                                    Expect.fail "expected Sim mode"

                        Err err ->
                            Expect.fail ("failed to decode legacy Sim JSON: " ++ Debug.toString err)
            ]
        , describe "Phase 5 multiplayer Sim mode"
            [ test "Sim city is no longer blocked from hosting a room" <|
                \_ ->
                    let
                        ( _, cmd ) =
                            newSimCity
                                |> Main.update HostRoom
                    in
                    Expect.notEqual Cmd.none cmd
            , test "guest clock does not advance locally" <|
                \_ ->
                    let
                        guestSim =
                            newSimCity
                                |> (\m ->
                                        let
                                            r =
                                                m.room
                                        in
                                        { m | room = { r | role = RoomGuest, status = Connected, roomId = "SIM123" } }
                                   )
                                |> run (frames 12.0)
                    in
                    Sim.simState guestSim.city
                        |> Maybe.map .month
                        |> Expect.equal (Just 0)
            , test "guest receiving a Sim snapshot keeps Sim mode and preserves camera on monthly updates" <|
                \_ ->
                    let
                        simCity =
                            newSimCity.city

                        encoded =
                            Persistence.encodeCityValue simCity

                        movedCam =
                            let
                                c =
                                    newSimCity.camera
                            in
                            { c | azimuth = 1.23 }

                        guest0 =
                            newSimCity
                                |> (\m ->
                                        let
                                            r =
                                                m.room
                                        in
                                        { m
                                            | room = { r | role = RoomGuest, status = Connected, roomId = "SIM123" }
                                            , camera = movedCam
                                        }
                                   )

                        updatedCity =
                            case simCity.mode of
                                Sim s ->
                                    { simCity | mode = Sim { s | month = 2, funds = 1888 } }

                                Sandbox ->
                                    simCity

                        afterSnap =
                            guest0
                                |> run [ RemoteSnapshotReceived (Persistence.encodeCityValue updatedCity) ]
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Just 1888) (fundsOf afterSnap)
                        , \_ -> Expect.equal (Just 2) (Sim.simState afterSnap.city |> Maybe.map .month)
                        , \_ -> Expect.within (Expect.Absolute 0.001) 1.23 afterSnap.camera.azimuth
                        , \_ -> Expect.notEqual (Encode.encode 0 encoded) ""
                        ]
                        ()
            , test "host charges shared budget on affordable guest RemoteLotUpdated and rejects unaffordable ones" <|
                \_ ->
                    let
                        host0 =
                            newSimCity
                                |> (\m ->
                                        let
                                            r =
                                                m.room
                                        in
                                        { m | room = { r | role = RoomHost, status = Connected, roomId = "SIM123" } }
                                   )

                        houseEl =
                            Templates.elementFromTemplate Fi 10 "Guest" 0 Templates.microHouse

                        houseCost =
                            Economy.documentCost houseEl.document

                        lotPayload =
                            Encode.object
                                [ ( "row", Encode.int 0 )
                                , ( "col", Encode.int 0 )
                                , ( "element", Persistence.encodeLotElement houseEl )
                                , ( "senderSlot", Encode.int 2 )
                                ]

                        afterAffordable =
                            host0
                                |> run [ RemoteLotUpdated lotPayload ]

                        poorHost =
                            host0 |> withFunds 10

                        afterUnaffordable =
                            poorHost
                                |> run [ RemoteLotUpdated lotPayload ]
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (Dict.member ( 0, 0 ) afterAffordable.city.lots)
                        , \_ -> Expect.equal (Just (Sim.config.startingFunds - houseCost)) (fundsOf afterAffordable)
                        , \_ -> Expect.equal False (Dict.member ( 0, 0 ) afterUnaffordable.city.lots)
                        , \_ -> Expect.equal (Just 10) (fundsOf afterUnaffordable)
                        ]
                        ()
            , test "ToggleSimMenu toggles dropdown, modal closes it, and clock keeps ticking while open" <|
                \_ ->
                    let
                        opened =
                            newSimCity |> run [ ToggleSimMenu ]

                        tickedWhileOpen =
                            opened |> run (frames 4.5)

                        afterModal =
                            opened |> run [ ToggleModal CityView.SimHistoryModal ]
                    in
                    Expect.all
                        [ \_ -> Expect.equal True opened.simMenuOpen
                        , \_ -> Expect.equal (Just 1) (Sim.simState tickedWhileOpen.city |> Maybe.map .month)
                        , \_ -> Expect.equal False afterModal.simMenuOpen
                        ]
                        ()
            ]
        ]

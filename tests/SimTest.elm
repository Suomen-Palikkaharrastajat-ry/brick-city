module SimTest exposing (suite)

{-| Sim mode phase 2: the clock, the budget, saving and loading, and the
flows from the main menu to a Sim city (`City.Sim`, `Main`, `Pages.Build`).
-}

import City.Economy as Economy
import City.Persistence as Persistence
import City.Sim as Sim
import City.Templates as Templates exposing (CityPreset(..))
import City.Types exposing (ElementCategory(..), GameMode(..), SimSpeed(..), SimState, ViewMode(..))
import Dict
import Expect
import I18n exposing (Language(..))
import Main exposing (Flags, Model, Msg(..))
import Pages.Build as Build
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
        ]

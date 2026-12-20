module ZonesTest exposing (suite)

{-| Sim mode phase 3: road access, capacity, demand, residents and jobs
moving in, taxes and upkeep (`City.Zones`, `City.Sim`).
-}

import City.Economy as Economy
import City.Sim as Sim
import City.Templates as Templates exposing (Template)
import City.Types exposing (CityGrid, ElementCategory(..), GameMode(..), SimState)
import City.Zones as Zones
import Dict
import Expect
import I18n exposing (Language(..))
import Main exposing (Flags, Model, Msg(..))
import Set
import Test exposing (Test, describe, test)


{-| A 4×4 city with the given templates placed at (row, col).
-}
cityWith : List ( ( Int, Int ), Template ) -> CityGrid
cityWith placed =
    let
        blank =
            Templates.blankCity "Testi" 4 4
    in
    { blank
        | lots =
            placed
                |> List.indexedMap (\i ( key, tmpl ) -> ( key, Templates.elementFromTemplate Fi i "testi" 0 tmpl ))
                |> Dict.fromList
    }


house : Template
house =
    Templates.microHouse


road : Template
road =
    Templates.straightRoad


{-| Run `n` months.
-}
months : Int -> CityGrid -> SimState -> SimState
months n city state =
    List.foldl (\_ s -> Sim.step city s) state (List.range 1 n)


capacityAt : ( Int, Int ) -> CityGrid -> Int
capacityAt key city =
    Dict.get key city.lots |> Maybe.map Zones.capacity |> Maybe.withDefault 0


occupantsAt : ( Int, Int ) -> CityGrid -> SimState -> Int
occupantsAt key city state =
    Dict.get key city.lots |> Maybe.map (Sim.occupantsOn state key) |> Maybe.withDefault 0


suite : Test
suite =
    describe "Sim zones"
        [ describe "road access"
            [ test "a house next to a road on the edge has access" <|
                \_ ->
                    Zones.hasRoadAccess (cityWith [ ( ( 0, 0 ), road ), ( ( 1, 0 ), house ) ]) ( 1, 0 )
                        |> Expect.equal True
            , test "a house next to an inner road with no link to the edge has none" <|
                \_ ->
                    Zones.hasRoadAccess (cityWith [ ( ( 1, 1 ), road ), ( ( 1, 2 ), house ) ]) ( 1, 2 )
                        |> Expect.equal False
            , test "an inner road linked to the edge through roads gives access" <|
                \_ ->
                    Zones.hasRoadAccess (cityWith [ ( ( 0, 1 ), road ), ( ( 1, 1 ), road ), ( ( 1, 2 ), house ) ]) ( 1, 2 )
                        |> Expect.equal True
            , test "a road touching only diagonally gives no access" <|
                \_ ->
                    Zones.hasRoadAccess (cityWith [ ( ( 0, 0 ), road ), ( ( 1, 1 ), house ) ]) ( 1, 1 )
                        |> Expect.equal False
            , test "roads and parks are not zones and need no access" <|
                \_ ->
                    Zones.roadAccessSet (cityWith [ ( ( 0, 0 ), road ), ( ( 0, 1 ), Templates.centralPark ) ])
                        |> Expect.equal Set.empty
            ]
        , describe "capacity and upkeep"
            [ test "a micro house holds residents" <|
                \_ -> capacityAt ( 0, 0 ) (cityWith [ ( ( 0, 0 ), house ) ]) |> Expect.greaterThan 0
            , test "a taller building holds more than a micro house" <|
                \_ ->
                    capacityAt ( 0, 0 ) (cityWith [ ( ( 0, 0 ), Templates.highRise ) ])
                        |> Expect.greaterThan (capacityAt ( 0, 0 ) (cityWith [ ( ( 0, 0 ), Templates.microHouse ) ]))
            , test "a road holds nobody" <|
                \_ -> capacityAt ( 0, 0 ) (cityWith [ ( ( 0, 0 ), road ) ]) |> Expect.equal 0
            , test "a road costs upkeep" <|
                \_ -> Sim.upkeepOf (cityWith [ ( ( 0, 0 ), road ), ( ( 0, 1 ), road ) ]) |> Expect.equal 4
            ]
        , describe "demand"
            [ test "an empty city wants residents and industry, not shops" <|
                \_ ->
                    Sim.computeDemand { residents = 0, shopJobs = 0, factoryJobs = 0 }
                        |> Expect.equal { residential = 1, commercial = 0, industrial = 1 }
            , test "residents with no jobs make residential demand fall below zero" <|
                \_ ->
                    (Sim.computeDemand { residents = 200, shopJobs = 0, factoryJobs = 0 }).residential
                        |> Expect.lessThan 0
            , test "residents make shops wanted" <|
                \_ ->
                    (Sim.computeDemand { residents = 100, shopJobs = 0, factoryJobs = 0 }).commercial
                        |> Expect.greaterThan 0
            ]
        , describe "months"
            [ test "residents move into a house with road access" <|
                \_ ->
                    let
                        city =
                            cityWith [ ( ( 0, 0 ), road ), ( ( 1, 0 ), house ) ]
                    in
                    occupantsAt ( 1, 0 ) city (months 3 city Sim.newState)
                        |> Expect.greaterThan 0
            , test "nobody moves into a house without road access" <|
                \_ ->
                    let
                        city =
                            cityWith [ ( ( 1, 1 ), house ) ]
                    in
                    occupantsAt ( 1, 1 ) city (months 6 city Sim.newState)
                        |> Expect.equal 0
            , test "a lot never holds more than its capacity" <|
                \_ ->
                    let
                        city =
                            cityWith [ ( ( 0, 0 ), road ), ( ( 1, 0 ), house ) ]
                    in
                    occupantsAt ( 1, 0 ) city (months 60 city Sim.newState)
                        |> Expect.atMost (capacityAt ( 1, 0 ) city)
            , test "residents leave a house whose road is removed" <|
                \_ ->
                    let
                        withRoad =
                            cityWith [ ( ( 0, 0 ), road ), ( ( 1, 0 ), house ) ]

                        filled =
                            months 6 withRoad Sim.newState

                        noRoad =
                            { withRoad | lots = Dict.remove ( 0, 0 ) withRoad.lots }
                    in
                    occupantsAt ( 1, 0 ) noRoad (months 6 noRoad filled)
                        |> Expect.equal 0
            , test "changing a lot's type starts its count from zero" <|
                \_ ->
                    let
                        city =
                            cityWith [ ( ( 0, 0 ), road ), ( ( 1, 0 ), house ) ]

                        filled =
                            months 6 city Sim.newState

                        rezoned =
                            { city | lots = Dict.update ( 1, 0 ) (Maybe.map (\el -> { el | category = Commercial })) city.lots }
                    in
                    occupantsAt ( 1, 0 ) rezoned filled
                        |> Expect.equal 0
            , test "a month books taxes minus upkeep" <|
                \_ ->
                    let
                        city =
                            cityWith [ ( ( 0, 0 ), road ), ( ( 1, 0 ), house ) ]

                        before =
                            months 4 city Sim.newState

                        after =
                            Sim.step city before
                    in
                    Expect.all
                        [ \_ -> Expect.equal (before.funds + after.lastIncome - after.lastUpkeep) after.funds
                        , \_ -> Expect.equal 2 after.lastUpkeep
                        , \_ -> Expect.greaterThan 0 after.lastIncome
                        ]
                        ()
            , test "upkeep can take the budget below zero" <|
                \_ ->
                    let
                        city =
                            cityWith [ ( ( 0, 0 ), road ) ]
                    in
                    (Sim.step city { newState0 | funds = 1 }).funds
                        |> Expect.equal -1
            ]
        , test "the city view's population is the Sim city's residents" <|
            \_ ->
                let
                    m0 =
                        Tuple.first (Main.init baseFlags)
                            |> run [ MenuSetSimMode True, MenuPickPreset Templates.BlankCanvas, StartNewCity ]

                    withLots =
                        { m0 | selectedLot = Just { row = 0, col = 0 } }
                            |> run [ StampTemplate road ]
                            |> (\m -> { m | selectedLot = Just { row = 1, col = 0 } })
                            |> run [ StampTemplate house ]
                            |> run (List.repeat 400 (AnimationTick 50))
                in
                Sim.simState withLots.city
                    |> Maybe.map (Sim.population withLots.city)
                    |> Maybe.withDefault 0
                    |> Expect.greaterThan 0
        , test "a house pays back its bricks within three years" <|
            \_ ->
                let
                    city =
                        cityWith [ ( ( 0, 0 ), road ), ( ( 1, 0 ), house ) ]

                    earned =
                        months 36 city Sim.newState
                            |> (\s -> s.funds - Sim.newState.funds + 36 * 2)
                in
                earned |> Expect.atLeast (Economy.documentCost house.document)
        , describe "land value and pollution (opt-in Phase 4)"
            [ test "parks and canals raise nearby residential land value" <|
                \_ ->
                    let
                        plain =
                            cityWith [ ( ( 0, 0 ), road ), ( ( 1, 0 ), house ) ]

                        nice =
                            cityWith
                                [ ( ( 0, 0 ), road )
                                , ( ( 1, 0 ), house )
                                , ( ( 1, 1 ), Templates.centralPark )
                                , ( ( 2, 0 ), Templates.waterfrontCanal )
                                ]
                    in
                    Expect.all
                        [ \_ -> Zones.landValueOf plain ( 1, 0 ) |> Expect.within (Expect.Absolute 0.001) 0.0
                        , \_ -> Zones.landValueOf nice ( 1, 0 ) |> Expect.greaterThan 0.4
                        ]
                        ()
            , test "industry pollutes nearby residential lots and lowers capacity when enabled" <|
                \_ ->
                    let
                        pollutedCity =
                            cityWith
                                [ ( ( 0, 0 ), road )
                                , ( ( 1, 0 ), house )
                                , ( ( 1, 1 ), Templates.industrialPlant )
                                ]

                        lvRules =
                            { landValue = True, bankruptcy = False, milestones = False, rezoningFee = False }

                        filledPlain =
                            months 24 pollutedCity Sim.newState

                        filledLV =
                            months 24 pollutedCity (Sim.newStateWithRules lvRules)
                    in
                    Expect.all
                        [ \_ -> Zones.pollutionOf pollutedCity ( 1, 0 ) |> Expect.within (Expect.Absolute 0.001) 0.35
                        , \_ -> Zones.landValueOf pollutedCity ( 1, 0 ) |> Expect.lessThan 0.0
                        , \_ ->
                            occupantsAt ( 1, 0 ) pollutedCity filledLV
                                |> Expect.lessThan (occupantsAt ( 1, 0 ) pollutedCity filledPlain)
                        ]
                        ()
            , test "land value raises tax income only when enabled" <|
                \_ ->
                    let
                        city =
                            cityWith
                                [ ( ( 0, 0 ), road )
                                , ( ( 1, 0 ), house )
                                , ( ( 1, 1 ), Templates.centralPark )
                                ]

                        lvRules =
                            { landValue = True, bankruptcy = False, milestones = False, rezoningFee = False }

                        seeded lots =
                            Dict.fromList [ ( ( 1, 0 ), { category = Residential, occupants = lots } ) ]

                        plainState =
                            Sim.newState |> (\s -> { s | lots = seeded 20 })

                        lvState =
                            Sim.newStateWithRules lvRules |> (\s -> { s | lots = seeded 20 })
                    in
                    Sim.taxesFor city lvState |> Expect.greaterThan (Sim.taxesFor city plainState)
            , test "commercial lots earn land value bonus from adjacent residential lots" <|
                \_ ->
                    let
                        alone =
                            cityWith [ ( ( 0, 0 ), road ), ( ( 1, 0 ), Templates.highRise ) ]

                        nearHomes =
                            cityWith
                                [ ( ( 0, 0 ), road )
                                , ( ( 1, 0 ), Templates.highRise )
                                , ( ( 1, 1 ), house )
                                ]
                    in
                    Zones.landValueOf nearHomes ( 1, 0 )
                        |> Expect.greaterThan (Zones.landValueOf alone ( 1, 0 ))
            ]
        ]


newState0 : SimState
newState0 =
    Sim.newState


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

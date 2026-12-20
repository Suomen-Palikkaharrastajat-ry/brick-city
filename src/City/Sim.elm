module City.Sim exposing
    ( Charge(..)
    , Totals
    , computeDemand
    , config
    , emptyLotDocument
    , isSim
    , lotChangeCost
    , monthOfYear
    , newState
    , occupantsOn
    , population
    , runClock
    , simState
    , speedFactor
    , speedFromString
    , speedToString
    , step
    , taxes
    , totals
    , tryCharge
    , upkeepOf
    , year
    )

{-| Sim mode: the city's budget and monthly clock.

Phases 2 and 3 of `docs/sim-mode-plan.md`. Building costs nupit (see
`City.Economy`) and months pass while the city view is open. Each month,
residents and jobs move into or out of zone lots that touch a connected road
(`City.Zones`) following the RCI demand, taxes come in, and roads and services
cost upkeep.

All functions are pure; `Main` feeds the clock with frame deltas.

-}

import City.Economy as Economy
import City.Types exposing (CityGrid, Demand, ElementCategory, GameMode(..), LotElement, LotSim, SimSpeed(..), SimState)
import City.Zones as Zones exposing (Zone(..))
import Dict exposing (Dict)
import LDraw.Document as Document exposing (Document)
import Set


{-| Tunable numbers of Sim mode, kept in one place for balancing.
-}
config :
    { startingFunds : Int
    , monthSeconds : Float
    , historyLength : Int
    , simGridSize : Int
    , growthRate : Float
    , abandonRate : Float
    , baseResidentialDemand : Int
    , baseIndustrialDemand : Int
    , residentsPerShopJob : Int
    , taxPerResidentPct : Int
    , taxPerShopJobPct : Int
    , taxPerFactoryJobPct : Int
    }
config =
    { startingFunds = 2000
    , monthSeconds = 4.0
    , historyLength = 120
    , simGridSize = 4

    -- Share of a lot's capacity that moves in per month at full demand,
    -- and that leaves per month from a lot with no road access.
    , growthRate = 0.15
    , abandonRate = 0.25

    -- Newcomers and export industry that arrive even with no jobs or shops.
    , baseResidentialDemand = 20
    , baseIndustrialDemand = 10
    , residentsPerShopJob = 4

    -- Monthly tax per resident or job, in hundredths of a nuppi.
    , taxPerResidentPct = 25
    , taxPerShopJobPct = 40
    , taxPerFactoryJobPct = 30
    }


{-| State of a newly founded Sim city.
-}
newState : SimState
newState =
    { funds = config.startingFunds
    , month = 0
    , speed = Normal
    , history = []
    , lots = Dict.empty
    , demand = noDemand
    , lastIncome = 0
    , lastUpkeep = 0
    }


noDemand : Demand
noDemand =
    { residential = 0, commercial = 0, industrial = 0 }


{-| The Sim state of a city, if it is played in Sim mode.
-}
simState : CityGrid -> Maybe SimState
simState city =
    case city.mode of
        Sim state ->
            Just state

        Sandbox ->
            Nothing


{-| True for a Sim mode city.
-}
isSim : CityGrid -> Bool
isSim city =
    simState city /= Nothing


{-| How many game months pass per `config.monthSeconds` of real time.
-}
speedFactor : SimSpeed -> Float
speedFactor speed =
    case speed of
        Paused ->
            0

        Normal ->
            1

        Fast ->
            2

        Fastest ->
            4


{-| Stable identifier for saving.
-}
speedToString : SimSpeed -> String
speedToString speed =
    case speed of
        Paused ->
            "paused"

        Normal ->
            "normal"

        Fast ->
            "fast"

        Fastest ->
            "fastest"


{-| Parse a saved speed; anything unknown resumes at normal speed.
-}
speedFromString : String -> SimSpeed
speedFromString raw =
    case raw of
        "paused" ->
            Paused

        "fast" ->
            Fast

        "fastest" ->
            Fastest

        _ ->
            Normal


{-| Year of the city, starting from 1.
-}
year : SimState -> Int
year state =
    state.month // 12 + 1


{-| Month of the year, 1 = January.
-}
monthOfYear : SimState -> Int
monthOfYear state =
    modBy 12 state.month + 1


{-| Residents and jobs of the city, counted from `SimState.lots`.
-}
type alias Totals =
    { residents : Int
    , shopJobs : Int
    , factoryJobs : Int
    }


{-| Residents, shop jobs and factory jobs now, counting only lots that are
still the type they were filled as.
-}
totals : CityGrid -> SimState -> Totals
totals city state =
    city.lots
        |> Dict.foldl
            (\key el acc ->
                let
                    n =
                        occupantsOn state key el
                in
                case Zones.zoneOf el of
                    Just ResidentialZone ->
                        { acc | residents = acc.residents + n }

                    Just CommercialZone ->
                        { acc | shopJobs = acc.shopJobs + n }

                    Just IndustrialZone ->
                        { acc | factoryJobs = acc.factoryJobs + n }

                    Nothing ->
                        acc
            )
            { residents = 0, shopJobs = 0, factoryJobs = 0 }


{-| Residents or jobs on a lot, if the lot is still the type they were
counted for, and no more than it can hold.
-}
occupantsOn : SimState -> ( Int, Int ) -> LotElement -> Int
occupantsOn state key el =
    case Dict.get key state.lots of
        Just lotSim ->
            if lotSim.category == el.category then
                min (Zones.capacity el) lotSim.occupants

            else
                0

        Nothing ->
            0


{-| Residents of a Sim city.
-}
population : CityGrid -> SimState -> Int
population city state =
    (totals city state).residents


{-| RCI demand from the city's residents and jobs:

  - residential: jobs (plus newcomers) versus workers, half the residents
  - commercial: residents per shop job wanted versus shop jobs
  - industrial: shops' need for goods, unemployment and exports versus
    factory jobs

Each is (wanted - have) / (wanted + have), so it stays within -1..1.

-}
computeDemand : Totals -> Demand
computeDemand t =
    let
        workers =
            t.residents // 2

        jobs =
            t.shopJobs + t.factoryJobs

        unemployed =
            max 0 (workers - jobs)

        ratio wanted have =
            if wanted + have <= 0 then
                0

            else
                toFloat (wanted - have) / toFloat (wanted + have)
    in
    { residential = ratio (jobs + config.baseResidentialDemand) workers
    , commercial = ratio (t.residents // config.residentsPerShopJob) t.shopJobs
    , industrial = ratio (t.shopJobs // 2 + unemployed + config.baseIndustrialDemand) t.factoryJobs
    }


demandFor : Zone -> Demand -> Float
demandFor zone demand =
    case zone of
        ResidentialZone ->
            demand.residential

        CommercialZone ->
            demand.commercial

        IndustrialZone ->
            demand.industrial


{-| One lot's residents or jobs after a month: they move in or out with
demand, at least one at a time, and leave a lot without road access.
-}
nextOccupants : Bool -> Float -> Int -> Int -> Int
nextOccupants hasAccess demand cap current =
    let
        change =
            if not hasAccess then
                -(max 1 (ceiling (toFloat cap * config.abandonRate)))

            else if demand > 0.05 then
                max 1 (round (toFloat cap * config.growthRate * demand))

            else if demand < -0.05 then
                min -1 (round (toFloat cap * config.growthRate * demand))

            else
                0
    in
    clamp 0 cap (current + change)


{-| Monthly taxes of the city.
-}
taxes : Totals -> Int
taxes t =
    (t.residents
        * config.taxPerResidentPct
        + t.shopJobs
        * config.taxPerShopJobPct
        + t.factoryJobs
        * config.taxPerFactoryJobPct
    )
        // 100


{-| Monthly upkeep of the city's roads and services.
-}
upkeepOf : CityGrid -> Int
upkeepOf city =
    city.lots
        |> Dict.filter (\( r, c ) _ -> r >= 0 && c >= 0 && r < city.rows && c < city.cols)
        |> Dict.values
        |> List.map Zones.upkeep
        |> List.sum


{-| One game month: demand is worked out from the city as it is, residents
and jobs move in or out of each zone lot, then taxes come in and upkeep is
paid. Funds may go below zero from upkeep; the city then can't build.
-}
step : CityGrid -> SimState -> SimState
step city state =
    let
        demand =
            computeDemand (totals city state)

        access =
            Zones.roadAccessSet city

        nextLots : Dict ( Int, Int ) LotSim
        nextLots =
            city.lots
                |> Dict.toList
                |> List.filterMap
                    (\( key, el ) ->
                        Zones.zoneOf el
                            |> Maybe.map
                                (\zone ->
                                    ( key
                                    , { category = el.category
                                      , occupants =
                                            nextOccupants (Set.member key access)
                                                (demandFor zone demand)
                                                (Zones.capacity el)
                                                (occupantsOn state key el)
                                      }
                                    )
                                )
                    )
                |> Dict.fromList

        moved =
            { state | lots = nextLots }

        income =
            taxes (totals city moved)

        upkeep =
            upkeepOf city

        funds =
            state.funds + income - upkeep
    in
    { moved
        | month = state.month + 1
        , funds = funds
        , demand = demand
        , lastIncome = income
        , lastUpkeep = upkeep
        , history = List.take config.historyLength (funds :: state.history)
    }


{-| Advance the clock by `seconds` of real time. `elapsed` is the real time
already carried over from earlier frames; the result gives the new state, the
time to carry over, and how many months passed.
-}
runClock : Float -> Float -> CityGrid -> SimState -> { state : SimState, carry : Float, months : Int }
runClock seconds elapsed city state =
    let
        total =
            elapsed + seconds * speedFactor state.speed

        months =
            floor (total / config.monthSeconds)

        -- After a long pause in frames (a hidden tab), don't replay a year.
        cappedMonths =
            min 3 months
    in
    { state = List.foldl (\_ s -> step city s) state (List.range 1 cappedMonths)
    , carry = total - toFloat months * config.monthSeconds
    , months = cappedMonths
    }


{-| A lot with nothing on it: priced as nothing.
-}
emptyLotDocument : Document
emptyLotDocument =
    Document.parse ""


{-| Cost of replacing a lot's content: positive to pay, negative for a refund.
Rotating or moving bricks costs nothing.
-}
lotChangeCost : Maybe LotElement -> Maybe LotElement -> Int
lotChangeCost before after =
    let
        docOf =
            Maybe.map .document >> Maybe.withDefault emptyLotDocument
    in
    (Economy.rebuildCost (docOf before) (docOf after)).net


{-| Result of trying to spend money.
-}
type Charge
    = Charged SimState
    | CannotAfford { cost : Int, funds : Int }


{-| Spend `cost` nupit (or receive a refund when negative). Spending more than
the city has is refused; refunds always go through.
-}
tryCharge : Int -> SimState -> Charge
tryCharge cost state =
    if cost > 0 && cost > state.funds then
        CannotAfford { cost = cost, funds = state.funds }

    else
        Charged { state | funds = state.funds - cost }

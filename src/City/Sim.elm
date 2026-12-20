module City.Sim exposing
    ( Charge(..)
    , Milestone
    , Totals
    , computeDemand
    , config
    , defaultRules
    , emptyLotDocument
    , isSim
    , lotChangeCost
    , lotIncomeHundredths
    , maxUnlockedGridSize
    , monthOfYear
    , newState
    , newStateWithRules
    , newlyReachedMilestones
    , nextMilestone
    , occupantsOn
    , population
    , rezoningFeeFor
    , runClock
    , simState
    , speedFactor
    , speedFromString
    , speedToString
    , step
    , takeBailoutLoan
    , taxes
    , taxesFor
    , totalLotChangeCost
    , totals
    , tryCharge
    , upkeepOf
    , year
    )

{-| Sim mode: the city's budget and monthly clock.

Phases 2–5 of `docs/sim-mode-plan.md`. Building costs nupit (see
`City.Economy`) and months pass while the city view is open. Each month,
residents and jobs move into or out of zone lots that touch a connected road
(`City.Zones`) following the RCI demand, taxes come in, and roads and services
cost upkeep. Opt-in Phase 4 rules add land value/pollution effects, bankruptcy
with bailout loans, population milestones with grid unlocks, and rezoning fees.

All functions are pure; `Main` feeds the clock with frame deltas.

-}

import City.Economy as Economy
import City.Types exposing (CityGrid, Demand, ElementCategory, GameMode(..), LotElement, LotSim, SimRules, SimSpeed(..), SimState)
import City.Zones as Zones exposing (Zone(..))
import Dict exposing (Dict)
import LDraw.Document as Document exposing (Document)
import Set


{-| A population milestone that grants a one-off nupit bonus and optionally
unlocks a larger city grid size.
-}
type alias Milestone =
    { id : String
    , residents : Int
    , bonus : Int
    , unlockGridSize : Maybe Int
    }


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
    , rezoningFee : Int
    , bankruptcyMonths : Int
    , bailoutLoan : Int
    , milestones : List Milestone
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

    -- Opt-in Phase 4 rule tunables.
    , rezoningFee = 50
    , bankruptcyMonths = 6
    , bailoutLoan = 1000
    , milestones =
        [ { id = "town", residents = 100, bonus = 500, unlockGridSize = Just 5 }
        , { id = "city", residents = 300, bonus = 1000, unlockGridSize = Just 6 }
        , { id = "capital", residents = 750, bonus = 1500, unlockGridSize = Just 8 }
        , { id = "metropolis", residents = 1500, bonus = 2500, unlockGridSize = Nothing }
        ]
    }


{-| Default opt-in rules for a new Sim city: all Phase 4 rules off.
-}
defaultRules : SimRules
defaultRules =
    { landValue = False
    , bankruptcy = False
    , milestones = False
    , rezoningFee = False
    }


{-| State of a newly founded Sim city with the given opt-in rules.
-}
newStateWithRules : SimRules -> SimState
newStateWithRules rules =
    { funds = config.startingFunds
    , month = 0
    , speed = Normal
    , history = []
    , popHistory = []
    , lots = Dict.empty
    , demand = noDemand
    , lastIncome = 0
    , lastUpkeep = 0
    , rules = rules
    , monthsInDebt = 0
    , bankrupt = False
    , reachedMilestones = []
    }


{-| State of a newly founded Sim city with default (Phase 3) rules.
-}
newState : SimState
newState =
    newStateWithRules defaultRules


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


inGrid : CityGrid -> ( Int, Int ) -> Bool
inGrid city ( r, c ) =
    r >= 0 && c >= 0 && r < city.rows && c < city.cols


{-| Residents, shop jobs and factory jobs now, counting only in-grid lots that
are still the type they were filled as.
-}
totals : CityGrid -> SimState -> Totals
totals city state =
    city.lots
        |> Dict.foldl
            (\key el acc ->
                if not (inGrid city key) then
                    acc

                else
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


{-| Monthly tax contributed by one zone lot, in hundredths of a nuppi. When
`state.rules.landValue` is enabled, the amount scales with `Zones.landValueFactor`.
-}
lotIncomeHundredths : CityGrid -> SimState -> ( Int, Int ) -> LotElement -> Int
lotIncomeHundredths city state key el =
    let
        occ =
            occupantsOn state key el

        rawPct =
            case Zones.zoneOf el of
                Just ResidentialZone ->
                    occ * config.taxPerResidentPct

                Just CommercialZone ->
                    occ * config.taxPerShopJobPct

                Just IndustrialZone ->
                    occ * config.taxPerFactoryJobPct

                Nothing ->
                    0
    in
    if state.rules.landValue then
        round (toFloat rawPct * Zones.landValueFactor city key)

    else
        rawPct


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


{-| Monthly taxes of the city taking `state.rules.landValue` into account when
enabled. When disabled, matches `taxes (totals city state)` exactly.
-}
taxesFor : CityGrid -> SimState -> Int
taxesFor city state =
    if state.rules.landValue then
        (city.lots
            |> Dict.foldl
                (\key el acc ->
                    if inGrid city key then
                        acc + lotIncomeHundredths city state key el

                    else
                        acc
                )
                0
        )
            // 100

    else
        taxes (totals city state)


{-| Largest grid size unlocked by reached milestones, or `config.simGridSize`
when milestones are disabled.
-}
maxUnlockedGridSize : SimState -> Int
maxUnlockedGridSize state =
    if state.rules.milestones then
        config.milestones
            |> List.filter (\m -> List.member m.id state.reachedMilestones)
            |> List.filterMap .unlockGridSize
            |> List.foldl max config.simGridSize

    else
        config.simGridSize


{-| Milestones present in `after` that were not yet reached in `before`.
-}
newlyReachedMilestones : SimState -> SimState -> List Milestone
newlyReachedMilestones before after =
    config.milestones
        |> List.filter
            (\m ->
                List.member m.id after.reachedMilestones
                    && not (List.member m.id before.reachedMilestones)
            )


{-| Next milestone not yet reached, if any.
-}
nextMilestone : SimState -> Maybe Milestone
nextMilestone state =
    config.milestones
        |> List.filter (\m -> not (List.member m.id state.reachedMilestones))
        |> List.head


{-| Accept a bailout loan to clear bankruptcy and resume the city.
-}
takeBailoutLoan : SimState -> SimState
takeBailoutLoan state =
    { state
        | funds = max 0 state.funds + config.bailoutLoan
        , monthsInDebt = 0
        , bankrupt = False
        , speed = Normal
    }


{-| Monthly upkeep of the city's roads and services.
-}
upkeepOf : CityGrid -> Int
upkeepOf city =
    city.lots
        |> Dict.filter (\key _ -> inGrid city key)
        |> Dict.values
        |> List.map Zones.upkeep
        |> List.sum


{-| One game month: demand is worked out from the city as it is, residents
and jobs move in or out of each zone lot, then taxes come in and upkeep is
paid. Opt-in Phase 4 rules apply land value/pollution, milestones, and
bankruptcy checks. Funds may go below zero from upkeep; the city then can't build.
-}
step : CityGrid -> SimState -> SimState
step city state =
    if state.rules.bankruptcy && state.bankrupt then
        state

    else
        let
            demand =
                computeDemand (totals city state)

            access =
                Zones.roadAccessSet city

            nextLots : Dict ( Int, Int ) LotSim
            nextLots =
                city.lots
                    |> Dict.toList
                    |> List.filter (\( key, _ ) -> inGrid city key)
                    |> List.filterMap
                        (\( key, el ) ->
                            Zones.zoneOf el
                                |> Maybe.map
                                    (\zone ->
                                        let
                                            cap =
                                                Zones.capacity el

                                            current =
                                                occupantsOn state key el

                                            hasAccess =
                                                Set.member key access

                                            nextOcc =
                                                if state.rules.landValue then
                                                    let
                                                        lv =
                                                            Zones.landValueOf city key

                                                        effectiveCap =
                                                            if lv < 0 then
                                                                max 0 (round (toFloat cap * (1.0 + lv)))

                                                            else
                                                                cap

                                                        effectiveDemand =
                                                            demandFor zone demand + lv * 0.5
                                                    in
                                                    if current > effectiveCap then
                                                        max effectiveCap (current - max 1 (ceiling (toFloat cap * config.abandonRate)))

                                                    else
                                                        nextOccupants hasAccess effectiveDemand effectiveCap current

                                                else
                                                    nextOccupants hasAccess (demandFor zone demand) cap current
                                        in
                                        ( key
                                        , { category = el.category
                                          , occupants = nextOcc
                                          }
                                        )
                                    )
                        )
                    |> Dict.fromList

            moved =
                { state | lots = nextLots }

            income =
                taxesFor city moved

            upkeep =
                upkeepOf city

            pop =
                population city moved

            baseFunds =
                state.funds + income - upkeep

            earnedMilestones =
                if state.rules.milestones then
                    config.milestones
                        |> List.filter (\m -> pop >= m.residents && not (List.member m.id state.reachedMilestones))

                else
                    []

            milestoneBonus =
                earnedMilestones
                    |> List.map .bonus
                    |> List.sum

            nextReached =
                state.reachedMilestones ++ List.map .id earnedMilestones

            funds =
                baseFunds + milestoneBonus

            nextDebt =
                if state.rules.bankruptcy then
                    if funds < 0 then
                        state.monthsInDebt + 1

                    else
                        0

                else
                    0

            nextBankrupt =
                state.rules.bankruptcy && nextDebt >= config.bankruptcyMonths

            nextSpeed =
                if nextBankrupt then
                    Paused

                else
                    state.speed
        in
        { moved
            | month = state.month + 1
            , funds = funds
            , speed = nextSpeed
            , demand = demand
            , lastIncome = income
            , lastUpkeep = upkeep
            , history = List.take config.historyLength (funds :: state.history)
            , popHistory = List.take config.historyLength (pop :: state.popHistory)
            , monthsInDebt = nextDebt
            , bankrupt = nextBankrupt
            , reachedMilestones = nextReached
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


{-| Fixed rezoning fee charged when changing an existing built lot's category
and `state.rules.rezoningFee` is enabled.
-}
rezoningFeeFor : SimState -> Maybe LotElement -> Maybe LotElement -> Int
rezoningFeeFor state before after =
    if state.rules.rezoningFee then
        case ( before, after ) of
            ( Just oldEl, Just newEl ) ->
                if oldEl.category /= newEl.category then
                    config.rezoningFee

                else
                    0

            _ ->
                0

    else
        0


{-| Total cost of a lot change: brick delta/refund plus any applicable rezoning fee.
-}
totalLotChangeCost : SimState -> Maybe LotElement -> Maybe LotElement -> Int
totalLotChangeCost state before after =
    lotChangeCost before after + rezoningFeeFor state before after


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

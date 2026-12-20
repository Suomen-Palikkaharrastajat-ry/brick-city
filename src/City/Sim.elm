module City.Sim exposing
    ( Charge(..)
    , config
    , emptyLotDocument
    , isSim
    , lotChangeCost
    , monthOfYear
    , newState
    , runClock
    , simState
    , speedFactor
    , speedFromString
    , speedToString
    , step
    , tryCharge
    , year
    )

{-| Sim mode: the city's budget and monthly clock.

Phase 2 of `docs/sim-mode-plan.md`. Building costs nupit (see
`City.Economy`) and months pass while the city view is open. Taxes, upkeep
and demand arrive in phase 3; until then a month only moves the calendar and
records the budget history.

All functions are pure; `Main` feeds the clock with frame deltas.

-}

import City.Economy as Economy
import City.Types exposing (CityGrid, GameMode(..), LotElement, SimSpeed(..), SimState)
import LDraw.Document as Document exposing (Document)


{-| Tunable numbers of Sim mode, kept in one place for balancing.
-}
config :
    { startingFunds : Int
    , monthSeconds : Float
    , historyLength : Int
    , simGridSize : Int
    }
config =
    { startingFunds = 2000
    , monthSeconds = 4.0
    , historyLength = 120
    , simGridSize = 4
    }


{-| State of a newly founded Sim city.
-}
newState : SimState
newState =
    { funds = config.startingFunds
    , month = 0
    , speed = Normal
    , history = []
    }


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


{-| One game month. For now it only advances the calendar and records the
budget; income and upkeep come with zones in phase 3.
-}
step : CityGrid -> SimState -> SimState
step _ state =
    { state
        | month = state.month + 1
        , history = List.take config.historyLength (state.funds :: state.history)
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

# Plan: Sim mode (city economy game)

A second way to play Brick City, next to today's free build ("Sandbox"). In
Sim mode the city has a budget, every brick costs money, and buildable plots
are zoned **residential**, **commercial** or **industrial**. The player still
builds every building brick by brick; the simulation decides how well each
building does.

## Decisions

| Question | Choice |
|---|---|
| Who builds on a zoned plot | The player, in the brick editor, paying per brick |
| Plot types | R / C / I zones, plus roads, parks and canals as infrastructure |
| Time | Real time: one month every few seconds, with pause and speeds; paused while the editor is open |
| Multiplayer | Solo first. Shared rooms stay Sandbox until a later phase |

## What exists today

- `City.Types.ElementCategory` already has `Residential`, `Commercial`,
  `Industrial`, `Road`, `Park`, `Waterfront`, `Civic` and `Custom`.
- `City.Stats.computeStats` is a one-shot score: population from category, height
  and part count, road links by adjacency, green %. It has no time, money or
  interaction between lots.
- **Bug to fix first:** when a lot is saved from the editor,
  `Main.applyBuildOutcome` replaces the category with
  `Stats.inferCategory` (guessing from colours and height). It drops the
  category the template or editor carried (`Build.elementCategory`). Sim
  mode needs the zone to be the player's choice, so the saved category must be
  kept.
- `LDraw.Connectivity.knownCatalogPart` (in `brick-studio`) knows the stud
  footprint and height of every part in the editor's catalogue, so brick
  prices can be computed instead of typed in by hand.

## Game rules (first version)

### Money

- A Sim city starts with a budget, e.g. **5 000 mk** (the unit's name is open).
- **Brick price** = footprint in studs × height in plates, with a minimum of 1.
  A 1×1 plate costs 1, a 2×4 brick 24, and a 6×6 plate 36. Windows,
  transparent parts and special pieces (lamps, plants, cones) get a fixed
  extra charge. The `41539` baseplate is free.
- **Building or remodelling a lot** charges the difference: bricks added are paid in
  full, and bricks removed give 50 % back. The editor shows the running cost
  and the budget, and Save is disabled when the city can't afford it.
- **Zoning** an empty plot costs a small fixed fee; **roads** have a build
  cost and a monthly upkeep; **parks** cost upkeep.
- **Monthly income** comes from taxes: one rate for residents and one for
  businesses, adjustable later; fixed rates in v1.
- **Bankruptcy**: below zero the player can't build; after a number of
  months in debt the game ends (or offers a loan).

### What a building produces

Each zoned lot gets a **capacity** from its bricks: its built volume
(the sum of footprint × plates over its parts), with a bonus for windows.

- **Residential** → homes (max residents).
- **Commercial** → shop jobs; earns more with more residents nearby.
- **Industrial** → factory jobs; pollutes its neighbours.

Capacity is the most a lot can hold. How full it is depends on demand, and
fill rises or falls a little each month.

### Conditions for a lot to work

- **Road access**: a zoned lot works only if an orthogonal neighbour is a
  road lot that is connected to the edge of the grid. Lots with no access
  stay empty and the inspector says why.
- **Land value** of a residential or commercial lot: up next to parks and canals,
  down next to industry (pollution, falling off with distance 1–2).

### Demand (RCI)

Three meters, like SimCity, recalculated every month:

- **R** rises when there are more jobs than workers.
- **C** rises with residents per shop job.
- **I** rises with total commercial activity (shops need goods) and with
  unemployment.

Demand moves the fill rate of existing buildings and tells the player
what to build next. Workers are about 50 % of residents.

### Time

- One month every **4 s** at 1×, with **pause / 1× / 2× / 4×**.
- The clock stops while the brick editor or a modal is open, so building
  never costs game time.
- Each month: fill rates update, taxes and upkeep are booked, demand is
  recalculated, and a history point is stored for graphs.

## Architecture

All rules are pure Elm modules, so they can be unit-tested without the renderer.

| Module | Contents |
|---|---|
| `City.Economy` | `partCost : String -> Int`, `documentCost : Document -> Int`, `rebuildCost : Document -> Document -> Int` (delta with refund), using `knownCatalogPart` |
| `City.Sim` | `SimState` (funds, month, speed, per-lot fill, demand, history), `SimConfig` (all tunable numbers in one record), `step : SimConfig -> CityGrid -> SimState -> SimState`, `roadAccess`, `landValue`, `capacity` |
| `City.Types` | `GameMode = Sandbox \| Sim SimState` on the city; zone = existing `ElementCategory` (R/C/I are zones; Road/Park/Waterfront are infrastructure; Civic/Custom are not offered in Sim mode) |
| `City.Persistence` | Encode/decode `mode` and `SimState` as an optional field, so old saves load as Sandbox |
| `Main` | `Time.every` subscription only when in Sim mode, on the city page and not paused; charge on `Build.Saved` |
| `Pages.CityView` | Budget, date and speed controls in the stats bar; RCI meters; zone tool for empty plots; inspector shows zone, fill, income, road access |
| `Pages.Build` | Zone picker (R/C/I/Road/Park) in Sim mode; running cost vs budget; Save disabled when unaffordable |
| `City.Render` | Optional overlays: zone tint on lots, "no road" marker, land value / pollution heat map |
| `Pages.MainMenu` | "New Sim city" choice with starting budget |

Balance numbers live only in `SimConfig`, so tuning doesn't touch the logic.

## Phases

1. **Groundwork**: keep the chosen category on save (fix the `inferCategory`
   bug, inferring only for imported custom lots); add a zone picker to the editor; add
   `City.Economy` and show each lot's brick value in Sandbox too. Tests for
   prices and deltas.
2. **Sim core**: `GameMode`, `SimState`, persistence, "New Sim city" in the
   menu, the budget charged on save, the monthly clock with pause and speed, and the budget/date HUD.
3. **Zones at work**: capacity, road access, fill, taxes, upkeep, RCI meters,
   lot inspector details, zone tint and no-road markers.
4. **Neighbours and balance**: land value, pollution, parks; bankruptcy; a
   starter Sim scenario; history graphs; tune `SimConfig` by playing.
5. **Multiplayer** (later): shared budget run by the room's host; the host's
   clock is authoritative and `SimState` goes with snapshots in `city-sync.js`.

Each phase ships on its own and keeps Sandbox unchanged.

## Testing

- Unit tests: brick prices, rebuild delta and refund, road access (connected or
  isolated), demand direction, `step` determinism, persistence round-trip (old
  saves decode as Sandbox).
- UI flow tests in `tests/UiFlowTest.elm`: Save blocked when the budget is too low, clock
  paused in the editor.

## Open questions

- Name of the money unit (mk? palikka-euro?).
- Should a part's colour affect its price (e.g. rare colours cost more)?
- Is there a goal (population target, scenarios) or is it endless?
- Can players change a built lot's zone, and at what cost?

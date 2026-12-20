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
| Money unit | **Nupit** (studs): "nuppia" in Finnish, "studs" in English |
| Colour and price | Rare colours cost more (tiers below) |
| Goal | Endless, with population milestones; you lose only by going bankrupt |
| Rezoning a built plot | Allowed for a fixed fee; the building stays, its fill starts from zero |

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

- Money is counted in **nupit** (studs). A Sim city starts with **2 000 nuppia**
  (starter templates cost 64–226 each, so that is about a dozen template lots).
  Lots in the chosen starter layout come free.
- **Brick price** = footprint in studs × height in plates × colour factor,
  rounded, with a minimum of 1. In common colours a 1×1 plate costs 1, a 2×4
  brick 24, and a 6×6 plate 36. Windows and special pieces (lamps, plants,
  cones) get a fixed extra charge. The `41539` baseplate is free.
- **Colour tiers** (one table in `City.Economy`, keyed by LDraw colour code):
  - *Common* ×1: black (0), white (15), light and dark bluish grey (71, 72),
    tan (19), dark tan (28), reddish brown (70).
  - *Standard* ×1.5: the other solid colours (red, blue, yellow, green, …).
  - *Transparent* ×2: all trans colours (windows, lights, water).
  - Colours not in the table count as Standard.
- **Building or remodelling a lot** charges the difference: bricks added are paid in
  full, and bricks removed give 50 % back. The editor shows the running cost
  and the budget, and Save is disabled when the city can't afford it.
- **Zoning** an empty plot costs a small fixed fee. **Rezoning** a built plot
  costs a larger fixed fee; the building stays and its residents or jobs start
  again from zero under the new zone; **roads** have a build
  cost and a monthly upkeep; **parks** cost upkeep.
- **Monthly income** comes from taxes, fixed in v1: 0.25 per resident,
  0.40 per shop job and 0.30 per factory job. **Upkeep** per month: road 2,
  civic 3, park and canal 1.
- **Bankruptcy**: below zero the player can't build; after a number of
  months in debt the game ends (or offers a loan). This is the only way to lose.

### Milestones

The game is endless. Population milestones (e.g. 500, 2 000, 5 000,
10 000 residents) each give a one-off bonus of nupit and unlock the next
grid size (a Sim city starts at 4×4 and grows to 5×5, 6×6 and 8×8). A
toast announces each one, and reached milestones are saved in `SimState`.

### What a building produces

Each zoned lot gets a **capacity** from its bricks: its built volume
(the sum of footprint × plates over its parts), with a bonus for windows.
In v1: residential volume ÷ 4 + 2 per window, commercial ÷ 6 + 1 per window,
industrial ÷ 5. A micro house holds 23 residents and pays back its 120 nupit
in about 21 months.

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

- One month every **4 s** at 1×, with **pause / 1× / 2× / 4×**. The clock
  runs on animation frames, so it also stops when the tab is hidden; the city
  is saved every three months and on every lot change.
- The clock stops while the brick editor or a modal is open, so building
  never costs game time.
- Each month: fill rates update, taxes and upkeep are booked, demand is
  recalculated, and a history point is stored for graphs.

## Architecture

All rules are pure Elm modules, so they can be unit-tested without the renderer.

| Module | Contents |
|---|---|
| `City.Economy` | colour tier table, `partCost : String -> Int -> Int` (part, colour), `documentCost : Document -> Int`, `rebuildCost : Document -> Document -> Int` (delta with refund), using `knownCatalogPart` |
| `City.Sim` | `SimState` (funds, month, speed, per-lot fill, demand, history, milestones reached), `SimConfig` (all tunable numbers in one record), `step : SimConfig -> CityGrid -> SimState -> SimState`, `roadAccess`, `landValue`, `capacity` |
| `City.Types` | `GameMode = Sandbox \| Sim SimState` on the city; zone = existing `ElementCategory` (R/C/I are zones; Road/Park/Waterfront are infrastructure; Civic/Custom are not offered in Sim mode) |
| `City.Persistence` | Encode/decode `mode` and `SimState` as an optional field, so old saves load as Sandbox |
| `Main` | `Time.every` subscription only when in Sim mode, on the city page and not paused; charge on `Build.Saved` |
| `Pages.CityView` | Budget, date and speed controls in the stats bar; RCI meters; zone tool for empty plots; inspector shows zone, fill, income, road access |
| `Pages.Build` | Zone picker (R/C/I/Road/Park) in Sim mode; running cost vs budget; Save disabled when unaffordable |
| `City.Render` | Optional overlays: zone tint on lots, "no road" marker, land value / pollution heat map |
| `Pages.MainMenu` | "New Sim city" choice with starting budget |

Until phase 5, a Sim city can't host a shared room or change its grid size,
and a city received from a room always loads as Sandbox.

Balance numbers live only in `SimConfig`, so tuning doesn't touch the logic.

## Phases

1. **Groundwork** (done): keep the chosen category on save (fix the `inferCategory`
   bug, inferring only for imported custom lots); add a zone picker to the editor; add
   `City.Economy` and show each lot's brick value in Sandbox too. Tests for
   prices and deltas.
2. **Sim core** (done): `GameMode`, `SimState`, persistence, "New Sim city" in the
   menu, the budget charged on save, the monthly clock with pause and speed, and the budget/date HUD.
3. **Zones at work** (done): capacity, road access, residents and jobs moving
   in and out, taxes, upkeep, RCI meters, lot inspector details, red frames
   on zone lots with no road. Zone colour tints are left for later.
4. **Neighbours and balance** (done, opt-in): land value, pollution, parks; bankruptcy
   with bailout loans; population milestones and grid unlocks; rezoning fee; history
   graphs; optional rule toggles shown when City sim mode is selected in the main menu.
   (All four rules default to off so the Phase 3 game stays unchanged unless enabled.)
5. **Multiplayer** (done): shared budget run by the room's host; the host's
   clock is authoritative, guest lot updates are validated/charged by the host's
   Elm engine, and `SimState` travels atomically with snapshots in `city-sync.js`.

Each phase ships on its own and keeps Sandbox unchanged.

## Testing

- Unit tests: brick prices and colour tiers, milestone unlocks, rebuild delta and refund, road access (connected or
  isolated), demand direction, `step` determinism, persistence round-trip (old
  saves decode as Sandbox).
- UI flow tests in `tests/UiFlowTest.elm`: Save blocked when the budget is too low, clock
  paused in the editor.

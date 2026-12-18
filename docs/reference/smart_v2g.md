# Smart V2G algorithm

Prototype vehicle-to-grid simulation built on top of
[`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
helpers. The current implementation mirrors the classic workflow
(responsiveness filtering, setpoint definition and scheduling
placeholder) but it isolates the new optimisation pieces so the existing
API remains untouched.

## Usage

``` r
smart_v2g(
  sessions,
  opt_data,
  opt_objective = "grid",
  window_days,
  window_start_hour,
  responsive = NULL,
  power_th = 0,
  charging_power_min = 0,
  discharge_eff = 1,
  include_log = FALSE,
  show_progress = FALSE,
  lambda = 0,
  soc_min = 20,
  soc_max = 100,
  soc_final_min = soc_max,
  cycle_cost = 0,
  minimize_grid_congestion = c("volume", "peak")
)
```

## Arguments

- sessions:

  tibble, sessions data set containig the following variables:
  `"Session"`, `"Timecycle"`, `"Profile"`, `"ConnectionStartDateTime"`,
  `"ConnectionHours"`, `"Power"` and `"Energy"`. It can also carry an
  `"Efficiency"` column, the charging efficiency of each session (see
  Details).

- opt_data:

  tibble, optimization contextual data. The first column must be named
  `datetime` (mandatory) containing the date time sequence where the
  smart charging algorithm is applied, so only sessions starting within
  the time sequence of column `datetime` will be optimized. The other
  columns can be:

  - `static`: static power demand (in kW) from other sectors like
    buildings, offices, etc.

  - `import_capacity`: maximum imported power from the grid (in kW), for
    example the contracted power with the energy company.

  - `export_capacity`: maximum exported power from the grid (in kW), for
    example the contracted power with the energy company.

  - `load_capacity`: maximum charging power (in kW) allowed for the
    flexible EV demand at every time slot. By default the algorithm
    already limits the optimized setpoint to the nominal power of the
    connected EVs (the physical charging envelope). This variable can be
    used to tighten that limit further (e.g. a charging point or
    transformer power limit).

  - `production`: local power generation (in kW). This is used when
    `opt_objective = "grid"`.

  - `price_imported`: price for imported energy (Euro/kWh). This is used
    when `opt_objective = "cost"`.

  - `price_exported`: price for exported energy (Euro/kWh). This is used
    when `opt_objective = "cost"`.

  - `price_turn_down`: price for turn-down energy use (Euro/kWh). This
    is used when `opt_objective = "cost"`.

  - `price_turn_up`: price for turn-up energy use (Euro/kWh). This is
    used when `opt_objective = "cost"`.

  If columns of `opt_data` are user profiles names, these are used as
  setpoints and no optimization is performed for the corresponding user
  profiles.

- opt_objective:

  character, optimization objective being `"none"`, `"grid"`, `"cost"`,
  `"capacity"` or a value between 0 (cost) and 1 (grid). See details
  section for more information about the different objectives.

- window_days:

  integer, number of days to consider as optimization window.

- window_start_hour:

  integer, starting hour of the optimization window.

- responsive:

  Named two-level list with the ratio (between 0 and 1) of sessions
  responsive to smart charging program. The names of the list must
  exactly match the Time-cycle and User profiles names. For example:
  `list(Monday = list(Worktime = 1, Shortstay = 0.1))`

- power_th:

  numeric, power threshold (between 0 and 1) accepted from setpoint. For
  example, with `power_th = 0.1` and `setpoint = 100` for a certain time
  slot, then sessions' demand can reach a value of `110` without needing
  to schedule sessions.

- charging_power_min:

  numeric, minimum power in kW (default 0), for charging and for
  discharging alike: a responsive session charges at
  `charging_power_min` or more, discharges at `charging_power_min` or
  more (e.g. "discharge only from 4 kW upwards"), or does nothing. When
  the SoC floor or the energy deadline would only allow a smaller
  discharge (say -2 kW against a 4 kW minimum), the session does not
  discharge in that slot. When the setpoint leaves sessions a discharge
  below the minimum, the slot is decided for the fleet too: those
  sessions discharge at the minimum one at a time, most flexibility left
  first, only while the slot is above the `import_capacity` (or the
  setpoint given directly), or while the setpoint still asks for a whole
  minimum of discharge that the session can charge back to its full
  target. Otherwise they wait (0 kW). Up to 1.19.2 a -0.1 kW "grid"
  setpoint discharged at the minimum whenever the session's
  `soc_final_min` deadline allowed it. When the setpoint leaves sessions
  a charge below the minimum, the slot is decided for the fleet: those
  sessions stop (0 kW) one at a time, most flexibility left first, and
  the rest charge at the minimum. They stop until the slot is within the
  `import_capacity` of `opt_data`, or at or below the setpoint where
  that is higher, so a session gives up a slot only where the capacity
  needs it. Under a 4 kW minimum, two sessions that a "grid" setpoint
  spreads at 2.4 kW over the night, with 4 kW of room, charge one at a
  time at 4 kW. With a setpoint given directly to the scheduler (no
  capacity) they stop down to the setpoint, so an 11 kW session under a
  2 kW setpoint charges 0 kW (up to 1.18.x it charged 4 kW, and reached
  0 only where the setpoint was 0 kW or less). The one exception is a
  session's last charging slot, where it may charge less than the
  minimum because it only needs that much to finish (the tail of its
  charge). A session whose nominal `Power` is below `charging_power_min`
  is not flexible: it is never responsive, charges as uncontrolled,
  never discharges, and the setpoint carries its load as fixed. Up to
  version 1.12.0 a value below 1 was a share of the nominal power; it is
  now always kW.

- discharge_eff:

  numeric, deprecated since version 1.24.0: superseded by the
  `Efficiency` column of `sessions` (see Details), which counts the
  losses of every charge and discharge per session. It still works for
  sessions without that column; with the column it must stay 1, and
  anything else is an error. Efficiency (0, 1\] of a discharge, counted
  as the round trip grid -\> battery -\> grid. For every kWh a session
  discharges to the grid, its battery loses `1 / discharge_eff` kWh,
  which it charges back from the grid before it leaves (0.9: 1.11 kWh).
  The sessions' `Energy` and `Power` are grid-side, as metered at the
  charge point, so they already include the charging losses of a normal
  charge, and there is no `charge_eff`. The losses of charging back the
  discharged energy are not separate either: pass the round-trip
  efficiency (about 0.9 for 95% each way) to count them, which also
  makes the SoC floor slightly conservative, because the battery
  bookkeeping counts grid-side kWh. The scheduler sizes each discharge
  so the session still meets its energy deadline and its SoC floor after
  the losses, and the `"cost"` and combined setpoints plan a discharge
  only when the price spread covers them.

- include_log:

  logical, whether to output the algorithm messages for every user
  profile and time-slot

- show_progress:

  logical, whether to output the progress bar in the console

- lambda:

  numeric, penalty on change for the flexible load.

- soc_min:

  numeric, State-of-Charge floor of every V2G session, in % of its
  battery capacity (default 20, `0 <= soc_min < 100`). A session never
  discharges below it. A session that arrives below it
  (`StateOfCharge < soc_min`) charges up to the floor first, as fast as
  it needs to (at nominal power when necessary), and can neither be
  curtailed nor discharge before it reaches the floor. Up to version
  1.16.0 it was a fraction (default 0.2).

- soc_max:

  numeric, State-of-Charge ceiling of every V2G session, in % of its
  battery capacity (default 100, `soc_min < soc_max <= 100`). No session
  holds more while connected. What lies between `soc_final_min` and it
  is headroom (see Details). A session whose departure level would be
  above `soc_max` (given its `StateOfCharge`) charges only up to it
  (`Energy` capped at
  `(soc_max - StateOfCharge) / 100 * BatteryCapacity`, with a message),
  and a session arriving at or above `soc_max` is an error.

- soc_final_min:

  numeric, State-of-Charge every V2G session plans to leave with, in %
  of its battery capacity (default `soc_max`,
  `soc_min <= soc_final_min <= soc_max`). With a `BatteryCapacity`
  column (and no `StateOfCharge` column) a session's `Energy` is what it
  charges to reach it: it arrives at
  `soc_final_min - 100 * Energy / BatteryCapacity`, and a session whose
  energy does not fit below `soc_final_min` (arriving below 0 %) is an
  error. A session leaves at or above it, and lower only where the grid
  capacities cannot fit its energy (see Details). Up to version 1.21.0
  every session arrived at `soc_max` less its energy and aimed for
  `soc_max`, and `soc_final_min` was only how far the capacities could
  lower it. Up to version 1.17.1 `smart_v2g()` also took `energy_min`
  and `energy_max`.

- cycle_cost:

  numeric, degradation cost of one full cycle of a V2G battery, in Euro
  per `BatteryCapacity` kWh discharged (NOT Euro/kWh), as in
  [`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md).
  Default 0. Divided by the battery capacity to obtain the per-kWh
  penalty, so a battery costing `p` Euro/kWh and rated for `n` cycles
  has `cycle_cost = p * BatteryCapacity / n`. The setpoint plans each
  profile's fleet as a whole, so it divides by the mean battery capacity
  of the profile's responsive sessions (exact for a fleet of one battery
  size). The `"cost"` objective adds the per-kWh penalty to every kWh
  discharged to the grid, so the fleet discharges only when the price
  spread, net of the `discharge_eff` losses, pays more than it. A
  combined objective `w` counts `(1 - w)` of it, the cost side's share.
  The `"grid"` and `"capacity"` objectives, which carry no prices and
  discharge only to cut import, do not count it. With an `Efficiency`
  column, a kWh discharged to the grid drains `1 / Efficiency` kWh of
  battery, so the penalty per kWh to the grid is
  `cycle_cost / (BatteryCapacity * Efficiency)` (the mean of
  `BatteryCapacity * Efficiency` over the fleet).

- minimize_grid_congestion:

  character, how `"cost"` and the combined objectives treat a grid
  capacity the vehicles cannot meet:

  - `"volume"` (default): the import is held at the lowest level above
    the capacity the vehicles can sustain, and the objective decides
    alone below it. The results of flextools 1.28.1.

  - `"peak"`: the fewest kWh above `import_capacity` and
    `export_capacity` first, then the lowest highest step, then the
    objective. The departure levels stay ahead of the three: a session
    leaves below its energy only where `"volume"` would let it, when its
    charge does not fit beside what the rest of the site imports.

  A window that can meet its capacities gives the same setpoint with
  either, as do `"grid"`, `"capacity"` and `"none"`.

## Value

list with setpoints, sessions and demand similar to
[`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md).
With an `Efficiency` column in `sessions`, the `Energy` of every
returned row is what the battery gained (negative where it discharged),
its `EnergyToCharge` and `BatteryCapacity` are battery-side, and two
more columns carry the row's losses in kWh, both at or above 0:
`ChargingLosses`, the grid-side energy charged minus what reached the
battery (`Power * ChargingHours * (1 - Efficiency)` on a charging row),
and `DischargeLosses`, what left the battery minus the grid-side energy
discharged (`|Power| * ChargingHours * (1 / Efficiency - 1)` on a
discharging row). A row's grid-side energy is
`Energy + ChargingLosses + DischargeLosses`. The `setpoints` and
`demand` are grid-side power. Without the column (also with
`discharge_eff`) the rows are grid-side and carry neither loss column,
as up to version 1.23.0.

## Details

The `sessions` tibble can carry a `StateOfCharge` column, the
State-of-Charge of each vehicle at arrival in %
(`0 <= StateOfCharge < 100`); when it is absent every session arrives at
50. Up to version 1.16.0 it was a fraction. The returned `sessions`
carry it in % too.

It can also carry a `BatteryCapacity` column, the battery size of each
vehicle in kWh (a positive finite number). Without a `StateOfCharge`
column, each session's `Energy` then takes it to `soc_final_min`: it
arrives at `soc_final_min - 100 * Energy / BatteryCapacity` (21 kWh on a
70 kWh battery arrives at 50 % with `soc_final_min = 80`), and can
discharge `(50 - soc_min) / 100 * 70` kWh while it still has the time to
charge it back. With a `StateOfCharge` column too, the session arrives
at it and plans to leave at
`StateOfCharge + 100 * Energy / BatteryCapacity`; it must fit in its
battery, `Energy <= BatteryCapacity * (100 - StateOfCharge) / 100`, or
`smart_v2g()` stops and names it. When `BatteryCapacity` is absent, each
session's `Energy` takes its battery from `StateOfCharge` to full, so
its battery capacity is `Energy / (1 - StateOfCharge / 100)` (twice the
energy at 50 %).

It can also carry an `Efficiency` column, the charging efficiency of
each session as a fraction in (0, 1\], as in
[`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md),
applied to every charge and every discharge. A session's `Energy`,
`BatteryCapacity` and `StateOfCharge` are battery-side and its `Power`
is grid-side: charging at `P` its battery gains `P * Efficiency`, and
discharging `P` to the grid it loses `P / Efficiency`, so the round trip
is `Efficiency^2` (0.81 at 0.9). The SoC tracking, the `soc_min` floor,
the departure at `soc_final_min`, the headroom and the cost and combined
setpoints all count it: a session at 0.9 that discharges 1 kWh to the
grid loses 1.11 kWh of battery and charges it back with 1.23 kWh from
the grid. Without the column every session is lossless, unless the
deprecated `discharge_eff` is given; giving both is an error. An
`Efficiency` that is NA, at or below 0 or above 1 is an error naming the
sessions.

The setpoint plans each profile's sessions as one fleet, so it counts
the discharge losses with one efficiency per time slot: the round trip
`Efficiency^2` of the sessions connected in it, weighted by their
`Energy`. That is exact for a fleet of one efficiency. With mixed
efficiencies the setpoint's estimate of what a discharge costs to charge
back is off by the spread between them, while the scheduler always
counts each session's own losses, so every session still meets its
departure level and SoC floor.

Like `SOCmin` and `SOCmax` of
[`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md),
`soc_min` and `soc_max` are the floor and the ceiling of the batteries
(in %).

Every objective plans each session's departure at its `Energy`
(`soc_final_min` without a `StateOfCharge` column), a lower bound: the
setpoint first plans the window with every session's energy due at its
departure. Only where the grid capacities cannot fit that, it drops
energy as far as they force, never below what a session arrived with (it
never leaves with less than it arrived with). The scheduler charges
every session towards its energy: it postpones charge and discharges
what the session can charge back first, and curtails or discharges it
below its energy only as far as the import capacity needs.

Above its departure level each session has headroom:
`soc_max - soc_final_min` of its battery, never above `soc_max`. The
setpoint charges into it only where its objective gains: to absorb what
the site would export, or push over the export capacity, to discharge it
later to lower a peak or meet the import capacity, or, under `"cost"`
and combined objectives, to discharge it later at a price that pays for
`discharge_eff` and `cycle_cost`. What a session holds above its
departure level when it leaves is never owed back: no objective
discharges a session to bring it down to its departure level, and none
rewards leaving above it. A window whose capacities cannot fit every
session's energy is planned without headroom (under `"capacity"`, unless
the headroom leaves less of the breach). The scheduler charges a session
into its headroom only where the setpoint asks for more than the
sessions charge towards their energy, and never with
`opt_objective = "none"`, whose setpoint is a limit. With the default
`soc_final_min = soc_max` there is no headroom. Up to version 1.21.0
there was none at all, and every session aimed for `soc_max`; up to
1.17.1 a session charged ahead to an exact final level and had to give
it back, discharging while the site exported.

The setpoint plans charge and discharge only while the responsive
sessions are connected, within their nominal power in both directions
(and `load_capacity`), and keeps the energy owed to every session by its
departure: the cumulative flexible load never drops below the energy of
the sessions that have left (nothing, where the capacities cannot fit
it), minus what the connected sessions can still discharge down to
`soc_min`, and never rises above the uncontrolled one plus the headroom
of the sessions that have arrived.

The `opt_objective` shapes that plan as in
[`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md):

- `"grid"` minimises the squared net power of the site. The fleet
  discharges only to cut import (or to meet a negative
  `import_capacity`), never into a slot where the site already exports.

- `"cost"` minimises the energy cost of the site,
  `sum(import * price_imported - export * price_exported)` (plus the
  turn-up and turn-down prices, as in
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)).
  The fleet charges in the cheap slots and discharges in the expensive
  ones, also into export when the export price pays for the energy
  charged back later (an evening export price above the night's import
  price); it never discharges into export that earns nothing. The import
  and export capacities still bind.

- A number `w` between 0 and 1 blends the two: `w` weighs the squared
  net power and `1 - w` the cost, as in
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md).
  `w = 1` is `"grid"` and `w = 0` is `"cost"`; in between the fleet
  discharges only to cut import, as under `"grid"`.

- `"capacity"` moves only the slice of the plan that a breach of the
  grid capacities needs (see
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)),
  and leaves windows within them unchanged. The slice may discharge,
  only to cut import: to cut an import breach, or to make room, while
  the site imports, for the energy it then charges back in an export
  breach. The rest of the fleet is not discharged to flatten slots
  within the caps.

With several user profiles, the setpoint plans them one after the other,
each with the others as fixed load. "Only to cut import" counts the load
that is decided: the rest of the site, the profiles already planned and
the non-responsive sessions of the others, never the uncontrolled charge
of a profile not planned yet, which its own plan may move. Up to 1.19.2
a profile discharged to cut the import of another one's uncontrolled
charge, and when that one moved its charge the fleet discharged into
export.

Under `"cost"` and combined objectives the setpoint counts the discharge
losses (`discharge_eff`): every discharged kWh is charged back as
`1 / discharge_eff` kWh, so a discharge is planned only when the price
spread covers the losses. The `"grid"` and `"capacity"` setpoints, which
discharge only to cut import, do not count them; the scheduler charges
the losses back on top under every objective.

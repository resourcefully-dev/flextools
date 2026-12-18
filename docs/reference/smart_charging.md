# Smart charging algorithm

This function provides a framework to simulate different smart charging
methods (i.e. postpone, interrupt and curtail) to reach multiple goals
(e.g. grid congestion, net power minimization, cost minimization). See
implementation examples and the formulation of the optimization problems
in the [documentation
website](https://resourcefully-dev.github.io/flextools/).

## Usage

``` r
smart_charging(
  sessions,
  opt_data,
  opt_objective,
  method,
  window_days,
  window_start_hour,
  responsive = NULL,
  power_th = 0,
  charging_power_min = 0,
  energy_min = 1,
  energy_max = 1,
  include_log = FALSE,
  show_progress = FALSE,
  lambda = 0,
  allow_interruptions = FALSE,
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

- method:

  character, scheduling method being `"none"`, `"postpone"`, `"curtail"`
  or `"interrupt"`. If `none`, the scheduling part is skipped and the
  sessions returned in the results will be identical to the original
  parameter.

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

  numeric, minimum charging power in kW (default 0). With
  `method = "curtail"`, a session is never curtailed below it: with
  `charging_power_min = 4`, an 11 kW session can be curtailed down to 4
  kW and no further. The one exception is a session's last charging
  slot, where it may charge less than the minimum because it only needs
  that much to finish (the tail of its charge). A session whose nominal
  `Power` is below `charging_power_min` (e.g. 3.7 kW against 4 kW) is
  not flexible, whatever the `method`: it is never responsive, charges
  as uncontrolled and the setpoint carries its load as fixed.

  Up to version 1.12.0 a value below 1 was a share of the nominal power;
  it is now always kW, so `charging_power_min = 0.5` means 0.5 kW.

- energy_min:

  numeric, minimum allowed ratio (between 0 and 1) of required energy.
  Every session charges at least this share of the energy it requires.
  The scheduler never curtails, postpones or interrupts a session below
  it, and the setpoint optimization may drop energy down to it - and no
  further - when the grid capacity cannot fit `energy_max`. When even
  this minimum does not fit, the grid capacity is relaxed only as far as
  the minimum-energy profile needs, so the minimum is delivered at the
  expense of the capacity (see `minimize_grid_congestion` for what the
  cost then does).

- energy_max:

  numeric, maximum allowed ratio (between 0 and 1) of required energy.
  Every session charges at most this share of the energy it requires,
  and the setpoint optimization targets exactly this share for the
  responsive sessions. Lower it to save energy or cost. Must be higher
  than 0 and at least `energy_min`.

- include_log:

  logical, whether to output the algorithm messages for every user
  profile and time-slot

- show_progress:

  logical, whether to output the progress bar in the console

- lambda:

  numeric, penalty on change for the flexible load.

- allow_interruptions:

  logical, whether `method = "curtail"` may stop sessions (default
  `FALSE`, ignored by the other methods). With `FALSE`, a session
  curtailed down to `charging_power_min` keeps charging at it however
  far the setpoint is below, so with a minimum above 0 it never pauses.
  With `TRUE`, a time slot first curtails every flexible session down to
  its minimum, as with `FALSE`, and when that is not enough for the
  import capacity it stops sessions (power 0) one at a time until the
  slot is within the `import_capacity` of `opt_data` (with the `static`
  load, `production` and the other profiles as planned), or at or below
  the setpoint where that is higher. The curtailing follows the
  setpoint, the stops only the capacity: a "grid" setpoint that spreads
  a fleet over the night below one session's minimum would otherwise
  stop every session in every slot and push their charge to the end of
  the connections. Without an `import_capacity` (or `grid_capacity`) no
  session is stopped. It stops them in the order of
  `method = "interrupt"` (most energy charged first, then the latest
  arrival, then the most connection hours left), and only those that
  `"interrupt"` could stop: a session that could no longer charge its
  `energy_min` share at nominal power in the rest of its connection is
  never stopped. When the last stop frees more power than the slot
  needs, the sessions still charging take it back, so every slot power
  is 0 or between `charging_power_min` and the nominal power, except in
  a session's last charging slot (the tail of its charge). An 11 kW
  session of 11 kWh with a minimum of 4 kW and an import capacity of 0
  kW for four hours charges 0 kW there and 11 kW after, where with
  `FALSE` it charges 4 kW there. With
  [`schedule_sessions()`](https://resourcefully-dev.github.io/flextools/reference/schedule_sessions.md)
  and a setpoint given directly, there is no capacity and the sessions
  stop down to the setpoint.

- minimize_grid_congestion:

  character, how the `"cost"` and combined setpoints treat a grid
  capacity a window cannot meet, as in
  [`optimize_demand()`](https://resourcefully-dev.github.io/flextools/reference/optimize_demand.md):

  - `"volume"` (default): the profile is planned at `energy_min` and
    each capacity raised to what that needs, also where only the rest of
    the site is above it, and the price decides alone up to there. The
    results of flextools 1.28.1.

  - `"peak"`: the fewest kWh above the capacities first, then the lowest
    highest step, then as much energy as fits (up to `energy_max`), then
    the objective. Energy is dropped, down to `energy_min` and no
    further, only where that leaves fewer kWh above a capacity: cars
    next to a building that breaks it alone keep their energy if they
    can charge at another time. A weight of 0 or 1 is the `"cost"` or
    `"grid"` objective.

  `"grid"`, `"capacity"` and `"none"` give the same result with either.

## Value

a list with three elements: optimal setpoints (tibble), sessions
schedule (tibble) and log messages (list of character vectors, one per
window). The date-time values in the log list are in the time zone of
the `opt_data`.

A session whose connection crosses an optimization window boundary is
split into one part per window before scheduling (energy shared by
connection time), so the sessions schedule carries a `Part` column and
such a session returns several rows per part; its delivered energy is
the sum of its rows' `Energy` grouped by `Session`.

With an `Efficiency` column in `sessions`, every row's `Energy` (and
`EnergyToCharge`) is what reached the battery, and two more columns
carry the row's losses in kWh: `ChargingLosses` (grid-side energy
charged minus what reached the battery) and `DischargeLosses` (always 0
here, see
[`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)).
A row's grid-side energy is `Energy + ChargingLosses`. The `setpoints`
and `demand` are grid-side power. Without the column the sessions
schedule has neither loss column, as up to version 1.23.0.

## Details

An important parameter of this function is `opt_data`, which defines the
time sequence of the smart charging algorithm and the optimization
variables. The `opt_data` parameter is directly related with the
`opt_objective` parameter. There are four different optimization
objectives implemented by this function:

- Minimize grid interaction (`opt_objective = "grid"`): minimizes the
  peak of the flexible load and the amount of imported power from the
  grid. If `production` is not found in `opt_data`, only a peak shaving
  objective will be considered.

- Minimize capacity violations (`opt_objective = "capacity"`): moves
  only the slice of the load that a breach of the grid capacity limits
  (`import_capacity` or `export_capacity` in `opt_data`) needs, and
  places it with the grid objective, leaving the rest of the load
  profile unchanged. A window within its limits is left unchanged. When
  the breach cannot be removed, the slice brings the excess down as far
  as the flexibility allows (largest excess first), and no slot ends up
  beyond its limit by more than in the original profile.

- Minimize the energy cost (`opt_objective = "cost"`): minimizes the
  energy cost. In this case, the columns `grid_capacity`,
  `price_imported`, `price_exported`, `price_turn_up` and
  `price_turn_down` of tibble `opt_data` are important. If these
  variables are not configured, default values of `grid_capacity = Inf`,
  `price_imported = 1`, `price_exported = 0`, `price_turn_up = 0` and
  `price_turn_down = 0` are considered to just minimize the imported
  energy.

- Combined optimization (`opt_objective` between `0` and `1`): minimizes
  both the net power peaks and energy cost.

- No optimization (`opt_objective = "none"`): this will skip
  optimization and at least one user profile name must be in an
  `opt_data` column to be considered as a setpoint for the scheduling
  algorithm, or a grid capacity variable such as `grid_capacity`,
  `import_capacity`or `export_capacity`. The user profiles that don't
  appear in `opt_data` will not be optimized.

The optimized setpoint of a profile stays within the physical envelope
of its responsive sessions: at most their nominal power while they are
connected (and `load_capacity`), and, at every time slot, at least the
`energy_min` share of the energy of the sessions that have already
departed. Energy owed to a car leaving early is therefore never
postponed into the slots of the cars that stay longer.

The `sessions` tibble can carry an `Efficiency` column, the charging
efficiency of each session as a fraction in (0, 1\] (for example 0.9 for
an AC charger losing 10 %). It is fixed per session, whatever the power.
A session's `Energy` is what reaches its battery and its `Power` is
drawn from the grid, so at `Power` its battery gains
`Power * Efficiency`: it needs `Energy / Efficiency` from the grid and
charges for `Energy / (Power * Efficiency)` hours at full power. The
setpoints and the scheduler work in grid-side power and energy, so every
method, the `energy_min` and `energy_max` shares and the grid capacities
apply to the grid-side energy `Energy / Efficiency`. A 10 kWh session at
0.9 draws 11.11 kWh from the grid and is returned with `Energy` 10 and
`ChargingLosses` 1.11. Without the column every session is lossless
(`Efficiency = 1`). An `Efficiency` that is NA, at or below 0 or above 1
is an error naming the sessions.

## Examples

``` r
# Example: we will use the example data set of charging sessions
# from the `evsim` package.

# The user profiles of this data set are `Visit` and `Worktime`,
# identified in two different time cycles `Workday` and `Weekend`.
# These two variables in the `sessions` tibble, `Profile` and `Timecycle`,
# are required for the `smart_charging` function and give more versatility
# to the smart charging context. For example, we may want to only coordinate
# `Worktime` sessions instead of all sessions.

# For this example we want the following:
# - Curtail only `Worktime` sessions, which have a responsiveness rate of
# 0.9 (i.e. 90% of Worktime users accept to postpone the session).
# - Minimize the power peak of the sessions (peak shaving)
# - Time series resolution of 15 minutes
# - Optimization window of 24 hours from 6:00AM to 6:00 AM
# - The energy charged can be reduced up to 50% of the original requirement

library(dplyr)

# Use first 50 sessions
sessions <- evsim::california_ev_sessions_profiles %>%
  slice_head(n = 50) %>%
  evsim::adapt_charging_features(time_resolution = 15)
sessions_demand <- evsim::get_demand(sessions, resolution = 15)

# Don't require any other variable than datetime, since we don't
# care about local generation (just peak shaving objective)
opt_data <- tibble(
  datetime = sessions_demand$datetime,
  production = 0
)
sc_results <- smart_charging(
  sessions, opt_data,
  opt_objective = "grid", method = "curtail",
  window_days = 1, window_start_hour = 6,
  responsive = list(Workday = list(Worktime = 0.9)),
  energy_min = 0.5
)
```

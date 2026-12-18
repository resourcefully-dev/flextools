# Changelog

## flextools 1.31.0

- Change: the unmet heat of a tank is capped at the heat demand of the
  slot. Per slot it is now the drop of the level below the comfort
  floor, up to the slot’s heat demand. Heat that the standing loss alone
  takes from below the floor no longer counts: no demand went unserved.
  A slot without heat demand has no unmet heat, whatever the level does,
  and the sum never exceeds the sum of the heat demand. This is the
  `unmet_heat_kw` attribute of
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md),
  and the result of
  [`get_tank_unmet_heat()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_unmet_heat.md),
  an exported function whose meaning changes accordingly.
- What changes in results: only runs with `loss > 0` and a level below
  `SOCmin`, where the total is equal or lower than before. The main case
  is a tank left idle in a window without heat demand (since 1.29.0),
  whose loss from below the floor was reported as unmet heat and is
  now 0. With `loss = 0` nothing changes. Schedules, backups and levels
  do not change in any case.
- A gap below the rounding step of the power is still carried to the
  next slots, but is now reported in the next slot with heat demand
  rather than in a slot without any. So a single slot may be above its
  value in 1.30.0 by that rounding (0.01 kW at a COP up to 2, less than
  0.01 kW times the COP above it), while the total up to any slot never
  is.
- The message for a tank below its comfort floor is printed only where
  heat demand is unmet, and says so. The amount in the message “solved
  with the soft floor” is the solver’s own, the demand not served at the
  inlet temperature, and is now documented as such; it does not change.

## flextools 1.30.0

One order for every flexible component where a window cannot keep the
net flow within `import_capacity` or `export_capacity`: first the fewest
kWh above the capacity the flexibility allows, then the lowest highest
step, and only then the objective. It is
`minimize_grid_congestion = "peak"`, new in
[`optimize_demand()`](https://resourcefully-dev.github.io/flextools/reference/optimize_demand.md),
[`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
and
[`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md),
and in
[`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md)
for more than the `"cost"` objective. The default is `"volume"` in all
of them and gives the results of 1.29.0. The measures below are from one
day at 15 minutes against a 100 kW limit the rest of the site breaks by
up to 39.8 kW in the evening (102 kWh above it).

- New: `optimize_demand(minimize_grid_congestion = "peak")`, for
  `"cost"` and the weights between 0 and 1. By default a window that
  cannot meet a capacity has it raised to what the original profile
  needs, and the price decides alone up to there: with 40 kWh of
  flexible demand under flat evening prices, `"cost"` left 135.8 kWh
  above the limit and its highest step at 49.8 kW, as without
  optimisation. With `"peak"` they are 127.0 kWh and 41.1 kW, the least
  that demand can reach. `"grid"` and `"capacity"` reach it already and
  do not change.
- New: `smart_charging(minimize_grid_congestion = "peak")`, the same for
  its setpoints. With an hour of cheap energy at the limit, four cars
  under `"cost"` charged 44 kWh above it; with `"peak"` they add
  nothing. With `energy_min` below 1, energy is dropped only where that
  leaves fewer kWh above a capacity. By default the whole window is
  planned at `energy_min`, also where only the rest of the site breaks
  the limit: those cars charged 40 of their 80 kWh, and charge all 80
  with `"peak"`. A weight of 0 or 1 is the `"cost"` or `"grid"`
  objective with `"peak"`.
- New: `smart_v2g(minimize_grid_congestion = "peak")`, for `"cost"` and
  the weights between 0 and 1. By default the fleet holds the import at
  the lowest level it can sustain all window long, and leaves the steps
  below it: with one car from 17:00 and three from 19:30, 77.9 kWh
  stayed above the limit under `"cost"`, and 38.0 in the setpoint with
  `"peak"`. The charging losses count in that level too. By default they
  often do not fit the plan, and cars with an `Efficiency` of 0.9 ran
  empty before the peak ended, with 30.9 kW above the limit; with
  `"peak"`, 12.2 kW for the same kWh. Every session’s departure level
  comes first, as before.
- New: `add_battery_optimization(minimize_grid_congestion = "peak")`
  with `"grid"`: the same kWh above the limit as by default, off the
  highest steps instead of concentrated on as few slots as possible. A
  40 kWh, 50 kW battery left the 39.8 kW step as it was, and cuts it to
  21.1 kW with `"peak"`. `"capacity"` accepts `"peak"` and gives the
  same result with either value.
- New: `add_battery_optimization(minimize_grid_congestion = "peak")`
  with a weight between 0 and 1. By default, a battery on a weight is
  **idle for the whole window** when the rest of the site is above a
  capacity in any slot: the window has no solution. With `"peak"` it
  works there as under `"grid"` (70.0 kWh and 21.1 kW instead of 102.0
  and 39.8). On a year at 15 minutes it left 5.1 kWh above the limit
  instead of 45.9, in 3.3 s instead of 5.6 s.
- New: with `"peak"`, a battery on `"grid"` or a weight may end a window
  that misses a capacity below (or, for an export, above) `SOCini`, and
  the next windows return to it where their capacities allow, as under
  `"cost"` since 1.23.0. By default every window ends at `SOCini`, so a
  battery with no room under the limit to charge back before its window
  ends does not discharge at all: with windows from midnight it stayed
  idle through the evening above, and leaves 70.0 kWh and 21.1 kW with
  `"peak"`. The capacities outrank the return to `SOCini`, which
  outranks the objective.
- The order is solved as a few small linear problems before the
  objective, only in the windows that miss a capacity, with no penalty
  to weigh against the prices. On a year at 15 minutes
  [`optimize_demand()`](https://resourcefully-dev.github.io/flextools/reference/optimize_demand.md)
  took 7.3 s instead of 6.3 under `"cost"` and about 10 s instead of 8
  on a weight, the battery 2.6 s instead of 1.6 under `"grid"`, and
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  and
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md),
  which spend most of their time scheduling the sessions, up to 3 %
  more.

## flextools 1.29.0

- Change:
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  never charges a tank that has no heat to deliver. A store whose heat
  demand is 0 in every slot of a window is left out of that window’s
  problem: no compressor power, no backup, and its level only follows
  its standing loss. The other `stores` are optimised as if it were not
  there, and a window with no store left is not solved. A store with a
  house is left out only where the house may not hold heat for later
  demand either (`house_horizon_hours`). A run with demand in every
  store and window gives the results so far.

- This fixes runs that stopped on such a window, or ran `flexible`
  there: with a partly full tank, no demand and no surplus the optimum
  is no power all day, and OSQP could stall on it, and on its soft retry
  (“the solver failed on the window starting at … (OSQP: maximum
  iterations reached)”).

- What changes in results: an idle tank no longer absorbs a PV surplus
  or a negative price, nor helps to hold an export capacity, and it
  cools below its `SOCmin` instead of being heated to hold it. The heat
  it loses from below the floor is in `unmet_heat_kw`, and the next
  window with demand first heats the tank back to its floor, as fast as
  it can.

- New: `add_tank_optimization(gas_price = NULL)`, the price of a gas
  backup’s heat in EUR per kWh of heat (the gas per kWh, its efficiency
  and taxes included, worked out by the caller). Until now the gas
  backup (`Pg`) paid the backup heater’s penalty, `2 * h`, and so was a
  last resort: it never ran where the compressor could heat, however
  expensive the electricity. With `gas_price`, `"cost"` prices each kWh
  of gas heat at `gas_price` and weighs it against the compressor’s heat
  at the import price over the COP, slot by slot and across the tank’s
  storage: a hybrid heat pump burns gas in the hours where that is
  cheaper, and still heats the tank ahead on cheap electricity where
  that beats gas later. A weight `0 <= w < 1` adds `(1 - w) * gas_price`
  per kWh of gas heat to the cost part, as it does the import price.
  `opt_objective = "grid"` stops with an error on `gas_price`, as on
  `ramp`, and a weight of 1 runs without it; so does a tank without
  `Pg > 0`. `NULL` (default) gives the results so far.

- The heat price `h` of a tank window with a priced gas backup adds that
  price times the window’s highest COP (at least 1), the gas a kW of
  compressor load can save. The penalties derived from `h` (the grid
  capacities’ slack at `10 * h`, the depth below the comfort floor at
  `20 * h / dt`, and the `"peak"` term) stay above the gas, so however
  high `gas_price` is, the tank misses no capacity and cools below no
  floor that the gas backup could hold.

## flextools 1.28.1

- Fix: in
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md),
  the soft pass of a window with two or more `stores`, or with a house,
  left its unmet heat free and uncapped whenever it also had `ramp > 0`
  or `minimize_grid_congestion = "peak"` rows (new in 1.28.0). The cap
  at the least unmet heat any schedule leaves was written to the
  problem’s last row, which those rows had become, so the cost LP served
  the demand with unmet heat instead of electricity, and the tank it
  left low pushed the next windows into the soft pass too. In FLEX+, a
  home with two stores had 4 370 kWh of unmet heat in a year where its
  static schedule left 5. The cap is now set on its own row. Single
  stores without a house were not affected, nor were runs without `ramp`
  and `"peak"`.
- Every window solved with the soft pass is reported with a message (one
  line per window), with its unmet heat and the least any schedule
  leaves.

## flextools 1.28.0

Two optional linear terms for ties the solvers broke arbitrarily at
15-minute steps. Both default to off, so existing results do not change,
and both keep the problems on HiGHS.

- New: `add_battery_optimization(minimize_grid_congestion = "peak")` for
  the `"cost"` objective. Grid congestion (net flow above
  `import_capacity` or `export_capacity`) the battery cannot avoid costs
  the same penalty per kW and slot wherever it falls, so with flat
  prices the battery could sit idle at the window’s highest step and
  discharge at lower ones. With `"peak"`, one variable per direction
  bounds every slot’s slack and costs a tenth of that penalty per kW:
  the battery removes the same kWh above the capacity, takes them off
  the highest steps first, and only then minimises the cost. It applies
  on the MILP, the LP (`cycle_cost > 0`) and the QP (`lambda > 0`). On a
  year at 15 minutes with a 400 kW limit and flat evening prices, the
  worst step above the limit went from 258 to 206 kW and the mean daily
  worst from 61 to 28 kW, with the same kWh above the limit and the same
  solve time, for about 42 % more slots over the limit. `"volume"`
  (default) is the behaviour so far. The other objectives concentrate
  the congestion on as few slots as possible instead, and stop with an
  error on `"peak"`.
- New: `add_tank_optimization(ramp = 0)`, an L1 penalty
  `ramp * sum |P[t] - P[t-1]|` on the compressor’s power, in EUR/kWh,
  for `opt_objective = "cost"`. Under hourly prices at 15-minute steps
  the cost LP has many optima of the same cost and HiGHS returned uneven
  ones: the heat pump at full power for part of the hour and off for the
  rest, or alternating. Auxiliary variables `d[t] >= |P[t] - P[t-1]|`
  keep it an LP. At `ramp = 0.002`, a year of a 3 kW heat pump had 11 %
  of its hours uneven instead of 33 % and no reversals, for 0.06 % more
  electricity cost and 1.3 times the solve time. `lambda` and its QP are
  unchanged; with both, both apply.
- New: `add_tank_optimization(minimize_grid_congestion = "peak")`: the
  same peak term on the slack of a window solved with soft grid
  capacities, on every objective.
- The heat price of a tank window adds the L1 penalty’s largest
  derivative, `2 * ramp`, so the backup, the slack and the comfort floor
  keep their rank.

## flextools 1.27.0

Every tank window had to end with the tank at least at `SOCini`, which
for the usual full start is a full tank at every window’s end. With
daily windows from midnight, hot water drawn in the evening was made
back before midnight, in the dearest hours, instead of being served from
the tank and made later. Over a year of a FLEX+ heat pump at 2050
prices, 18 % of its electricity fell between 20:00 and midnight, against
0.2 % in another model on the same inputs. The house lost its
end-of-window target in 1.26.0; the tank now loses its own.

- Breaking: in
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  the band is the tank’s only bound on its level,
  `Tcap * SOCmin/100 <= S[t] <= Tcap * SOCmax/100` (with the comfort
  floor soft in the fallback, as before). A window has no target for the
  level it ends at, in the hard solve or the soft one, with or without a
  house or `stores`. The level still carries from one window to the
  next, so the heat balance over the run is closed.
- `SOCini` is only the level before the run’s first slot: no window
  returns to it.
- Heat left in a tank at the end of a window is worth nothing to that
  window, so a window ends as low as its band and its demand allow when
  heating later costs less, and the next window starts from there. A
  window does not fill the tank for the next window’s demand. With the
  comfort floor at `SOCmin = 0`, a window may then start empty, and a
  draw in its first slots beyond what the compressor makes becomes unmet
  heat.
- A tank with `Tcap = 0` gives the same results as in 1.26.0, and the
  result’s form is unchanged.

## flextools 1.26.0

The house behind a space-heating tank had an end-of-window target: every
window had to end with at least the heat it started with in the tank and
the house together. The house’s level carries from one window to the
next, so once a window filled it (on a negative price, say) every later
window had to put back what it had lost, with no heat demand to serve.
Over a year with a house that loses 2.7 % per hour, that was 100 to 130
kWh of electricity a month from April to December. And nothing stopped a
negative price from filling the house in summer, when no demand would
ever draw the heat.

- Fix: in
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  with `Hcap` and `Hloss`, the house has no end-of-window target. Every
  window ends with the tank at least at its reference level (from
  `SOCini`), as without a house, and the heat left in the house no
  longer counts towards it. That holds for the hard end condition and
  the soft one, and per store with `stores`. The house still starts the
  run at its setpoint, its level still carries from one window to the
  next, and a window still uses the heat the last one left there. It
  pre-heats the house when the heat it loses before the demand costs
  less than heating later in the same window. The heat the house holds
  at the end of a window is worth nothing to that window, so a window
  does not heat the house late for the next window’s demand.
- New: `add_tank_optimization(house_horizon_hours = 24)`. The house
  holds no more heat than its demand of the next `house_horizon_hours`
  will draw: at the end of every slot `0 <= R[t] <= min(Hcap, D[t])`,
  with `D[t]` the store’s heat demand over the `house_horizon_hours`
  after slot `t`, over the whole run (past the window, and fewer slots
  near its end), both bounds hard. Without heat demand ahead the house
  takes no heat, even at a negative price, and before a modest demand it
  takes that demand at most. A level within the bound can always stay
  within it, so a window with a house keeps a schedule. One value for
  every store with a house; it must be a number greater than 0, and it
  is not read without a house. The default applies to every run with a
  house, so their schedules change.
- Runs without a house are unchanged, and so is the result’s form.

## flextools 1.25.0

A heat pump’s hot-water cylinder and heating buffer share one
compressor. Up to now each store was optimised as its own heat pump, so
together they could draw up to twice the compressor’s nameplate.

- New: `add_tank_optimization(stores = )`, a character vector of store
  names behind one compressor (each matching `^[a-z][a-z0-9_]*$`).
  `opt_data` then carries `heat_demand_<store>`, `cop_<store>` and
  `flexible_<store>` per store (the unsuffixed columns are refused next
  to `stores`), and `Tcap`, `SOCmin`, `SOCmax`, `SOCini`, `loss`, `Pb`,
  `Pg`, `Hcap` and `Hloss` take one value per store (one value is
  recycled). Each store keeps its own balance, band, backup, house and
  unmet heat, and one schedule is solved for all of them with
  `sum(P_s) <= Pc` in every slot: the valve shares the compressor’s time
  within the slot. The objective sees every store’s compressor and
  backup heater, and `lambda` penalises changes of the summed compressor
  power. The value is the compressor’s total power, at or below `Pc`
  after rounding, and every attribute is a named list with one vector
  per store: `power_kw`, `level_kwh`, `backup_kw`, `unmet_heat_kw`, and
  `gas_backup_kw`, `house_heat_kw` and `house_level_kwh` for the stores
  that have them. One store in this form gives the results of the form
  without `stores`, and the form without `stores` is unchanged.
- New: `Tcap = 0` is a store that holds nothing, in both forms. Its heat
  in equals its heat out: without a house the compressor follows the
  demand up to `Pc` and the rest is unmet heat, and with a house it
  heats the house directly, pre-heating it ahead of a price peak.
  `SOCmin`, `SOCmax`, `SOCini` and `loss` are not read there (with
  `stores`, `NA` is accepted for them on such a store). Its rounded
  power keeps the level within half a rounding step of heat of 0.
  [`get_tank_unmet_heat()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_unmet_heat.md)
  takes `Tcap = 0` too.
- With `stores`, the stores’ `flexible_<store>` summing above
  `Pc + 0.01` in a slot is an error naming the first such `datetime`; a
  store-shaped argument of another length, `Pb` and `Pg` both above 0 on
  one store, or an `NA` in the band of a store that holds something is
  an error naming the argument and the store.

## flextools 1.24.0

EV sessions can carry their charging efficiency. Up to now normal
charging was lossless and V2G counted only a round-trip `discharge_eff`
for the whole run.

- New: the `sessions` of
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md),
  [`schedule_sessions()`](https://resourcefully-dev.github.io/flextools/reference/schedule_sessions.md)
  and
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  can carry an `Efficiency` column, a fraction in (0, 1\] per session
  (one per charger power class, fixed whatever the power). `Energy` is
  what reaches the battery and `Power` is drawn from the grid: at
  `Power` the battery gains `Power * Efficiency`. A session therefore
  needs `Energy / Efficiency` from the grid and charges for
  `Energy / (Power * Efficiency)` hours at full power. Without the
  column every session is lossless and the results are those of 1.23.0.
  An `Efficiency` that is NA, at or below 0 or above 1 is an error
  naming the sessions.
- [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  and
  [`schedule_sessions()`](https://resourcefully-dev.github.io/flextools/reference/schedule_sessions.md)
  (every method): the setpoints and the scheduler work in grid-side
  power and energy, so the grid capacities, the `energy_min` and
  `energy_max` shares and the charging time apply to
  `Energy / Efficiency`. A 10 kW session of 18 kWh at 0.9 draws 20 kWh
  from the grid, for 2 hours instead of 1.8.
- [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md):
  the efficiency applies to every charge (the battery gains
  `Power * Efficiency`) and every discharge (discharging `Power` to the
  grid takes `Power / Efficiency` from the battery), a round trip of
  `Efficiency^2`. The SoC tracking, the `soc_min` floor, the departure
  at `soc_final_min`, the headroom, `cycle_cost` and the `"cost"` and
  combined setpoints count it per session. A session at 0.9 that
  discharges 1 kWh to the grid loses 1.11 kWh of battery and charges it
  back with 1.23 kWh. The setpoint plans each profile as one fleet, so
  its discharge losses use one round trip per slot: the
  `Energy`-weighted mean `Efficiency^2` of the sessions connected in it
  (exact for one efficiency); the scheduler counts each session’s own.
- Deprecated: `smart_v2g(discharge_eff)`, superseded by the `Efficiency`
  column. It still works for sessions without the column; with the
  column it must stay 1, otherwise it is an error.
- New: with an `Efficiency` column, the returned `sessions` are
  battery-side: every row’s `Energy` (negative where it discharged),
  `EnergyToCharge` and `BatteryCapacity` count the battery. Two new
  columns carry the row’s losses in kWh, both at or above 0:
  `ChargingLosses` (grid-side energy charged minus what reached the
  battery) and `DischargeLosses` (what left the battery minus what
  reached the grid). A row’s grid-side energy is
  `Energy + ChargingLosses + DischargeLosses`. The `setpoints` and
  `demand` stay grid-side power.

## flextools 1.23.0

Under `opt_objective = "cost"`, a grid capacity the site breaks was not
lowered by the flexibility that had energy to give: a soft return to the
start state outranked the capacity, or a window was declared infeasible
before the capacity’s slack could act. Everywhere now, physical limits
and the comfort floor outrank the grid capacity, which outranks the
return to the reference state, which outranks the price.

- Fix:
  [`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md)
  under `"cost"` left the battery idle for a whole window when one of
  its slots was over `import_capacity` (or `export_capacity`) by more
  than the battery could cover. The import and export boxes stopped at
  the capacity while the capacity rows allowed a slack above it, so the
  window was infeasible and returned zeros without a word. The boxes now
  follow the slack (LP, MILP and QP), and a window that still has no
  solution is a warning naming it.
- Breaking:
  [`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md)
  under `"cost"` solves its windows in order, each starting at the state
  of charge the previous one ended at, and `SOCini` is the reference
  each window returns to. The return is soft: a window that breaks a
  capacity may end below (or, for an export breach, above) `SOCini` to
  lower the breach, and the next windows charge back to it where the
  capacities allow. A kWh of the return is priced above any price a
  stored kWh can earn and below the capacity’s penalty, so a window
  without a breach still ends at `SOCini`, as before. A 40 kWh battery
  at `SOCini = 80` next to a day at the 100 kW import capacity with an
  evening 20 kW above it lowered the breach by nothing (80 kWh over) and
  now by its 32 kWh (48 kWh over), and is back at 80 % the next day.
- Fix:
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  (every objective) kept a full tank closed through a grid capacity
  breach and ran the compressor in it. A window ending below its target
  paid the comfort floor’s price (80 x the heat price per kWh at 15
  minutes) against 10 x per kW of breach. The shortfall now has its own
  price, twice the dearest compressor heat per kWh (`2 / (cop * dt)`
  heat prices at the window’s lowest COP), above any price and below the
  capacity.
- Breaking:
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  ends every window at least as full as `Tcap * SOCini / 100` (the
  reference level), no longer as full as the window started. A tank
  drained in a breach is filled back by the next windows, and one that
  ends a window above the reference no longer raises the next window’s
  target. A run whose windows end where they start is unchanged.
- Fix:
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  gave up on an import breach it could not cover in full: where neither
  the capacity nor the vehicles’ reach could be met, the vehicles added
  nothing to the breach and, under `"cost"`, took nothing from it. They
  now hold the import at the lowest uniform level above the capacity
  that their energy and power sustain (found by bisection over the
  plan), with a message. A car with 14 kWh of headroom under a 7-hour
  breach of 10 kW holds it at 28 kW, 70 → 56.6 kWh over the capacity.

## flextools 1.22.1

- Fix:
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  and
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  returned segments without an end (`NA`) for sessions over the
  spring-forward night of a time zone with daylight saving time. Each
  time slot ended `resolution` minutes of clock time after it started,
  and in `Europe/Amsterdam` the 01:45 slot of 2050-03-27 then ends at
  02:00, which does not exist. A slot now ends `resolution` minutes of
  elapsed time later (03:00 CEST). On the fall-back night the slots
  ended an hour late or early, so a segment could overlap the next one
  or end before it started; the segments of a session are now contiguous
  there too.
- Fix:
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  with a time series whose last slot starts in the hour before the
  spring-forward gap (01:45 in `Europe/Amsterdam`) made no session of
  the last window responsive: the window’s end was `NA`.
- Fix:
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  stopped with “missing value where TRUE/FALSE needed” on a run too
  short for a full window that starts on a spring-forward day, with
  `window_start_hour` in the gap (2 in `Europe/Amsterdam`). The leading
  window now ends at the gap’s end.
- flextools needs lubridate 1.9.0 or later.

## flextools 1.22.0

- Breaking:
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  plans every session’s departure at `soc_final_min` and lets it hold up
  to `soc_max` above that.
  - With a `BatteryCapacity` column and no `StateOfCharge` column, a
    session arrives at `soc_final_min - 100 * Energy / BatteryCapacity`
    (until now at `soc_max` less its energy). One that would arrive
    below 0 % is an error naming it. A 70 kWh car with 21 kWh and
    `soc_final_min = 80` arrives at 50 %.
  - Every objective plans the departure at `soc_final_min` (a session
    with a `StateOfCharge` column at
    `StateOfCharge + 100 * Energy / BatteryCapacity`), a lower bound. A
    session leaves lower only where the grid capacities cannot fit its
    energy, by no more than they force, and never below what it arrived
    with. Until now it could be lowered only down to `soc_final_min`,
    and with the default `soc_final_min = soc_max` not at all: the
    capacity was relaxed for it. A 4-hour session of 21 kWh with 4 kW of
    room under the import capacity leaves at 72.9 % under every
    objective.
  - The vehicles are never drained for a breach the rest of the site has
    without them: where it breaks the import capacity on its own (or the
    export capacity with the uncontrolled fleet), the setpoint and the
    scheduler hold them only to adding nothing to it. Where they can,
    they still discharge into it and charge it back.
  - Between the departure level and `soc_max` lies headroom:
    `soc_max - soc_final_min` of the battery, never above `soc_max`. A
    session charges into it only where its objective gains, absorbing
    export or an export breach, or discharging it later to lower a peak,
    meet the import capacity or (under `"cost"` and combined objectives)
    earn a price spread that pays for `discharge_eff` and `cycle_cost`.
    What it holds there when it leaves is never owed back: no objective
    discharges a session down to its departure level, and none rewards
    leaving above it. The exact final level of 1.17.0, whose forced
    give-back discharged into export, does not return. The car above,
    plugged in from 08:00 to 21:00 at a site exporting 25 kW against a
    10 kW export capacity from 10:00 to 15:00 and importing 30 kW
    against 20 kW from 17:00, charges to 100 % in the export breach
    under `"capacity"` and `"grid"`, gives most of it back in the
    evening breach and leaves at 81.3 %. Both breaches come down by more
    than 10 kWh against no headroom.
  - The setpoint first plans each window with every session’s energy due
    at its departure and the headroom on top, under the capacities as
    given, then within the vehicles’ reach, then against what the rest
    of the site already breaks. Only where none of those fits does it
    drop energy, without headroom. Under `"capacity"` the slice may
    charge into the headroom (counted as energy moved, so it shifts no
    more than it must) and never gives it back except to cut a breach.
  - The scheduler charges a session into its headroom only where the
    setpoint asks for more than the sessions charge towards their
    energy, and never ahead of the setpoint’s cumulative energy, nor
    under `opt_objective = "none"`, whose setpoint is a limit. The
    default `soc_final_min = soc_max` leaves no headroom.
- Fix: the `"cost"` objective of
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  discharged and charged back for nothing at a flat price (37.5 kWh in a
  day for one car next to a 5 kW load at 0.25 EUR/kWh). HiGHS stopped at
  its default relative MIP gap (1e-4), measured against the whole
  window’s cost with the site’s fixed import, which is larger than the
  tie-break that rules such a round trip out. The V2G windows now solve
  to a zero relative gap.
- The internal `v2g_energy_min_ratio()` is gone (the minimum share is
  the arrival level now), and `capacity_window()` takes the V2G
  `headroom`.

## flextools 1.21.0

- [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  takes `Hcap` and `Hloss` (default `NULL`, both or neither): the house
  a space-heating tank heats, as a second, lossy store behind the tank
  (a “virtual RC battery”). `Hcap` is the heat its interior holds
  between its setpoint and the top of its comfort band (kWh), `Hloss`
  the share of that heat it loses per hour (%). The tank passes heat
  `F >= 0` to the house, whose level `R` serves the demand:
  `S[t] = k * S[t-1] + (cop * P + B + H - F) * dt` and
  `R[t] = kh * R[t-1] + (F - Q) * dt`, with `kh = (1 - Hloss/100)^dt`,
  `0 <= R <= Hcap` (the floor at the setpoint hard) and no cap on `F`.
  The end-of-window rule is on `S + R`, soft as before. The house starts
  the run at its setpoint and carries across windows like the tank; the
  tank’s band, its soft floor, `Pb`, `Pg` and their order are unchanged,
  and demand neither store can serve is unmet heat. Two attributes come
  back with a house: `house_heat_kw` (`F`, the tank’s demand: pass it as
  the `heat_demand` of
  [`get_tank_level()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_level.md)
  and
  [`get_tank_unmet_heat()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_unmet_heat.md))
  and `house_level_kwh` (`R` at the start of each slot). The house’s
  losses follow exactly from `house_heat_kw`. A 2 kWh tank with a 2 kW
  compressor (COP 3) and 2 kW of heat all day, at 1 EUR/kWh from 17:00
  to 21:00 and 0.2 otherwise: a 30 kWh house losing 3 %/h is heated to
  6.4 kWh before the peak, the compressor stays off through it, and the
  day costs 3.24 EUR instead of 4.80. One of `Hcap` and `Hloss` without
  the other, `Hcap` at or below 0 or `Hloss` outside \[0, 100) is an
  error naming it. Without them the results are those of 1.20.0, with no
  new attribute.

- The thermal optimization article explains how to use
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  for cooling, by reading every quantity as cold instead of heat: the
  cooling demand as `heat_demand`, the chiller’s EER as `cop`, and a
  house pre-cooled below its setpoint as the house store. A chiller
  without a buffer runs with a very small tank.

## flextools 1.20.0

- [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  takes `Pg` (default `NULL`), the rating of a gas backup in kW thermal,
  such as the boiler of a hybrid heat pump. Its heat `H` enters the
  tank’s balance next to the compressor’s,
  `S[t] = k * S[t-1] + (cop * P + B + H - Q) * dt`, with `0 <= H <= Pg`
  in every slot, also where the COP is 0. Unlike the resistive backup
  heater `Pb`, its heat is not electric load: it is not in the net flow
  any objective sees, nor in the import and export capacities or their
  slack. It ranks like the backup heater (`2 * h` per kW of heat,
  without the electricity): it runs only for the heat the compressor
  cannot give, before a missed grid capacity and before the comfort
  floor, never to absorb a surplus, and the gas is not priced against
  electricity. Its heat per slot comes back as
  `attr(result, "gas_backup_kw")`, rounded like `backup_kw`, which stays
  the resistive heater’s. A 3 kWh tank with a 1 kW compressor (COP 3)
  and an evening peak of 6 kW for three hours under a 0.5 kW import
  capacity: a 5 kW backup heater shares the capacity with the compressor
  and leaves 10.5 kWh unmet, a 5 kW gas backup gives the 10.5 kWh with
  the import within the capacity. `Pb` and `Pg` both above 0 is an error
  naming both. With `Pg = NULL` or 0 the results are those of 1.19.5,
  with no new attribute.
  [`get_tank_level()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_level.md)
  and
  [`get_tank_unmet_heat()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_unmet_heat.md)
  take the gas backup’s heat as their `backup`.

## flextools 1.19.5

- Fix:
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  failed on heat pumps of a few MW with “the solver failed on the window
  starting at …” (“OSQP: maximum iterations reached” or “OSQP: primal
  infeasible”), although the window has a solution. OSQP saw the level
  scaled to the band but the powers in kW, so the same site at twice the
  size was a different problem to it: the hospital of 1.19.4 solved, the
  same hospital at twice its size (a 2 MW heat pump and a 2624 kWh tank)
  did not. OSQP now solves the powers in units of the compressor cap (or
  of the power that fills the band in one slot, when smaller), so a site
  of any size is the same problem. The pinned tank runs are unchanged,
  and all of them, scaled up a thousand times, now solve.

## flextools 1.19.4

- Fix:
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  failed on large tanks with “the solver failed on the window starting
  at …”, although the window has a solution. OSQP stops at a relative
  accuracy, on a level scaled to the top of the band, so how far the
  exact level of its solution may miss the band grows with the tank. The
  check of that level allowed only 0.001 kWh. A hospital tank of 1312
  kWh with a 1000 kW compressor and a 500 kW backup heater ended a
  window 0.078 kWh above its top, and the soft retry of the window then
  stalled (“OSQP: maximum iterations reached”). The check now allows
  1e-4 of the top (0.01 % SOC, the smallest step of the SOC that
  flextools reports), and at least 0.001 kWh as before, so small tanks
  are unchanged.

## flextools 1.19.3

- Fix:
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  discharged into export with several user profiles under the `"grid"`,
  `"capacity"` and combined objectives. The setpoint plans the profiles
  one after the other, and the discharge floor (discharge only to cut
  import) counted the uncontrolled charge of the profiles not planned
  yet. A profile discharged to cut that import, the other profile then
  moved its charge away, and the fleet discharged into a slot where the
  site exported. The floor now counts only the load that is decided: the
  rest of the site, the profiles already planned and the non-responsive
  sessions of the others. Two cars of two profiles next to a site
  exporting 3.9 kW at 09:00 discharged 7.1 kW there (3.55 kW each); they
  now discharge 0.
- Fix: under a `charging_power_min` above 0,
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  raised every discharge below the minimum to the minimum wherever the
  session’s `soc_final_min` deadline allowed it, ignoring both the
  setpoint and the import capacity. A car of 21 kWh on a 70 kWh battery,
  08:00 to 18:00, next to 11 kW of fixed load until 16:00 under a 13 kW
  import capacity and a 4 kW minimum: the “grid” setpoint asked -0.1 kW
  until 16:00, the car discharged 4 kW from 08:00 to 13:45 (23 kWh), had
  no room to charge it back, and broke the capacity from 15:00 (22 kW)
  to leave at 80 %. Such a discharge is now decided for the fleet, like
  a charge below the minimum: sessions discharge at the minimum one at a
  time only while the slot is above the import capacity, or while the
  setpoint still asks for a whole minimum that the session can charge
  back to its full target. The car now waits until 16:00 and leaves with
  all 21 kWh within the capacity.

## flextools 1.19.2

- Fix:
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  split a session that crosses an optimization window boundary by
  connection time also where its nominal `Power` is below
  `charging_power_min`. Such a session is never responsive and should
  charge as uncontrolled, but the share of the next window charged there
  at its start. Two 3.7 kW vans of 22 and 11 kWh plugged in from 17:00
  to 07:00 with a 4 kW minimum and the window starting at 06:00: the 22
  kWh van ended with 0.32 kW at 22:30 and charged its last 1.57 kWh at
  06:00 instead of finishing at 22:57. A session below the minimum is
  now split as it charges uncontrolled, and the schedule equals the
  uncontrolled one.
- Fix:
  `schedule_sessions(method = "curtail", allow_interruptions = TRUE)`
  stopped sessions whose nominal power is below `charging_power_min`.
  They are not flexible and now always charge as uncontrolled. Through
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  such sessions were already never responsive.

## flextools 1.19.1

- Fix: under a `charging_power_min` above 0,
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  stopped sessions in a slot until it was at or below the setpoint, also
  where the setpoint was below the import capacity. A “grid” setpoint
  that spreads a small fleet over the night sits below one session’s
  minimum, so every session stopped in every slot and they left at
  `soc_final_min` with energy the capacity had room for. Sessions now
  stop only until the slot is within the `import_capacity` (or at or
  below the setpoint where that is higher). Two 11 kW vans of 22 and 11
  kWh overnight with a 4 kW minimum, 70 kWh batteries,
  `soc_final_min = 80` and 4 kW of room under the import capacity got 10
  of their 33 kWh with an 11 kW peak in 1.19.0; they now get all 33 kWh
  and never draw more than the 4 kW of room. A setpoint given directly
  to the scheduler (no capacity) keeps the 1.19.0 rule.
- Fix: the same for
  `smart_charging(method = "curtail", allow_interruptions = TRUE)`.
  Sessions still curtail as the setpoint asks, but stop only until the
  slot is within the `import_capacity` of `opt_data` (or at or below the
  setpoint where that is higher), and without an import capacity they do
  not stop. The same two vans got all 33 kWh in 1.19.0 but were stopped
  all night and peaked at 22 kW at 05:00, 18 kW above the room; they now
  charge one at a time at 4 kW and never draw more than the room.
  [`schedule_sessions()`](https://resourcefully-dev.github.io/flextools/reference/schedule_sessions.md)
  with a setpoint given directly keeps the 1.19.0 rule, unless the
  setpoint has a `power_cap` column.

## flextools 1.19.0

- [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  and
  [`schedule_sessions()`](https://resourcefully-dev.github.io/flextools/reference/schedule_sessions.md)
  take `allow_interruptions` (default `FALSE`), read only with
  `method = "curtail"`. With `TRUE`, a time slot first curtails every
  flexible session down to its minimum, as before, and where that is not
  enough it stops sessions (0 kW) one at a time until the slot is at or
  below the setpoint. It stops them in the priority order of
  `method = "interrupt"`, and only those that `"interrupt"` could stop:
  a session that could no longer charge its `energy_min` share at
  nominal power in the rest of its connection keeps charging. A stopped
  session frees the power it charges at after curtailing; when that is
  more than the slot needs, the sessions still charging take the rest
  back. Every slot power is then 0 or between `charging_power_min` and
  the nominal power, except in a session’s last charging slot. An 11 kW
  session of 11 kWh with `charging_power_min = 4` and a setpoint of 0 kW
  for four hours charges 0 kW there and 11 kW after, where it charged 4
  kW throughout before. With `FALSE`, or with `charging_power_min = 0`,
  the schedule is unchanged.
- [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  no longer raises every charge below `charging_power_min` to the
  minimum. Among the sessions of a slot that the setpoint leaves
  charging between 0 and the minimum, it now stops them one at a time,
  most flexibility left first, until the slot is at or below the
  setpoint, and raises the rest to the minimum. A session that must
  charge in that slot to leave at its full target stops only as far as
  the import capacity needs. The same 11 kW session (50 kWh battery at
  50 %) under a 2 kW setpoint now charges 0 kW instead of 4 kW; up to
  1.18.2 it reached 0 only where the setpoint was 0 kW or less.
  Discharges below the minimum are unchanged.

## flextools 1.18.2

- Fix:
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  failed with “OSQP: maximum iterations reached” on small tanks on a day
  without heat demand, although the window has a solution. A 50 L
  space-heating tank between 25 and 35 °C (0.58 kWh) with a 4 kW
  compressor, PV, no heat demand and a COP swinging between 3 and 6
  stalled on its window and on the soft retry, and with
  `on_failure = "error"` stopped the run. With the level in kWh next to
  powers in kW, OSQP’s adaptive step size stalled on tanks under about 1
  kWh. OSQP now solves the level as a fraction of the top of the band,
  whatever the tank’s size (the balance, the bounds, the rounding room
  below the top and the price of going below the floor scaled with it),
  and that window solves in about 5000 iterations. A window OSQP still
  stops on at its iteration limit is solved once more with a fixed step
  size, before the soft retry and before it counts as failed. The
  tolerances and the iteration limit are unchanged, and so are `"cost"`
  windows, which HiGHS solves.
- Windows that solved before give the same unrounded schedule within
  1e-6 kW, except where the earlier solve itself stopped further from
  the optimum: on the soft floor (up to 1e-4 kW either way, 5e-6 kW
  apart) and on a 30 kWh tank with a combined objective (1.7e-5 kW
  before, 1e-7 kW now). Where the unrounded power lies exactly between
  two 0.01 kW steps, which happens on fixtures with round numbers, a
  slot can round to the other step.
- Fix: a window drained from the rounding room below the top of the band
  to the inlet temperature failed the check of the soft floor, by half a
  rounding step, and ran `flexible`.
- Fix: where the compressor was at its cap (or off), the backup heater’s
  power was rounded on its own, with nothing to make up its rounding. A
  peak that needs a backup power on a rounding tie in each slot (2.005
  kW for 3 hours) could round down in every slot and leave the tank a
  whole step of heat short, reported as unmet heat, depending on the
  last bits of the solution. The backup heater now tracks the level
  there, as the compressor does elsewhere, so the level stays within
  half a rounding step of the plan.

## flextools 1.18.1

- [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  no longer curtails a session below its full energy for an import
  capacity that another session’s discharge already makes room for.
  Where the fleet setpoint goes below the import capacity, the scheduler
  now first discharges what can still be charged back, and only then
  curtails below the full target for what the capacity still needs. Down
  to the capacity the order is unchanged. Two vehicles (30 kWh until
  07:00 and 20 kWh until 21:00) under a 20 kW import cap with a 12 kW
  evening load under `"grid"`: the second left with 14 of its 20 kWh
  (91.4 %) in 1.18.0 although the site never exceeded 13.6 kW; it now
  leaves with all 20 kWh.

## flextools 1.18.0

- Breaking:
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  replaces the exact final State-of-Charge (`soc_final`) with a minimum,
  `soc_final_min` (in %, default `soc_max`,
  `soc_min <= soc_final_min <= soc_max`), and no longer charges ahead.
  - A session’s `Energy` is what it charges to reach `soc_max`. With a
    `BatteryCapacity` column and no `StateOfCharge` column, each session
    arrives at `soc_max - 100 * Energy / BatteryCapacity` (until now at
    50 % without `soc_final`). One that would arrive below 0 % is an
    error naming it. A `StateOfCharge` column still sets the arrival.
  - Every objective aims for `soc_max` at departure, and a session
    leaves lower, down to `soc_final_min`, only where the grid
    capacities cannot fit its full energy. Without `BatteryCapacity` it
    applies to the battery derived from the energy (a session arriving
    at 50 % with `soc_final_min = 80` must charge at least 60 % of its
    energy).
  - [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
    no longer takes `energy_min` and `energy_max`: V2G is set with the
    State-of-Charge only. `soc_final_min` replaces `energy_min` (with
    the default 50 % arrival, `energy_min = 0.8` is
    `soc_final_min = 90`) and `soc_max` replaces `energy_max`
    (`energy_max = 0.8` is `soc_max = 90`).
    [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
    keeps both.
  - Charging ahead above the departure level, and the scheduler’s forced
    discharge of it before departure, are gone. Nothing has to be given
    back any more, so a session no longer discharges while the site
    exports, nor in an evening peak on a day without an import breach,
    just to leave at an exact level. Over a V06-like month (a midday
    export breach, an evening import peak and 20 vehicles a weekday)
    with `soc_final_min = 80`, the `"capacity"` fleet never discharges
    into export, discharges on days without an import breach only to
    make room for charging in the export breach, and every vehicle
    leaves at 80 % or more (99.9 % on average).
  - `discharge_eff` and `cycle_cost` work as before: what a session
    discharges, grossed up by `1 / discharge_eff`, is charged back
    before it leaves, or it leaves lower but still at `soc_final_min` or
    above.
- The V2G scheduler meets a setpoint below the sessions’ power in
  stages: first it postpones charge, then it curtails below the full
  energy, then it discharges what the sessions can still charge back,
  and last it discharges below their full energy. It curtails and
  discharges below the full energy (towards `soc_final_min`) only as far
  as the import capacity needs. Elsewhere a setpoint below what the
  sessions can postpone comes from planning the fleet as a whole, so
  they keep their energy. Until now every flexible session was cut in
  proportion to its whole range, so a session that had finished charging
  discharged into another one that was still charging. The default V2G
  results change slightly (the default totals of the tests: 1021.03
  instead of 1020.98 kWh net, 1632.27 instead of 1633.94 kWh of absolute
  load).
- When even the minimum energy does not fit under the grid capacities,
  the V2G setpoint no longer delivers exactly that minimum. It relaxes
  the caps as far as the minimum-energy profile needs, then adds as much
  energy on top as fits with no more import than that. Only an import
  breach needs less energy; an export breach needs more, and the minimum
  alone made it worse.
- Fix: in the second pass of the V2G discharge losses (`"cost"` and
  combined objectives with `discharge_eff < 1` and a `soc_final_min`
  below `soc_max`), the energy reward counted the grid-side energy, so a
  discharge and its recharge earned reward. The fleet then discharged at
  full power where the price spread did not pay for the losses. The
  reward now counts the energy delivered, as the energy row does.
- Fix:
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  with `opt_objective = "none"` gave a NaN setpoint to a profile with no
  grid capacity left in the window: none from the grid, or all of it
  taken by the inflated setpoints of the profiles scheduled before. Its
  setpoint is now zero (with `method = "none"`, its demand was NA).
- The internal `headroom` of
  [`get_flex_envelope()`](https://resourcefully-dev.github.io/flextools/reference/get_flex_envelope.md)
  and of the V2G and capacity window solvers is gone. The one-way paths
  are unchanged.

## flextools 1.17.1

- The `"capacity"` objective of
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  and
  [`optimize_demand()`](https://resourcefully-dev.github.io/flextools/reference/optimize_demand.md)
  no longer hangs on some windows (seen with V2G charging ahead,
  `soc_max` above the departure level). The breach was a QP on the
  squared excess over the caps, solved by HiGHS’s active-set QP solver.
  Two things made it ill posed:
  - It carried the shift and discharge columns of the later tie-breaks:
    free columns with no cost and no upper bound, so its optimum set was
    unbounded. The breach and the energy moved are now solved without
    them; they join only in the stages that price them.
  - Its optimum is a degenerate vertex (many slots exactly on their cap
    with no excess, more active constraints than columns), on which the
    active-set solver cycled. No reformulation of the QP avoided that,
    so the breach is now brought down lexicographically from the largest
    excess with a sequence of LPs: each minimises the largest excess
    left among the slots not yet fixed, and fixes the slots that cannot
    go lower. A window whose breach can be removed is unchanged. A
    window that cannot remove it keeps the same meaning (the largest
    excess comes down first), but the excess left below the largest is
    now the lexicographic minimum instead of the least sum of squares.
    In practice the two hardly differ: the
    [`optimize_demand()`](https://resourcefully-dev.github.io/flextools/reference/optimize_demand.md)
    golden, whose windows cannot meet the cap, is unchanged, and over a
    month of a V2G fleet no slot moves by more than 0.08 kW, except in
    the window 1.17.0 never finished. The iteration limit and
    regularised retry of 1.17.0 are gone: the retry had no iteration
    limit itself and was where a stalled window ran without end.

## flextools 1.17.0

- Breaking: the State-of-Charge of
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  is in %, as in
  [`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md):
  `soc_min` (default 20, was 0.2) and the `StateOfCharge` column of
  `sessions` (default 50, was 0.5), as well as the new `soc_max` and
  `soc_final` below. An old call with `soc_min = 0.2` now means 0.2 %.
  The returned `sessions` carry `StateOfCharge` in % too.
- [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  gains `soc_max` (default 100, `soc_min < soc_max <= 100`), the
  State-of-Charge ceiling of the V2G batteries. `soc_min` and `soc_max`
  are always their limits:
  - A session with a `BatteryCapacity` may charge ahead, above the level
    it leaves with, up to `soc_max`, and give it back before it leaves.
    Until now the fleet could never hold more than its uncontrolled
    profile had charged, so a vehicle could only discharge what it had
    time to charge back after. With a 70 kWh battery arriving at 66 %
    and leaving at 80 %, `soc_max = 100` lets it absorb 14 kWh more of a
    midday PV export and discharge them in an import peak that lasts
    until it leaves, under every objective. It still leaves at
    `StateOfCharge + 100 * Energy / BatteryCapacity`: the scheduler
    discharges what is left above that level before departure, whatever
    the setpoint.
  - A session whose departure level would be above `soc_max` charges
    only up to it (with a message), and a session arriving at or above
    `soc_max` is an error.
  - A battery derived from the session’s energy (no `BatteryCapacity`
    column) leaves full, so it has no room to charge ahead: those
    results are unchanged. A `soc_max` at the departure level of the
    sessions gives the results of 1.16.0.
- [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  gains `soc_final` (default `NULL`, in %), the State-of-Charge every
  V2G session leaves with. With a `BatteryCapacity` column it sets each
  session’s arrival State-of-Charge,
  `soc_final - 100 * Energy / BatteryCapacity`, instead of a
  `StateOfCharge` column (giving both is an error). Like `SOCmin`,
  `SOCmax` and `SOCini` of
  [`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md),
  it stays within the limits: above `soc_max` it is lowered to `soc_max`
  (with a message), below `soc_min` it is an error, and so is a session
  whose energy does not fit below it.
- [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  gains `cycle_cost` (default 0), the degradation cost of one full cycle
  of a V2G battery, in Euro per `BatteryCapacity` kWh discharged, as in
  [`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md).
  Divided by the battery capacity (the mean of each profile’s responsive
  sessions) it prices every kWh discharged to the grid under the
  `"cost"` objective, so the fleet no longer discharges for a price
  spread (net of `discharge_eff`) below it; a combined objective `w`
  counts `(1 - w)` of it. The `"grid"` and `"capacity"` objectives,
  which discharge only to cut import and carry no prices, do not count
  it.
- Fix: the `"capacity"` objective could hang in HiGHS’s QP solver on a
  degenerate breach (seen with `soc_max`). The breach QP now has an
  iteration limit and, when it hits it, solves again with a stronger
  regularisation.

## flextools 1.16.0

- [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  accepts a `BatteryCapacity` column (kWh) in `sessions`, the battery
  size of each vehicle. Until now every session’s battery was derived
  from the session, `Energy / (1 - StateOfCharge)`, as if it always left
  full: a small session was a small battery with almost nothing to
  discharge. With `BatteryCapacity` the session leaves at
  `StateOfCharge + Energy / BatteryCapacity`, and it can discharge
  `(StateOfCharge - soc_min) * BatteryCapacity` (the reserve of the
  setpoint and the floor of the scheduler). On a 70 kWh battery with
  `soc_min = 0.2`, a 10 kWh session arriving at 66% has 32.2 kWh to
  discharge (13.5 kWh when derived), and a 40 kWh session arriving at
  23% has 2.1 kWh. A session arriving below `soc_min` still charges up
  to the floor first, now the floor of its own battery. Without the
  column nothing changes.
- [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  stops, naming the sessions, when a `BatteryCapacity` is not a positive
  finite number or when a session does not fit in its battery,
  `Energy > BatteryCapacity * (1 - StateOfCharge)`.

## flextools 1.15.0

- `opt_objective = "capacity"`
  ([`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md),
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md),
  [`optimize_demand()`](https://resourcefully-dev.github.io/flextools/reference/optimize_demand.md))
  no longer falls back to the `"grid"` objective on the whole window
  when a breach cannot be removed. That fallback reshaped every slot of
  the window, also those within the caps: a site that exports above
  `export_capacity` at noon, more than the fleet can absorb, got its
  evening import, well within `import_capacity`, flattened. The capacity
  slice is now chosen with soft caps: it brings the excess over the caps
  down as far as the flexibility allows (largest excess first, each slot
  at most at its original excess), with the least energy moved. As
  before, only that slice is placed with the `"grid"` objective, on top
  of the untouched rest of the load, and a window without a breach comes
  back unchanged. Where the breach could be removed, the result is
  unchanged.

- `smart_v2g(opt_objective = "capacity")`: the slice may now include
  discharge. The fleet discharges while the site imports (within the
  connected power, only to cut import, see
  [`v2g_discharge_floor()`](https://resourcefully-dev.github.io/flextools/reference/v2g_discharge_floor.md))
  and charges that energy back in an export breach, within the departure
  deadlines and `soc_min`; among slices of equal energy it discharges
  the least. The slice is placed charge-only: until now the `"grid"`
  placement could discharge the rest of the fleet to flatten import
  within the cap.

- On a test site that imports in the morning and exports above a 50 kW
  cap at noon (more than the fleet can absorb), with an evening import
  well within its cap, the export above the cap drops from 227 kWh to
  167 kWh
  ([`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md))
  and to 131 kWh
  ([`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)),
  as in 1.14.1, but the evening is no longer touched: 1.14.1 changed 72
  kWh and 112 kWh of it (discharging 22 kW in V2G), flattening the
  evening peak from 82 kW to 60 kW.

- The `"grid"`, `"cost"` and combined objectives are unchanged.

## flextools 1.14.1

- Fix:
  [`get_tank_unmet_heat()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_unmet_heat.md)
  (and so `attr(, "unmet_heat_kw")` of
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md))
  left out the standing loss below the comfort floor, and dropped every
  slot whose gap was within half a rounding step of the power. A
  schedule that serves the demand but ignores a 1 %/h loss drains a 2.33
  kWh tank from its top through its floor to empty, a few Wh per slot at
  15 minutes, and read 0 unmet heat all the way. The heat the tank gives
  from below its floor now counts whether it goes to the demand or to
  the loss, and a gap within a rounding step is carried over instead of
  dropped: the level climbing back cancels it, and it counts once the
  gaps add up beyond that step. The unmet heat of a tank that never goes
  below its floor is still 0, and so is a level wiggling by a rounding
  step around it.

- Fix:
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  could leave the level above `SOCmax`. The compressor power is rounded
  to the nearest 0.01 kW, which moves the level by up to half a step of
  heat, 0.005 x COP x the slot length: 0.0075 kWh at COP 6 and 15
  minutes, 0.3 % of a 2.33 kWh tank. Where the solver planned the level
  at the top, that rounding went above it. A lossy tank, held at its top
  by a few Wh per slot, sits there the longest. The solver now keeps
  that half step free below the top (except where the level cannot get
  down to it yet, which needs no rounding), and the rounding rounds down
  where the nearest step would still go above the top, so the optimised
  level stays within `[0, SOCmax]`.

## flextools 1.14.0

- `smart_v2g(opt_objective = "cost")` now minimises the energy cost of
  the site, `sum(import * price_imported - export * price_exported)`
  (plus the turn-up and turn-down prices, as in
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)),
  with charge and discharge. Until now it reused the `"grid"` objective
  with the message “Cost-based optimisation is not yet implemented for
  V2G”. The fleet charges in the cheap slots and discharges in the
  expensive ones, within the same constraints as `"grid"`: the power of
  the connected vehicles, their departure deadlines and SoC floor,
  `energy_min`/`energy_max`, and the import and export capacities, with
  the same fallbacks when they cannot all be met. As in
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md),
  the site never imports and exports in the same slot.
- Under `"cost"` the fleet may discharge into export, which 1.13.1
  forbade for every objective: it does when the export price pays for
  the energy charged back later (an evening export price above the
  night’s import price), and never when the export earns nothing (a tiny
  tie-break price on the discharge and the export makes it cut import
  first). With a fleet that can discharge more than the site’s evening
  load and an export price equal to the import price, this lowers the
  energy cost of the test case from 13.97 to -0.90; with an export price
  below every import price the fleet still only cuts import. `"grid"`,
  `"capacity"` and combined objectives keep the discharge floor of
  1.13.1.
- Under `"cost"` and combined objectives the setpoint counts the
  discharge losses: every kWh discharged is charged back as
  `1 / discharge_eff` kWh, as the scheduler counts it, so the fleet
  discharges only when the price spread covers the losses. With a flat
  export price of 0.15 against a night import price of 0.10, the cost
  setpoint exports at `discharge_eff = 0.8` (0.15 x 0.8 \> 0.10) and not
  at 0.6. The setpoint plans without the losses first, then re-solves
  with them in the slots that discharge, which keeps the problem convex
  without letting the solver invent losses to charge more energy. The
  `"grid"` and `"capacity"` setpoints are unchanged.
- Fix: with `discharge_eff` below 1, the V2G scheduler let a session
  discharge as much as its energy deadline and SoC floor allowed in
  grid-side kWh, but every kWh discharged costs `1 / discharge_eff` kWh
  of battery and of energy to charge back. A session that discharged up
  to that limit left short of its energy (19.25 of 22 kWh at
  `discharge_eff = 0.5`) or went below its SoC floor. The allowed
  discharge is now scaled by `discharge_eff`.
- `discharge_eff` is documented as the round-trip efficiency (grid -\>
  battery -\> grid): the sessions’ `Energy` is grid-side, as metered at
  the charge point, so it already includes the charging losses, which is
  why there is no `charge_eff`.
- A numeric `opt_objective` (`w` between 0 and 1) now blends the two
  objectives in
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  as in
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md):
  `w` weighs the squared net power (normalised by the squared mean
  import price) and `1 - w` the cost. `w = 1` gives the `"grid"` results
  and `w = 0` the `"cost"` results. It used to reuse the `"grid"`
  objective with the message “Combined optimisation is not yet
  implemented for V2G”.
- Under `"cost"` and combined objectives, `lambda` penalises the change
  of the setpoint between slots, as in
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md);
  under `"grid"` it still penalises the deviation from the original
  profile.

## flextools 1.13.1

- [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  no longer discharges a vehicle in a slot where the site already
  exports, whatever the `opt_objective`. The setpoint places the energy
  by minimising the squared net power (directly for `"grid"`, and for
  `"cost"` and combined objectives, which reuse it; for the shifted
  energy under `"capacity"`), which traded a shallow export for a deeper
  one: it discharged into the morning’s PV surplus to charge more at
  noon, adding export and, next to an export limit, export above
  `export_capacity`. The fleet now discharges only to cut import, down
  to a net power of 0 (or to a negative `import_capacity`, which asks
  the site to export), so its export breaches are never worse than those
  of uncontrolled charging.

## flextools 1.13.0

- **Breaking:** `charging_power_min` is now always a power in kW, in
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md),
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  and
  [`schedule_sessions()`](https://resourcefully-dev.github.io/flextools/reference/schedule_sessions.md).
  Up to 1.12.0 a value below 1 was a share of the nominal power, so
  `charging_power_min = 0.5` meant 50% and now means 0.5 kW: callers
  passing a share must pass the kW value instead. The default of
  [`schedule_sessions()`](https://resourcefully-dev.github.io/flextools/reference/schedule_sessions.md)
  goes from 0.5 (50%) to 0. A value that is not a single number of at
  least 0 is an error.
- One minimum applies to charging and to discharging: with
  `charging_power_min = 4`, `method = "curtail"` curtails down to 4 kW
  and no further, and
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  charges or discharges at 4 kW or more, or not at all. A session may
  still charge less than the minimum in its last charging slot, where it
  only needs that much to finish (the tail of its charge).
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  used to push a discharge inside `(-min, 0)` to the SoC floor’s limit,
  so a session the floor allowed only -2 kW discharged at -2 kW against
  a 4 kW minimum; it now does not discharge in that slot.
- A session whose nominal `Power` is below `charging_power_min`
  (e.g. 3.7 kW against 4 kW) is **not flexible**, in both functions and
  whatever the `method`: it is never responsive, charges as uncontrolled
  (never curtailed, never discharged), and the setpoint carries its load
  as fixed instead of planning flexibility it cannot give.
- **Departure deadlines in the setpoint.**
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  and
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  merge the sessions of a profile into one flexible load, and the
  setpoint could postpone energy owed to a car that leaves early into
  the slots of the cars that stay longer, forcing the scheduler to catch
  up before each departure. The setpoint now keeps, at every slot, at
  least the `energy_min` share of the energy of the sessions that have
  already departed. A new internal helper,
  [`get_flex_envelope()`](https://resourcefully-dev.github.io/flextools/reference/get_flex_envelope.md),
  computes this and the existing nominal-power ceiling (`LFmax`) once
  for both functions.
- [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  plans charge and discharge only while vehicles are connected: its
  setpoint is bounded by the nominal power of the connected responsive
  sessions (and `load_capacity`) in both directions, where it used to
  have no bound and could discharge with no vehicle plugged in. Its
  cumulative load never drops below the energy owed to the departed
  sessions minus what the connected ones can still discharge down to
  their SoC floor. When a grid capacity asks for more than the connected
  vehicles can give (an import cap of -20 kW with 15 kW plugged in, or a
  cap before the first arrival), the setpoint approaches it as far as
  their power allows, with a message, before falling back to relaxing
  the capacity to the original profile.
- [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  reads the arrival State-of-Charge of each session from a new optional
  `StateOfCharge` column of `sessions` (a fraction,
  `0 <= StateOfCharge < 1`, default 0.5 when the column is absent), and
  gains `soc_min` (last, default 0.2, `0 <= soc_min < 1`), the SoC floor
  of every session. Both used to be fixed at 0.5 and 0.2 inside the
  scheduler. The battery capacity is `Energy / (1 - StateOfCharge)`: the
  session’s energy takes it from its arrival SoC to full (twice the
  energy at 0.5, as before). With `energy_max` below 1 a session leaves
  below full, at `StateOfCharge + energy_max * (1 - StateOfCharge)`. A
  session that arrives below its floor charges up to the floor first, as
  fast as it needs to, and can neither be curtailed nor discharge before
  it reaches it.

## flextools 1.12.0

- New
  [`get_tank_unmet_heat()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_unmet_heat.md):
  the unmet heat of any tank schedule (the heat that would have been
  required in each slot to keep the tank at least at its comfort floor),
  such as the static schedule’s.
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  computes its `unmet_heat_kw` attribute with it, so both share one
  definition.
- [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  gains `on_failure` (last, default `"flexible"`): with `"error"`, a
  window the solver fails on stops with an error naming its first
  `datetime` and the solver status, instead of running `flexible` with a
  message.

## flextools 1.11.0

- [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  gains a resistive **backup heater** and a **soft comfort floor**, so
  every window has a schedule. The new argument `Pb` (last, default
  `NULL`) is the backup heater’s rating in kW electric (= kW thermal,
  COP 1); `NULL` or 0 means none. The balance becomes
  `S[t] = S[t-1] * (1 - loss/100)^dt + (cop * P + B - heat_demand) * dt`
  with `0 <= B <= Pb` (also where `cop = 0`). The level is measured
  above the **inlet water temperature** (`SOC = 0`, where the tank gives
  no more heat). When the compressor and the backup heater cannot hold
  `SOCmin`, the tank cools below it, down to the inlet temperature at
  most, and the **unmet heat** is the heat that would have been required
  to keep it at least at its floor (the heat it gives below the floor,
  plus the demand it cannot serve at the inlet temperature). The backup
  heater’s load enters the objective like the compressor’s, plus `2 * h`
  per kW; going below the floor costs `20 * h / dt` per kWh and slot
  (the end-of-window rule becomes soft at the same price), `h` being the
  window’s highest value of a kW of load in the objective (the highest
  absolute price for `"cost"`, the largest derivative of the squared net
  flow for `"grid"`, both weighted for a numeric objective). So the
  solver uses the compressor first, then the backup heater, and only
  then lets the tank cool below its floor. The soft floor only enters a
  window that has no schedule without it. The result gains the
  attributes `backup_kw` and `unmet_heat_kw` (one value per row, rounded
  to 2 decimals). Without a backup heater and in windows whose band
  holds, the results are unchanged.
- [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  makes the grid capacities **soft**, as
  [`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md)
  does: a window with no schedule that holds the band within them is
  solved with the soft comfort floor and a penalised slack on each
  capacity (`10 * h` per kW, between the backup heater and the comfort
  floor), bounded by how far the site misses the capacity with the heat
  pump running `flexible` (import) or off (export). This replaces the
  relaxation of the capacities to the static schedule’s net flow and the
  fallback to `flexible`: every window now has a schedule, and **the
  `infeasible_windows` attribute is gone**. A missed capacity is
  reported with a message.
- [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  also optimises the **partial windows** the run cuts at both ends: when
  the first slot is not a window start, the slots up to the first
  `window_start_hour` form a leading window (from `SOCini`, with the
  end-of-window rule at its last slot), and the slots after the last
  full window a trailing one, both limited to their first
  `flex_window_hours` like any window. Previously they ran `flexible`.
  With `flex_window_hours = 24 * window_days` every slot is now
  optimised.
- The slots that still run `flexible` (past `flex_window_hours`, or in a
  window the solver failed on) behave like the tank too: the compressor
  stops as a thermostat would at `SOCmax` (the returned power there is
  `flexible` reduced to what keeps the level at the top), and below the
  floor the tank cools to the inlet temperature at most, with unmet
  heat. The level therefore never leaves `[0, SOCmax]`, and the clamp
  into the band at each window start is gone:
  **[`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  no longer returns `tank_clamp_kwh`, and
  [`get_tank_level()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_level.md)
  loses its `clamp` argument.**
- [`get_tank_level()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_level.md)
  gains `backup` (default 0) and stops the level at the inlet
  temperature (0).
- New article “Thermal optimization” on the tank model, the backup
  heater and the soft comfort floor, with a worked example in litres and
  degrees.

## flextools 1.10.0

- [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  gains `energy_max` (default `1`, right after `energy_min`), the same
  cap `smart_charging(energy_max = )` already has: every session charges
  at most this share of the energy it requires, net of discharge. Energy
  discharged still has to be charged back grossed up by `discharge_eff`,
  so with losses a session takes more than `energy_max` from the grid.
  The V2G setpoint optimisation now carries between `energy_min` and
  `energy_max` of the responsive sessions’ energy (previously exactly
  all of it): it targets `energy_max`, drops energy down to `energy_min`
  before relaxing the grid capacity, and when even the minimum does not
  fit relaxes the capacity only as far as the minimum-energy profile
  needs. Both ratios are validated like in
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md).
  With the defaults (`energy_min = energy_max = 1`) the results are
  unchanged.

## flextools 1.9.0

- New
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md):
  a heat pump charging one thermal tank, optimised on the tank’s heat.
  It mirrors
  [`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md)
  (same `opt_data` conventions, windows from `get_flex_windows()`,
  `"grid"` and numeric weights on OSQP, `"cost"` on HiGHS) with the tank
  in place of the battery: the compressor’s electric power `P` heats the
  tank at the COP, the `heat_demand` column discharges it, and the level
  follows
  `S[t] = S[t-1] * (1 - loss/100)^dt + (cop * P - heat_demand) * dt`
  inside `[SOCmin, SOCmax]` of `Tcap`, with `0 <= P <= Pc`, `P = 0`
  where `cop = 0`, and every window ending at least as full as it
  started. The level carries across windows. `opt_data` gains
  `heat_demand`, `cop` and `flexible` (the static schedule, run outside
  every window and in a window with no feasible solution). It returns
  the compressor’s power, with the attributes `infeasible_windows` (the
  first `datetime` of each window that fell back) and `tank_clamp_kwh`
  (the heat the clamp into the band at each window start took out of the
  tank, signed, per row). `SOCini = NULL` means `SOCmax`; `"capacity"`
  and inputs out of range stop with an error naming the argument.
- New
  [`get_tank_level()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_level.md),
  the tank’s counterpart of
  [`get_storage_level()`](https://resourcefully-dev.github.io/flextools/reference/get_storage_level.md):
  the level in kWh at the start of each slot, applying the clamps it is
  given.

## flextools 1.8.0

- [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  now **splits every session whose connection crosses an optimization
  window boundary** into one part per window before scheduling, with the
  energy shared by connection time. Previously such a session belonged
  to the window it started in, was never marked responsive there because
  its nominal charging ended past the window, and charged unmanaged at
  full power — with its raw demand added back into the setpoint, so the
  setpoint itself exceeded the grid capacity. Its flexibility, all of it
  on the far side of the boundary, was never used. Now each part is
  scheduled in the window it is connected in; the sessions schedule
  gains a `Part` column and a split session returns rows for each part
  under the same `Session` id (delivered energy is still `sum(Energy)`
  by `Session`). A part that could not fill one time slot at nominal
  power is folded into its longest neighbour instead of being emitted —
  [`evsim::get_demand()`](https://resourcefully-dev.github.io/evsim/reference/get_demand.html)
  renders sub-slot charging as a whole slot at nominal power, which
  would inflate the optimizer’s view of it — so a session arriving
  shortly before a boundary moves whole into the next window. **This
  changes results** for any fleet with sessions spanning a window
  boundary; fleets without such sessions are unaffected (the package’s
  own golden test was re-captured for the two scenarios where the
  California fixture crosses the 06:00 boundary; the rest is
  byte-identical to 1.6.0).
- The responsiveness test “charging ends inside the window” compared
  against the window’s last slot instead of its end, so a session whose
  charging ended exactly on the next boundary was excluded. Fixed.
- **The 95% arrival-time band is gone.** Sessions whose connection times
  fell outside the profile’s `mean +- 2 sd` band in a window were “not
  considered”: never scheduled, charged unmanaged at full power, and not
  counted in the responsive share. The band existed to stop one late
  arrival from stretching the setpoint span and smearing the profile’s
  energy into slots where only that car was plugged in; the setpoint LP
  now bounds every slot by the nominal power of the sessions actually
  connected, which removes that failure mode at the source. Every
  session that charges inside a window is now considered.
  [`set_responsive()`](https://resourcefully-dev.github.io/flextools/reference/set_responsive.md)
  loses its `opt_objective` argument. **This changes results** for
  fleets with unusual arrivals.
- Responsiveness is now looked up per session by its own `Timecycle` and
  `Profile`, instead of by the window’s most common time cycle. A Friday
  session carried over into Saturday’s window keeps Friday’s
  responsiveness; before, it was looked up under Saturday and, when that
  profile was not configured for Saturday, left unscheduled.
- Fixed: with a single eligible session in a window, the responsive draw
  used `sample(idx, 1)`, which samples from `1:idx` rather than
  returning `idx`, so the wrong row could be marked responsive.
- **A met capacity no longer comes back one cent over it.** Three
  roundings to 2 decimals stacked up so that a setpoint of 3.00 kW met
  exactly was reported as 3.01 (33 of 39 over-cap slots on the reference
  fleet): the flexibility requirement was rounded before the decision to
  act, the window demand was rebuilt from the session rows through
  [`evsim::get_demand()`](https://resourcefully-dev.github.io/evsim/reference/get_demand.html),
  which rounds each session’s slot power, and each profile column of the
  returned demand was rounded separately while callers sum the columns.
  Decisions are now taken on exact arithmetic against named tolerances
  (`SCHEDULE_FLEX_TOL_KW = 0.001`, the unchanged 0.1 kW / 0.025 kWh
  flexibility thresholds);
  [`schedule_sessions()`](https://resourcefully-dev.github.io/flextools/reference/schedule_sessions.md)
  returns the scheduled demand per slot (`demand`, summed from the exact
  per-slot powers) and
  [`smart_charging_window()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging_window.md)
  uses it instead of rebuilding it; the session rows and the demand
  profile carry four decimals. The demand of non-responsive sessions
  still comes from
  [`evsim::get_demand()`](https://resourcefully-dev.github.io/evsim/reference/get_demand.html).
- Fixed a latent energy loss for straddling sessions: the window they
  spilled into overwrote the profile’s demand with the demand of its own
  sessions only, so the tail of a straddler vanished whenever another
  session of the same profile was scheduled that day. No session spills
  any more.

## flextools 1.7.1

- Fixed: with `energy_min = 0`, two fallback paths of the 1.7.0 energy
  range built a `c(0, 0)` ratio for a follow-up LP, which then stopped
  with “the maximum energy ratio must be higher than 0” — once when the
  capacity slice LP removed EV energy and could re-add none of it (the
  caps were already full of static load), and once when a window was
  infeasible for a reason energy cannot fix (production above the export
  capacity, load capacity). The first now returns the profile with the
  energy simply dropped; the second falls back to the original-profile
  capacity relaxation, as 1.6.0 did, after the minimum-energy relaxation
  has been tried where it exists.
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  with `energy_min = 0` no longer errors on such windows.

## flextools 1.7.0

- New `energy_max` argument in
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md),
  [`smart_charging_window()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging_window.md)
  and
  [`schedule_sessions()`](https://resourcefully-dev.github.io/flextools/reference/schedule_sessions.md):
  the maximum share (between 0 and 1) of the energy each session
  requires that may be charged. Every session stops at
  `energy_max * Energy`, and the setpoint optimization targets exactly
  that share for the responsive sessions, so the setpoint and the
  scheduled demand agree — also with `method = "none"`, where the
  setpoint is the result. Default `1`. Must be at least `energy_min`.
- `energy_min` now also bounds the **setpoint optimization**, not only
  the scheduler. The energy-conservation row of every demand LP (`grid`,
  `cost`, `capacity`, combined) becomes a range
  `[energy_min, energy_max] * sum(LF)` with a uniform reward on the
  optimized load that dominates the objective’s marginal gain from
  dropping energy, so the optimizer keeps as much energy as the grid
  capacity admits and drops the least that restores feasibility — never
  below `energy_min`. **This changes results for callers passing
  `energy_min < 1`**: against a capacity the fleet cannot fit under, the
  setpoint now holds the capacity and sheds energy, where before it
  conserved the energy and relaxed the capacity; and where the capacity
  does not bind, the energy is still delivered in full but a linear
  objective with a flat price (the `cost` objective is a tie among many
  equal-cost profiles) may land on a different profile than before. At
  the defaults (`energy_min = 1`, `energy_max = 1`) the setpoints are
  identical to 1.6.0 and the scheduled demand is unchanged up to the
  scheduler’s own 2-decimal rounding.
- The infeasible-window fallback follows the same order: energy first,
  capacity second. When even `energy_min * sum(LF)` does not fit, the
  grid capacity is relaxed only as far as the *minimum-energy* profile
  needs (previously: as far as the full original profile needs), with
  its own warning message. The `opt_objective = "none"` branch of
  [`get_setpoints()`](https://resourcefully-dev.github.io/flextools/reference/get_setpoints.md)
  likewise inflates the available capacity only as far as `energy_min`
  requires (previously: always enough for 100% of the energy).
- [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  and
  [`schedule_sessions()`](https://resourcefully-dev.github.io/flextools/reference/schedule_sessions.md)
  now validate the ratios and stop on `energy_min > energy_max`,
  `energy_max = 0` or values outside `[0, 1]`.
- Not touched:
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  keeps its own setpoint path and has no `energy_max`; V2G is still
  under development.

## flextools 1.6.0

- The battery `capacity` objective now **minimizes battery usage**
  subject to the grid capacity, instead of minimizing the net grid flow
  with a capacity-sized slice of the battery. It keeps every constraint
  of the net power formulation and changes only the objective, from
  `sum((L + B - G)^2)` to `sum(B^2)`. **This changes results** for
  `opt_objective = "capacity"`: the battery now discharges onto the
  capacity line rather than below it, cycles only the overshoot volume,
  and recharges at the lowest power the window allows.

  The previous formulation reserved a slice of the battery sized to the
  overshoot and ran the net power objective on it, so the reserve was
  the only thing holding the optimizer back from flattening. Sizing that
  reserve against the usable SOC band in 1.5.0 - necessary, since a
  reserve too small could not clear the window at all - roughly doubled
  it, and the flattening it had been restraining became plainly visible:
  on a 4000 kW peak against a 3400 kW capacity the battery pulled the
  profile down to 2788 kW and cycled twice the energy the overshoot
  needed. Minimizing the battery directly removes the need for a
  reserve, so the nameplate no longer decides how hard the battery
  works - the capacity does, and two batteries that can both clear a
  window now return the same profile. Use `"grid"` to minimize the peak
  itself.

- Fixed: the slack penalty was derived from the grid capacities rather
  than from the flows a solution can actually reach, so a capacity
  standing in for “unlimited” as a large finite number (rather than
  `Inf`, which is filtered out) produced a penalty large enough to wreck
  the solver’s conditioning - OSQP returned no solution and the battery
  was disabled for the whole window. It is now derived from
  `max|L - G| + max(Bc, Bd)`, which bounds both objectives’ gradients
  and is tighter than the capacities in the common case.

- Fixed: a battery window that fell back to the heuristic or to a
  disabled battery reported an empty solver status, because the message
  read `result$info$status` where `solve_osqp()` stores
  `result$status_message`.

## flextools 1.5.0

- A grid capacity the battery cannot fully meet is now **concentrated**
  rather than spread: the capacity is met exactly for as many slots as
  the battery’s energy covers, and missed on the remainder. Both spend
  the same energy and leave the same volume unserved, but the previous
  behaviour - a consequence of the slack penalty being linear in the
  volume missed, so the quadratic term chose the flattest of the
  equally-priced answers - left *every* affected slot marginally over
  its capacity. `congestion_time` counts slots, not kWh, so it stayed at
  100% of the window for every battery size and only dropped once a
  battery covered the window outright. **This changes results** for the
  `grid`, `capacity` and combined objectives on windows where a capacity
  is out of reach. Runs the battery misses on *power* rather than on
  energy are left alone, since no arrangement of the energy meets the
  capacity there. The `cost` objective is unaffected: being linear, it
  already concentrated.
- Fixed: the `capacity` objective reserved exactly the overshoot volume
  as the battery’s capacity, but the SOC band is a *percentage* of that
  reserve - so only a fraction of the volume was usable around `SOCini`,
  and the capacity went unmet however much battery the caller actually
  had. At the common `SOCini = 50` a 4-hour forced export reached -63 kW
  against its -100 kW capacity, and doubling the battery changed
  nothing. The reserve is now sized against the usable SOC band.

## flextools 1.4.0

- Grid capacities are now **soft constraints** for the battery: a
  capacity the battery cannot physically reach is approached at full
  power instead of being dropped, which previously made the optimizer
  fall back to plain net-power flattening. The result is still
  guaranteed never to be worse than the profile without a battery, and
  slots that can meet their capacity stay strictly capped. Windows with
  no capacity to miss are solved exactly as before.
- Fixed: a **negative** `import_capacity` or `export_capacity` — an
  obligation to flow the other way, e.g. a congestion contract requiring
  export — produced an inconsistent variable box
  (`Col N has inconsistent bounds [0, -100]`) on the `cost` and combined
  objectives. The solve failed and the battery was disabled for the
  whole window. Capacities are now imposed on the net flow.
- Fixed: the `capacity` objective sized its curtailment from the
  one-sided imported/exported series rather than the net flow, which
  mis-sized the usable battery capacity whenever a capacity was
  negative.

## flextools 1.3.0

- Changed optimization backend from OSQP to HiGHS solver
  <https://highs.dev/>

## flextools 1.2.0

- Added V2G functions
- Introduced `timefully` package
- Function `plot_net_power` allows grid capacities in `df`

## flextools 1.1.0

- Added parallel processing
- Multiple bug fix in
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
  function and introduction of “flex types”
- Optimization functions accepting `import_capacity` and
  `export_capacity` instead of `grid_capacity`
- Improvements in
  [`plot_smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/plot_smart_charging.md)
  function (e.g. `by = "FlexType"`)
- Added
  [`view_smart_charging_logs()`](https://resourcefully-dev.github.io/flextools/reference/view_smart_charging_logs.md)
  function

## flextools 1.0.0

- First release with documentation.

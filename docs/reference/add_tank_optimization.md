# Heat pump with a thermal tank: optimal compressor profile

Optimises the electric power of a heat pump's compressor that charges
one thermal tank, which the heat demand discharges, with an optional
backup next to it: a resistive heater or a gas boiler. It mirrors
[`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md):
the same `opt_data` conventions, objectives (except `"capacity"`),
optimization windows and solvers, with the tank in place of the battery.
The compressor's heat is `cop * P`, so there is no conversion
efficiency: the COP is the conversion. The backup heater turns `B` kW of
electricity into `B` kW of heat. The gas backup (a hybrid heat pump's
boiler) adds `H` kW of heat that is not electricity. A space-heating
tank may have the house it heats behind it, as a second, lossy store
(see *The house behind the tank*). One compressor may serve several
stores, such as a hot-water cylinder and a heating buffer (see *Stores
behind one compressor*).

## Usage

``` r
add_tank_optimization(
  opt_data,
  opt_objective = "grid",
  Tcap,
  Pc,
  SOCmin = 0,
  SOCmax = 100,
  SOCini = NULL,
  window_days = 1,
  window_start_hour = 0,
  flex_window_hours = 24,
  lambda = 0,
  loss = 0,
  Pb = NULL,
  Pg = NULL,
  Hcap = NULL,
  Hloss = NULL,
  house_horizon_hours = 24,
  on_failure = c("flexible", "error"),
  stores = NULL,
  ramp = 0,
  minimize_grid_congestion = c("volume", "peak"),
  gas_price = NULL
)
```

## Arguments

- opt_data:

  tibble, optimization contextual data. The first column must be named
  `datetime` (mandatory). Required columns:

  - `heat_demand`: heat the tank must deliver (kW thermal, \>= 0)

  - `cop`: heat per electric kWh (\>= 0); 0 means the compressor cannot
    serve the tank in that slot

  - `flexible`: the static electric schedule of the heat pump (kW, \>=
    0), returned wherever the function does not optimise

  With `stores`, these three columns once per store instead, suffixed
  with its name: `heat_demand_<store>`, `cop_<store>` and
  `flexible_<store>`.

  Optional columns, as in
  [`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md):
  `static`, `production`, `import_capacity`, `export_capacity`,
  `price_imported`, `price_exported`.

- opt_objective:

  character or numeric. `"grid"` (default), `"cost"`, or a numeric
  weight `w` in `[0, 1]` where `w = 1` is pure grid and `w = 0` is pure
  cost. `"grid"` minimises the squared net grid flow
  `static + P + B - production`; `"cost"` minimises the energy cost of
  it. `"capacity"` has no tank form and stops with an error.

- Tcap:

  numeric, tank capacity (kWh thermal, \>= 0): the heat between the
  inlet water temperature (`SOC = 0`, where the tank gives no more heat)
  and the top. 0 is no tank (see *A store that holds nothing*). For a
  mixed tank of `V` litres between the inlet temperature `T_in` and its
  top temperature `T_max` (degrees C), it is
  `V * 4.186 / 3600 * (T_max - T_in)`, and a comfort floor at `T_floor`
  is `SOCmin = 100 * (T_floor - T_in) / (T_max - T_in)`.

- Pc:

  numeric, compressor cap (kW electric, \> 0). With `stores`, the one
  compressor's nameplate, which the stores share.

- SOCmin:

  numeric, minimum State-of-Charge (%), the comfort floor.

- SOCmax:

  numeric, maximum State-of-Charge (%).

- SOCini:

  numeric, State-of-Charge (%) at the start of the run, within
  `[SOCmin, SOCmax]`: the level before the first slot, and nothing else
  (no window returns to it). `NULL` (default) means `SOCmax`, unlike the
  battery: a tank starting at its floor has no reserve for its first
  window.

- window_days:

  integer, optimization window length in days.

- window_start_hour:

  integer, start hour of each optimization window.

- flex_window_hours:

  numeric, flexibility window length (hours).

- lambda:

  numeric, ramping penalty weight on changes of `P` between consecutive
  slots.

- loss:

  numeric, standing loss of the tank's level (% per hour, \>= 0), as in
  [`get_storage_losses()`](https://resourcefully-dev.github.io/flextools/reference/get_storage_losses.md).

- Pb:

  numeric, rating of the resistive backup heater (kW electric, which is
  also its kW thermal, \>= 0). `NULL` (default) or 0 means no backup
  heater.

- Pg:

  numeric, rating of the gas backup, such as the boiler of a hybrid heat
  pump (kW thermal, \>= 0). Its heat is not electric load: it is in the
  tank's balance only. `NULL` (default) or 0 means no gas backup, and
  the result is the one without the argument. `Pb` and `Pg` cannot both
  be above 0.

- Hcap:

  numeric, capacity of the house behind a space-heating tank (kWh
  thermal, \> 0): the heat its interior holds between its setpoint and
  the top of its comfort band. For an interior heat capacity `C` (J/K)
  and a comfort band of `dT` (K), `C * dT / 3.6e6`. `NULL` (default)
  means no house, and the result is the one without the argument. Given
  with `Hloss` or not at all.

- Hloss:

  numeric, loss of the house's heat above its setpoint (% per hour, \>=
  0 and \< 100). A house of time constant `tau` hours loses
  `100 * (1 - exp(-1 / tau))`. Given with `Hcap` or not at all.

- house_horizon_hours:

  numeric, hours of heat demand ahead the house may hold heat for (\> 0,
  default 24): at the end of every slot its level is at most the demand
  of the next `house_horizon_hours`, and at most `Hcap`. One value for
  every store with a house. Not read without a house.

- on_failure:

  character, what a window the solver fails on does: `"flexible"`
  (default) runs the `flexible` schedule there, as described in *Soft
  grid capacities*, with a message; `"error"` stops with an error naming
  the window's first `datetime` and the solver status.

- stores:

  character vector, the names of the stores behind the one compressor
  (see *Stores behind one compressor*). `NULL` (default) is one tank,
  with the unsuffixed columns and one value per argument.

- ramp:

  numeric, L1 ramp penalty on the compressor's power, in EUR/kWh (at
  least 0, default 0), for `opt_objective = "cost"` only. The objective
  adds `ramp * sum_t |P[t] - P[t-1]| * dt` (with `stores`, on
  `sum_s P_s`): a change of 1 kW between two slots costs as much as 1 kW
  over one slot at `ramp` EUR/kWh. Under prices that are flat within the
  hour, a 15-minute cost run is an LP with many optima of the same cost,
  and HiGHS picks one that runs the heat pump at full power for part of
  the hour and off for the rest, or alternates between them; a small
  `ramp` breaks that tie towards one power per hour. 0.002 EUR/kWh
  flattens nearly every hour of a year of a 3 kW heat pump for under 0.1
  % of its electricity cost, at about 1.3 times the LP's solve time;
  much higher values start to trade real price differences for
  smoothness. Unlike `lambda`, it keeps the problem an LP on HiGHS,
  adding one variable and two rows per slot. 0 is the LP without it.
  With `lambda > 0` both apply, on OSQP.

- minimize_grid_congestion:

  character, `"volume"` (default) or `"peak"`: what a window that cannot
  hold the grid capacities minimises of its grid congestion (see *Soft
  grid capacities*). `"volume"`, the kWh above the capacities: every kW
  and slot of congestion costs alike, the results of flextools 1.27.0.
  `"peak"`, those kWh first and then the window's highest congestion
  step, so the same kWh are spread evenly over the congested slots. Only
  read in such windows, on every objective.

- gas_price:

  numeric, the price of the gas backup's heat in EUR per kWh of heat (at
  least 0), one number for the whole run and every store with `Pg > 0`:
  the price of the gas the boiler burns for that kWh, its efficiency and
  taxes included, in the units of `price_imported`. `NULL` (default)
  leaves the gas unpriced, and the result is the one without the
  argument. Only with `Pg > 0`, and only for an `opt_objective` with a
  cost part: `"cost"`, or a weight below 1, under which it costs
  `(1 - w) * gas_price` per kWh. A weight of 1 runs without it; `"grid"`
  stops with an error. See *Compressor first, backup heater second,
  unmet heat last*.

## Value

numeric vector, the compressor's electric power (kW), one value per
`opt_data` row, rounded to 2 decimals: the optimised power in optimised
windows (0 in those without heat demand, see *Stores without heat
demand*) and `flexible` everywhere else, reduced where it would heat the
tank above `SOCmax`. Attributes:

- `backup_kw`: numeric vector, one value per row, rounded to 2 decimals:
  the backup heater's power (kW electric = kW thermal); 0 outside
  optimised windows and everywhere without a backup heater (also with a
  gas backup).

- `gas_backup_kw`: only with `Pg > 0`. Numeric vector, one value per
  row, rounded to 2 decimals: the gas backup's heat (kW thermal, not
  electricity); 0 outside optimised windows.

- `unmet_heat_kw`: numeric vector, one value per row, rounded to 2
  decimals: the unmet heat (kW thermal, not electricity): the heat
  demand of that slot the tank gave from below its comfort floor, plus
  the demand it could not serve at the inlet temperature. At most the
  slot's heat demand (plus the rounding carried, see
  [`get_tank_unmet_heat()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_unmet_heat.md)),
  and 0 wherever there is no heat demand, or the level stays at or above
  the floor or rises back towards it. It is a report, not part of the
  balance.

- `house_heat_kw`: only with a house. Numeric vector, one value per row,
  rounded to 2 decimals: the heat the tank passes to the house (kW
  thermal), which is the tank's demand.

- `house_level_kwh`: only with a house. Numeric vector, one value per
  row, rounded to 2 decimals: the house's level above its setpoint at
  the start of the slot (kWh thermal), between 0 and `Hcap`.

The heat pump's electric load is the power plus `attr(, "backup_kw")`.
Its heat is `cop` times the power, plus `attr(, "backup_kw")` and
`attr(, "gas_backup_kw")`: pass their sum as the `backup` of
[`get_tank_level()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_level.md)
and
[`get_tank_unmet_heat()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_unmet_heat.md),
and with a house `attr(, "house_heat_kw")` as their `heat_demand`. The
house's level follows exactly from it, from 0:
`R[t] = kh * R[t-1] + (house_heat_kw[t] - heat_demand[t]) * dt`, nothing
cut off, so the heat the house loses over the run is `(1 - kh)` times
the sum of `R` at the start of every slot.

With `stores`, the value is the compressor's total power `sum_s P_s` (kW
electric), rounded to 2 decimals and at or below `Pc` in every row, and
every attribute is a named list with one numeric vector per store, keyed
by its name:

- `power_kw`: every store. The store's compressor power (kW electric),
  rounded to 2 decimals; they sum to the value. Where the stores'
  rounded powers would sum above `Pc`, one store rounds down by 0.01 kW
  in that slot: one whose level keeps that heat above its floor, and
  among them the one rounded up the most.

- `level_kwh`: every store. The store's level at the start of the slot
  (kWh thermal), rounded to 2 decimals: what
  [`get_tank_level()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_level.md)
  gives from the store's attributes, so within half a rounding step of
  heat of 0 where `Tcap` is 0.

- `backup_kw`, `unmet_heat_kw`: every store, as above.

- `gas_backup_kw`: the stores with `Pg > 0`, as above.

- `house_heat_kw`, `house_level_kwh`: the stores with a house, as above.

## Details

Per slot of `dt` hours, with `S` the level in kWh thermal above the
inlet water temperature (level 0, `SOC = 0`) and
`k = (1 - loss/100)^dt`:

- `S[t] = k * S[t-1] + (cop[t] * P[t] + B[t] + H[t] - heat_demand[t]) * dt`

- `Tcap * SOCmin/100 <= S[t] <= Tcap * SOCmax/100`

- `0 <= P[t] <= Pc`, and `P[t] = 0` where `cop[t] = 0`

- `0 <= B[t] <= Pb`, also where `cop[t] = 0`

- `0 <= H[t] <= Pg`, also where `cop[t] = 0`

The band is the only bound on the level: a window has no target for the
level it ends at. Heat left in the tank at the end of a window is worth
nothing to that window, so it ends as low as its band and its demand
allow when heating later costs less, and the next window starts from
there.

`B` (the backup heater) is a variable only with `Pb > 0`, and `H` (the
gas backup) only with `Pg > 0`; a tank has one backup at most. The
comfort floor `SOCmin` is **soft**: when the compressor and the backup
cannot hold it, the tank keeps giving heat below it, cooling down to the
inlet temperature (level 0) at most, as a real tank would. The **unmet
heat** is the heat demand not served at the comfort floor: the demand
the tank gives from below the floor, plus the demand it cannot serve at
all once it is at the inlet temperature. It is never more than the heat
demand of the slot: heat the standing loss takes from below the floor is
not unmet heat, and a slot without heat demand has none (see
[`get_tank_unmet_heat()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_unmet_heat.md)
for the formula). It is 0 while the level recovers, so it is a missing
energy, not a measure of how long or how far the tank stays below its
floor. Every window therefore has a schedule.

The run starts from `Tcap * SOCini/100`, and the level carries from one
window to the next. The windows are those of the other optimization
functions (one every `window_days` from `window_start_hour`), plus the
partial windows the run cuts at both ends: when the first slot is not a
window start, the slots up to the first window start form a **leading
window**, and the slots after the last full window a **trailing
window**, both optimised like any other window (the leading one from
`SOCini`). Only the first `flex_window_hours` of every window are
optimised, so with `flex_window_hours = 24 * window_days` every slot is
optimised. The slots past `flex_window_hours` run the `flexible`
schedule, without backup.

## Stores without heat demand

A tank is never charged when it has no heat to deliver. A store whose
heat demand is 0 in every optimised slot of a window is **idle** there:
it is left out of the window's problem, with zero compressor power and
zero backup, and its level only follows its standing loss (it stays put
with `loss = 0`). That holds whatever the objective: an idle tank
absorbs no PV surplus and no cheap or negative price, does not help to
hold an export capacity, and is not heated to hold its comfort floor.
The heat it loses from below `SOCmin` is not unmet heat, as no demand
went unserved. The next window with demand starts from that level and
heats the tank back above its floor as soon as it can; demand counts as
unmet heat there only where it takes the level further down.

With `stores`, the others are optimised as if the idle ones were not
there, sharing `Pc` (and the slack of a soft import capacity) among
themselves. A window where every store is idle is not solved at all, and
reports no grid capacity missed. An idle store stays off too in a window
the solver fails on; the slots past `flex_window_hours` run `flexible`
as always.

A store with a house is idle only where, besides, the house may not hold
any heat in the window: no demand either in the `house_horizon_hours`
after any of its slots. Otherwise the tank may have heat to deliver, to
warm the house for the demand after the window, and it is optimised as
any other.

## The house behind the tank

With `Hcap` and `Hloss`, the building the tank heats is a second store
behind it, a "virtual RC battery": `R` is the heat its interior holds
above its setpoint (kWh, 0 at the setpoint, `Hcap` at the top of its
comfort band), `F >= 0` the heat the tank passes to it (kW), and the
heat demand is the house's. Per slot, with `kh = (1 - Hloss/100)^dt`:

- `S[t] = k * S[t-1] + (cop[t] * P[t] + B[t] + H[t] - F[t]) * dt`

- `R[t] = kh * R[t-1] + (F[t] - heat_demand[t]) * dt`

- `0 <= R[t] <= min(Hcap, D[t])`, both hard, where `D[t]` is the heat
  demand of the `house_horizon_hours` after slot `t`,
  `(heat_demand[t+1] + ... ) * dt`, over the whole run (past the window,
  and fewer slots near the run's end). Outside the heating season the
  house holds no heat, even at a negative price. A level within it can
  always stay within it: with nothing heating the house, the demand
  draws the level down at least as fast as `D` falls. `F` has no cap of
  its own.

- the house has no end condition, as the tank has none.

The tank's band, its soft floor, the backups and their order are those
without a house. The house starts the run at its setpoint (`R = 0`) and
its level carries from one window to the next like the tank's, so a
window uses the heat the last one left there, but no window has to put
it back. The schedule heats the house ahead when that costs less than
the heat it loses before the demand needs it, within the window: the
heat it holds at the window's end is worth nothing to that window. The
demand the tank cannot pass to the house is unmet heat, as without a
house: the tank's heat demand is then `F`, which is what caps it. The
slots that run `flexible` never heat the house: it serves the demand
while it is above its setpoint, and the tank gives the rest.

## A store that holds nothing

`Tcap = 0` is a heat pump without a tank (or a store without a buffer):
its level is 0 in every slot and `SOCmin`, `SOCmax`, `SOCini` and `loss`
have nothing to act on. Its heat in equals its heat out in every slot.
Without a house the compressor follows the demand,
`cop * P + B + H = heat_demand - U`, up to what `Pc` delivers, and the
rest is unmet heat `U`. With a house it heats the house directly,
`cop * P + B + H = F`, which is how a heat pump without a buffer
pre-heats a building; the house keeps its floor at its setpoint, and
what it cannot get is unmet heat. Its 2-decimal power keeps the level
within half a rounding step of heat of 0 (`0.005 * cop * dt` kWh, above
or below), as a tank keeps it at its floor, so the rounding leaves no
heat unmet.

## Stores behind one compressor

With `stores`, a character vector of store names (each matching
`^[a-z][a-z0-9_]*$`; flextools gives them no meaning), the compressor
serves one store per name, through a valve that serves one at a time and
shares its time within the slot. Each store has its own balance as above
(its heat demand, COP, band, loss, backup, house and unmet heat), and
the stores share the compressor:

- `S_s[t] = k_s * S_s[t-1] + (cop_s[t] * P_s[t] + B_s[t] + H_s[t] - heat_demand_s[t]) * dt`
  for every store `s`

- `sum_s P_s[t] <= Pc`, the one compressor's nameplate; the backups are
  not part of it.

`opt_data` then carries `heat_demand_<store>`, `cop_<store>` and
`flexible_<store>` for every store, and not `heat_demand`, `cop` or
`flexible`. `flexible_<store>` is that store's static compressor power,
without its backup; the stores' `flexible_<store>` must not sum above
`Pc + 0.01` in any slot.

`Tcap`, `SOCmin`, `SOCmax`, `SOCini`, `loss`, `Pb`, `Pg`, `Hcap` and
`Hloss` take one value per store, in the order of `stores`, or one value
for all of them. `NA` in `Pb` or `Pg` is no such backup on that store,
`NA` in both `Hcap` and `Hloss` no house behind it, and `SOCmin`,
`SOCmax`, `SOCini` and `loss` may be `NA` where `Tcap` is 0, and only
there. `Pc` stays one number.

The objective sees the heat pump's electric load, every store's
compressor and backup heater, `sum_s (P_s + B_s)`; `lambda` penalises
changes of `sum_s P_s`. The heat price `h` (below) takes the lowest
positive COP of every store, and `Pc + sum(Pb)` in its `"grid"` form.
Windows, the levels they carry, `on_failure` and the slots that run
`flexible` work per store; in a slot that runs `flexible`, each store
runs its own `flexible_<store>` and stops at its own top. One store in
this form gives the results of the form without `stores`.

The unmet heat of every store counts alike: where the compressor cannot
serve every store, the solver may leave either short.

## Compressor first, backup heater second, unmet heat last

The backup heater's electricity is part of the load the objective sees,
like the compressor's. To use it only after the compressor, and to cool
the tank below its floor only after both, the objective prices them from
the window's **heat price** `h`: the highest marginal value a kW of
electric load can take in the window's objective, divided by the lowest
positive COP when it is below 1, so that no kWh of compressor heat is
worth more than `h`:

- `"cost"`: the highest absolute import or export price of the window
  (EUR/kWh);

- `"grid"`: the largest derivative of the squared net flow,
  `2 * (max|static - production| + Pc + Pb)` (kW);

- a weight `w`: `w` times the grid value (scaled as the grid term of the
  objective is) plus `1 - w` times the cost value;

- with `lambda > 0`, plus the largest derivative of the ramping penalty,
  `4 * lambda * Pc`;

- with `ramp > 0`, plus the largest derivative of the L1 ramp penalty,
  `2 * ramp`;

- with `gas_price` read (below), plus its price in the objective
  (`gas_price` for `"cost"`, `(1 - w) * gas_price` for a weight `w`)
  times the highest COP of the window, at least 1: the gas that a kW of
  compressor load can save.

The backup heater pays `2 * h` per kW on top of its electricity, so it
only runs for heat the compressor cannot deliver (it never absorbs a PV
surplus the compressor could).

Without `gas_price`, the gas backup pays the same `2 * h` per kW of
heat, at the same rank: only for heat the compressor cannot deliver,
before a missed grid capacity and before the comfort floor. Its heat is
not electricity: it is not part of the net flow that any objective sees,
nor of the grid capacities and their slack, and `h` does not count it.
The gas it burns is not priced (its cost is not weighed against
electricity), so it never runs where the compressor could heat instead
within the grid capacities, however expensive the electricity.

With `gas_price` (EUR per kWh of the boiler's heat), an objective with a
cost part prices the gas instead: under `"cost"` each kWh of gas heat
costs `gas_price`, and the solver weighs it against the compressor's
heat at the import price divided by the COP, slot by slot and across the
tank's storage. The boiler then runs wherever its heat is the cheaper,
also where the compressor has room, and the tank is heated ahead on the
compressor where that costs less than gas later. Under a weight
`0 <= w < 1` the gas joins the cost part of the objective as the import
price does, at \`(1 - w)

- gas_price`per kWh of heat, next to the grid part, which still does not see it. Missing a grid capacity and cooling below the comfort floor stay dearer than the gas whatever its price, since`h`counts it (above): a priced gas backup still runs, as long as it can, before either.`opt_objective
  =
  "grid"`stops with an error on`gas_price`, as on `ramp`; `opt_objective
  = 1`is pure grid and runs without it, with the gas backup at`2 \* h\`,
  as without the argument.

When a window has no schedule that holds the band within the grid
capacities, it is solved again with a soft floor: the level may go down
to 0, and every kWh below `SOCmin` (whether demand or standing loss took
it there) costs `20 * h / dt` per slot, more than any kWh of heat the
compressor, the backup heater or a missed grid capacity (below) can
deliver. So the tank only cools below its floor when they cannot hold
it, and is brought back above it as soon as they can. The demand not
served at the inlet temperature is held to the least any schedule
leaves. A message gives that amount for each such window, as the
solver's unmet heat: it leaves out the demand served from below the
floor, so it can be lower than the window's sum of `unmet_heat_kw`. The
end condition becomes soft at the same price, so a drained tank does not
have to be refilled by the end of the window. Without a backup heater
and with a band the compressor can hold, the problem, and so the result,
is the one without any of this.

## Soft grid capacities

As for
[`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md),
the grid capacities are soft: a window that has no schedule holding the
band within them is solved with the soft comfort floor and with a
penalised slack on each capacity. The slack is bounded by how far the
site already misses the capacity without optimisation (see
[`optimization_slack_ceiling()`](https://resourcefully-dev.github.io/flextools/reference/optimization_slack_ceiling.md)):
for import, with the heat pump running `flexible`; for export, with the
heat pump off, since a full tank cannot absorb a surplus. It costs
`10 * h` per kW (electric), between the backup and the comfort floor:
the solver uses the compressor and the backup to their limits before it
misses a capacity, and misses an import capacity before it lets the tank
cool below its floor. The gas backup is not bound by the capacities at
all. The heat pump off with the tank cooling always fits these bounds,
so **every window has a schedule**. With
`minimize_grid_congestion = "peak"` the window's highest congestion step
of each capacity costs `0.1 * 10 * h` per kW on top, so the heat pump
spreads the same kWh of congestion evenly over the congested slots
rather than in a few of them (see
[`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md)'s
`minimize_grid_congestion`). A capacity left missed is reported with a
message; compare the net flow
`static + P + attr(, "backup_kw") - production` with the capacities to
find where.

The slots that run `flexible` (past `flex_window_hours`, or in a window
the solver failed on, reported with a message, unless
`on_failure = "error"` stops the run there instead) keep the tank below
its top: the compressor stops as a thermostat would, its power there
being `flexible` reduced to what keeps the level at `SOCmax`. Below the
floor they cool the tank down to the inlet temperature at most, with
unmet heat as above. So the level stays between 0 and `SOCmax`
everywhere, and
[`get_tank_level()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_level.md)
reproduces it.

Inputs out of range stop with an error naming the argument; nothing is
clamped into range, and no zero profile is returned in their place.

## Examples

``` r
library(dplyr)
opt_data <- tibble(
  datetime = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:23,
  production = 0,
  heat_demand = c(rep(1, 17), rep(6, 3), rep(1, 4)),
  cop = 3,
  flexible = 1 / 3,
  price_imported = ifelse(0:23 < 6, 0.1, 0.3),
  price_exported = 0
)
P <- add_tank_optimization(
  opt_data, opt_objective = "cost", Tcap = 3, Pc = 1, Pb = 2
)
#> Tank window starting 2024-01-01 00:00:00 UTC solved with the soft floor and soft grid capacities: unmet heat 0.02 kWh, at most 0.02 kWh (the least any schedule leaves).
attr(P, "backup_kw")
#>  [1] 0.00 0.00 0.00 0.00 0.00 0.01 0.00 0.00 0.00 0.00 0.00 0.00 0.00 0.00 0.00
#> [16] 0.00 0.00 2.00 2.00 2.00 0.00 0.00 0.00 0.00
attr(P, "unmet_heat_kw")
#>  [1] 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
get_tank_level(
  P, opt_data$heat_demand, opt_data$cop, init = 3,
  backup = attr(P, "backup_kw")
)
#>  [1]  3.00  2.00  1.00  0.00 -0.01  0.97  2.98  1.98  0.98  0.01  0.00 -0.01
#> [13]  0.01  0.00 -0.01  0.01  0.99  2.99  1.99  0.99 -0.01  0.01  0.00 -0.01
```

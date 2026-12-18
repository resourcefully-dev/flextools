# Solve one tank window

One compressor behind one or more stores. Every per-store argument (`Q`,
`cop`, `S0`, `Smin`, `Smax`, `k`, `Pb`, `Pg`, `Hcap`, `kh`, `R0`,
`level_unit`, `power_unit`) takes one value per store (`Q` and `cop` one
column per store), and a single store is given as vectors and numbers,
as without `stores`. The stores share `Pc`: their compressor powers sum
to at most it in every slot.

## Usage

``` r
tank_solve_window(
  G,
  L,
  Q,
  cop,
  PI,
  PE,
  import_capacity,
  export_capacity,
  S0,
  Smin,
  Smax,
  Pc,
  k,
  dt,
  objective,
  lambda = 0,
  ramp = 0,
  minimize_grid_congestion = "volume",
  Pb = 0,
  Pg = 0,
  gas_price = NULL,
  soft = FALSE,
  slack_import_max = 0,
  slack_export_max = 0,
  level_unit = NULL,
  power_unit = NULL,
  Hcap = 0,
  kh = 1,
  R0 = 0,
  house_top = NULL
)
```

## Arguments

- G:

  numeric vector, production (kW)

- L:

  numeric vector, static load (kW)

- Q:

  numeric vector, heat demand (kW thermal), or a matrix with one column
  per store

- cop:

  numeric vector, coefficient of performance, or a matrix with one
  column per store

- PI, PE:

  numeric vectors, import and export prices (EUR/kWh); unused for
  `"grid"`

- import_capacity, export_capacity:

  numeric vectors, net grid flow capacities (kW)

- S0:

  numeric, level before the first slot, inside the band (kWh)

- Smin, Smax:

  numeric, band (kWh). `Smax = 0` is a store that holds nothing: its
  heat in equals its heat out in every slot.

- Pc:

  numeric, compressor cap (kW), shared by the stores

- k:

  numeric, per-slot retention

- dt:

  numeric, slot length (hours)

- objective:

  `"grid"`, `"cost"` or a number strictly between 0 and 1

- lambda:

  numeric, ramping penalty weight on the stores' summed compressor power

- ramp:

  numeric, L1 ramp penalty on the stores' summed compressor power:
  `ramp * sum(|P_t - P_{t-1}|)` over the window, in the objective's
  price unit (EUR/kWh for `"cost"`), through one variable and two rows
  per slot, so a `"cost"` window without `lambda` stays an LP

- minimize_grid_congestion:

  `"volume"` or `"peak"`: with `"peak"` the highest slack of the window
  is priced on top of the slack's volume (see
  [`optimization_peak_rows()`](https://resourcefully-dev.github.io/flextools/reference/optimization_peak_rows.md))

- Pb:

  numeric, backup heater cap (kW); 0 means no backup heater

- Pg:

  numeric, gas backup cap (kW thermal); 0 means no gas backup. Its heat
  enters the tank's balance only: not the net flow, nor the capacities.

- gas_price:

  numeric, price of the gas backup's heat (EUR per kWh of heat), or
  `NULL` (default) for no price. Read only with a gas backup and with an
  objective that has a cost part (`"cost"` or a weight), which then
  weighs it against the electricity: `gas_price` per kW of heat and slot
  for `"cost"`, `(1 - w) * gas_price` for a weight `w`, as the import
  price is. `NULL`, and `"grid"`, keep the gas backup's penalty of
  `2 * h` (see
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)).

- soft:

  logical, whether the comfort floor is soft: the level may go down to
  the inlet temperature, below the floor at a price

- slack_import_max, slack_export_max:

  numeric vectors, how far each slot may miss its import / export
  capacity (kW), from
  [`optimization_slack_ceiling()`](https://resourcefully-dev.github.io/flextools/reference/optimization_slack_ceiling.md);
  the capacities are hard where they are 0

- level_unit:

  numeric, the kWh that one unit of the solver's level stands for.
  `NULL` (default) is `Smax` on OSQP, so the solver sees the level
  between 0 and 1 whatever the tank's size, and 1 (kWh) on HiGHS. 1 is
  the formulation in kWh that OSQP used up to flextools 1.18.1. A store
  with `Smax = 0` takes `power_unit * dt`.

- power_unit:

  numeric, the kW that one unit of the solver's power stands for, and
  the kW of one unit of its rows in kW. `NULL` (default) is `Pc` on
  OSQP, or the power that fills the band in one slot (`Smax / dt`) when
  smaller, so the solver sees the compressor on the same scale whatever
  the heat pump's size, and 1 (kW) on HiGHS. 1 is the formulation in kW
  that OSQP used up to flextools 1.19.4. A store with `Smax = 0` takes
  `Pc`. The rows shared by the stores take the largest.

- Hcap:

  numeric, the house's capacity behind the tank (kWh); 0 means no house,
  and `Q` is then the tank's demand. With a house, `Q` is the house's
  demand and the tank's is the heat it passes to the house.

- kh:

  numeric, per-slot retention of the house

- R0:

  numeric, house level before the first slot, within `[0, Hcap]` (kWh)

- house_top:

  numeric, the top of the house's level at the end of each slot (kWh),
  one column per store, or `NULL` (default) for `Hcap` in every slot. A
  level above it may cool down at the house's loss: the top is
  `min(Hcap, max(house_top, R0 * kh^t))`, so a house the rounding left a
  little above its top keeps a schedule.

## Value

list of the unrounded `power`, `backup` and `gas` (kW), the heat from
the tank to the house `house` (kW, `NULL` without a house) and the
`status`; when the window has no solution, `power` is `NULL` and
`status` says why (see
[`tank_failure()`](https://resourcefully-dev.github.io/flextools/reference/tank_failure.md)).
With more than one store, `power`, `backup`, `gas` and `house` are
matrices with one column per store (`house` 0 in the columns of stores
without one). With `soft`, also `unmet`, the solver's own unmet heat
over the window, the demand not served at the inlet temperature (level
0), and `unmet_cap`, the cap it was held to: the least any schedule
leaves (kWh, `NULL` without `soft`). Neither is the unmet heat that is
reported, which starts at the comfort floor (see
[`tank_unmet_heat()`](https://resourcefully-dev.github.io/flextools/reference/tank_unmet_heat.md)).

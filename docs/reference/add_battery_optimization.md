# Battery optimal charging/discharging profile

See the formulation of the optimization problems in the [documentation
website](https://resourcefully-dev.github.io/flextools/).

## Usage

``` r
add_battery_optimization(
  opt_data,
  opt_objective = "grid",
  Bcap,
  Bc,
  Bd,
  SOCmin = 0,
  SOCmax = 100,
  SOCini = NULL,
  window_days = 1,
  window_start_hour = 0,
  flex_window_hours = 24,
  lambda = 0,
  charge_eff = 1,
  discharge_eff = 1,
  cycle_cost = 0,
  minimize_grid_congestion = c("volume", "peak")
)
```

## Arguments

- opt_data:

  tibble, optimization contextual data. The first column must be named
  `datetime` (mandatory). Optional columns:

  - `static`: static power demand (kW)

  - `production`: local generation (kW)

  - `import_capacity`: max grid import (kW)

  - `export_capacity`: max grid export (kW)

  - `price_imported`: energy import price (required for cost/combined)

  - `price_exported`: energy export price (required for cost/combined)

  `import_capacity` and `export_capacity` constrain the **net** grid
  flow. A negative value is therefore an obligation to flow the other
  way: `import_capacity = -100` requires at least 100 kW of export in
  that slot, as a congestion contract might. Such an obligation outranks
  `opt_objective` — the battery meets the capacity first and optimises
  second.

  A capacity the battery cannot physically reach is *approached*, not
  dropped: the battery operates at its limit and a warning is emitted
  once. The result is still guaranteed never to be worse than the
  profile without a battery, and slots that can meet their capacity
  remain strictly capped. The unavoidable miss is *concentrated* by
  default: the capacity is met exactly for as many slots as the
  battery's energy covers, rather than spread thinly so that every slot
  ends marginally over. Both leave the same volume unserved, but only
  the former reduces the number of slots in violation (see
  [`get_energy_kpis()`](https://resourcefully-dev.github.io/flextools/reference/get_energy_kpis.md)'s
  `congestion_time`).

  Under `"cost"` the congestion is not concentrated: every kW and slot
  above a capacity costs the same, so by default the solver is
  indifferent to how the congestion is spread, and with flat prices it
  may leave the battery idle at the window's highest step and discharge
  at lower ones. `minimize_grid_congestion = "peak"` makes it lower the
  highest step first (see `minimize_grid_congestion`).

- opt_objective:

  character or numeric. `"grid"` (default), `"capacity"`, `"cost"`, or a
  numeric weight `w` where `w=1` is pure grid and `w=0` is pure cost.

  `"grid"` minimises the net grid flow, so it flattens the profile with
  whatever battery it is given. `"capacity"` instead minimises the
  *battery usage* that keeps the net flow inside `import_capacity` and
  `export_capacity`: windows within both capacities are left untouched,
  and in the windows that are not, the battery discharges onto the
  capacity line rather than below it and recharges at the lowest power
  the window allows. Use it to size the minimum battery a congestion
  limit needs; use `"grid"` to minimise the peak itself.

- Bcap:

  numeric, battery capacity (kWh)

- Bc:

  numeric, maximum charging power (kW)

- Bd:

  numeric, maximum discharging power (kW)

- SOCmin:

  numeric, minimum State-of-Charge (%)

- SOCmax:

  numeric, maximum State-of-Charge (%)

- SOCini:

  numeric, initial State-of-Charge (%). Defaults to `SOCmin`. Every
  window starts and ends at `SOCini`, except under `"cost"`, and under
  `"grid"` and the weights with `minimize_grid_congestion = "peak"`:
  there each window starts where the previous one ended and `SOCini` is
  the reference it returns to. A window that cannot meet
  `import_capacity` or `export_capacity` may end below (or above) it to
  lower the breach, and the next windows charge (or discharge) back to
  it where they can. Meeting the capacities outranks the return, which
  outranks the objective.

- window_days:

  integer, optimization window length in days.

- window_start_hour:

  integer, start hour of each optimization window.

- flex_window_hours:

  numeric, flexibility window length (hours).

- lambda:

  numeric, ramping penalty weight. Penalises rapid changes in battery
  power between consecutive time slots.

- charge_eff:

  numeric, charging efficiency in (0, 1\]. Default 1 (lossless). Embeds
  round-trip losses in the SOC constraints for accurate energy
  accounting.

- discharge_eff:

  numeric, discharging efficiency in (0, 1\]. Default 1 (lossless). See
  `charge_eff`.

- cycle_cost:

  numeric, degradation cost of one full cycle, in Euro per `Bcap` kWh
  discharged (NOT Euro/kWh). Default 0. Divided by `Bcap` internally to
  obtain the per-kWh penalty, so a battery costing `p` Euro/kWh and
  rated for `n` cycles has `cycle_cost = p * Bcap / n`. Adds a linear
  penalty on battery discharge so the optimizer trades off energy cost
  savings against battery wear. When positive, the problem is solved as
  a pure LP (no binary variables) which is substantially faster than the
  default MILP.

- minimize_grid_congestion:

  character, what the battery minimises of the grid congestion it cannot
  avoid, that is of the net flow above `import_capacity` or
  `export_capacity`. Under `"cost"`:

  - `"volume"` (default): the kWh above the capacity. Each kW and slot
    of congestion costs a penalty far above any energy price, and that
    is all: the battery removes as many kWh of congestion as it can, but
    among the ways of doing so it is indifferent to which steps it
    shaves. With flat prices it may sit idle at the window's highest
    step and discharge at lower ones. The results of flextools 1.27.0.

  - `"peak"`: the kWh above the capacity first, then the height of the
    highest step. On top of the penalty, the window's highest congestion
    step costs `0.1` times it per kW, so the battery takes the same kWh
    off the highest steps first and the congestion is cut to one level
    across the slots it spans (water-filling); the energy cost comes
    after both. Use it where the height of the congestion matters, such
    as a transformer's thermal limit. It costs one variable plus one row
    per slot that may be congested, only in windows that have one: the
    solve time does not move on the LP or on the MILP. The price is the
    number of congested slots (`congestion_time`), which goes up, as
    every congested step ends a little over instead of some being
    cleared. Only the highest step of each window is priced, so a
    second, lower congestion episode in the same window is spread as
    with `"volume"` below that level.

  `"grid"` concentrates the congestion on as few slots as possible with
  `"volume"` (see above). With `"peak"` it leaves the same kWh above the
  capacity with the lowest highest step, and flattens the profile within
  that. `"capacity"` accepts `"peak"` and gives the same result with
  either: it always concentrates.

  With `"volume"`, `"grid"` and the weights end every window at
  `SOCini`, so the battery cannot help in a window without room under
  the capacities to charge back. With `"peak"` such a window may end
  below (or above) `SOCini`, and the next ones return to it (see
  `SOCini`).

  With `"volume"` a weight between 0 and 1 leaves the battery idle in
  any window whose static net flow is above a capacity in some slot:
  such a window has no solution there. With `"peak"` the battery works
  in it as under `"grid"`, with the weighted objective within the least
  kWh and the lowest highest step.

## Value

numeric vector

## Examples

``` r
library(dplyr)
#> 
#> Attaching package: ‘dplyr’
#> The following objects are masked from ‘package:stats’:
#> 
#>     filter, lag
#> The following objects are masked from ‘package:base’:
#> 
#>     intersect, setdiff, setequal, union
opt_data <- flextools::energy_profiles %>%
  filter(lubridate::isoweek(datetime) == 18) %>%
  rename(production = "solar", static = "building") %>%
  select(any_of(c(
    "datetime", "production", "static", "price_imported", "price_exported"
  )))
opt_battery <- opt_data %>%
  add_battery_optimization(
    opt_objective = "grid",
    Bcap = 50, Bc = 4, Bd = 4,
    window_start_hour = 5
  )
```

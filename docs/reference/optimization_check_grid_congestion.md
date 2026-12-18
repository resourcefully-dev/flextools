# What to minimise of unavoidable grid congestion

Checks the `minimize_grid_congestion` argument of
[`add_battery_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_battery_optimization.md),
[`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md),
[`optimize_demand()`](https://resourcefully-dev.github.io/flextools/reference/optimize_demand.md),
[`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md)
and
[`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md).
`"volume"` is the default of them all; what `"peak"` adds is documented
in each.

## Usage

``` r
optimization_check_grid_congestion(minimize_grid_congestion)
```

## Arguments

- minimize_grid_congestion:

  character, `"volume"` or `"peak"`

## Value

the chosen value

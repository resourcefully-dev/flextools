# Grid capacities the connected V2G vehicles can reach

A cap can ask for more than the connected vehicles can give (an import
cap of -20 kW with 15 kW of vehicles plugged in, or any cap before the
first arrival). Each cap is raised only as far as the fleet's physical
reach (`LFmax` in both directions), so the setpoint still gets as close
to it as the vehicles allow.

## Usage

``` r
v2g_reach_caps(G, LS, LFmax, import_capacity, export_capacity)
```

## Arguments

- G, LS, LFmax, import_capacity, export_capacity:

  numeric vectors of the window (see `solve_optimization_window_v2g()`)

## Value

list with `import_cap` and `export_cap`, or `NULL` when every cap is
within reach

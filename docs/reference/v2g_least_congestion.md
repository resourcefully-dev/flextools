# Bounds of a V2G window held at its least grid congestion

Tightens the output of `get_bounds_v2g()` to the plans with the most
energy within `[energy_floor, energy_ceiling]` (with `keep_energy`),
then the least energy above the grid capacities, then the lowest highest
step (see
[`optimization_least_congestion()`](https://resourcefully-dev.github.io/flextools/reference/optimization_least_congestion.md)).

## Usage

``` r
v2g_least_congestion(
  bounds,
  net0,
  import_capacity,
  export_capacity,
  import_cap,
  export_cap,
  energy_floor,
  energy_ceiling,
  keep_energy
)
```

## Arguments

- bounds:

  list, output of `get_bounds_v2g()` for the caps `import_cap` and
  `export_cap`

- net0:

  numeric vector, net flow without the vehicles (kW)

- import_capacity, export_capacity:

  numeric vectors, the capacities

- import_cap, export_cap:

  numeric vectors, what each slot may reach

- energy_floor, energy_ceiling:

  numeric, energy range of the window

- keep_energy:

  logical, whether to fix the energy at its most first

## Value

`bounds` with its `lb_O`, `ub_O`, `lb_cumsum`, `ub_cumsum`, `lb_energy`
and `ub_energy` tightened, or `NULL` without a solution

# Solve a demand window that cannot meet its grid capacities

The fallback of
[`demand_solve_window()`](https://resourcefully-dev.github.io/flextools/reference/demand_solve_window.md)
with `minimize_grid_congestion = "peak"`, for the objectives priced on
the grid flows (cost and combined). The capacities stay in the problem:
the energy above them comes first, the highest step second (see
[`optimization_least_congestion()`](https://resourcefully-dev.github.io/flextools/reference/optimization_least_congestion.md)),
then the energy kept where `energy_ratio` is a range, and the objective
last.

## Usage

``` r
demand_solve_congested_window(
  solver_data,
  G,
  LF,
  LS,
  import_capacity,
  export_capacity,
  energy_ratio
)
```

## Arguments

- solver_data:

  list, the problem of
  [`demand_solve_window()`](https://resourcefully-dev.github.io/flextools/reference/demand_solve_window.md),
  with the objective's own `q`

- G, LF, LS, import_capacity, export_capacity, energy_ratio:

  see
  [`demand_solve_window()`](https://resourcefully-dev.github.io/flextools/reference/demand_solve_window.md)

## Value

the optimized load as `demand_extract_solution()` returns it, or `NULL`
without a solution

## Details

Each slot may miss its capacity only as far as a reference profile does:
the flexible load at its minimum energy, raised where the site would
otherwise export more than it may. With `energy_ratio = c(1, 1)` that is
the original profile. The reference is a feasible point by construction,
so a slot within its capacity stays within it and none ends worse than
the reference.

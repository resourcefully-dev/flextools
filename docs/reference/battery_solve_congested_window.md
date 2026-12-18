# Bounds of a battery window held at its least grid congestion

Constraints on the battery power `B` that only the schedules with the
least congestion volume, and of those the lowest highest step, satisfy
(see
[`optimization_least_congestion()`](https://resourcefully-dev.github.io/flextools/reference/optimization_least_congestion.md)),
and the solution of the objective within them.

## Usage

``` r
battery_solve_congested_window(
  net0,
  lower,
  upper,
  lb_cumsum,
  ub_cumsum,
  import_capacity,
  export_capacity,
  import_slack,
  export_slack,
  P,
  q,
  PI = NULL,
  PE = NULL,
  target = 0
)
```

## Arguments

- net0:

  numeric vector, net flow without the battery (kW)

- lower, upper:

  numeric vectors, the box of `B`, which admits each capacity plus its
  slack

- lb_cumsum, ub_cumsum:

  numeric vectors, limits of the stored energy

- import_capacity, export_capacity, import_slack, export_slack:

  numeric vectors, the capacities and how far each slot may miss them

- P, q:

  the objective on `B` alone

- PI, PE:

  numeric vectors, prices of the import and the export, or `NULL` for an
  objective on `B` alone

- target:

  numeric, energy the window should add to the battery to end at the
  reference level, 0 when it starts there

## Value

numeric vector, or `NULL` when a problem has no solution

## Details

The window ends at the stored energy closest to `target` those schedules
allow: the capacities outrank the return to the reference level, which
outranks the objective, as under `"cost"` (see
`battery_solve_cost_unified_window()`). A window without a slot that may
miss its capacity only returns.

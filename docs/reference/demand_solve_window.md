# Perform demand optimization (just a window)

Perform demand optimization (just a window)

## Usage

``` r
demand_solve_window(
  G,
  LF,
  LS,
  direction,
  time_horizon,
  LFmax,
  import_capacity,
  export_capacity,
  P,
  q,
  energy_ratio = c(1, 1),
  cumsum_min = NULL,
  minimize_grid_congestion = "volume"
)
```

## Arguments

- G:

  numeric vector, being the renewable generation power profile

- LF:

  numeric vector, being the flexible load power profile

- LS:

  numeric vector, being the static load power profile

- direction:

  character, being `forward` or `backward`. The direction where energy
  can be shifted

- time_horizon:

  integer, maximum number of positions to shift energy from

- LFmax:

  numeric, value of maximum power (in kW) of the flexible load `LF`

- import_capacity:

  numeric or numeric vector, grid maximum import capacity that will
  limit the maximum optimized demand

- export_capacity:

  numeric or numeric vector, grid maximum export capacity that will
  limit the maximum optimized demand

- P:

  numeric matrix, optimization objective parameter

- q:

  numeric vector, optimization objective parameter

- energy_ratio:

  numeric vector `c(min, max)`, share of the flexible load's energy the
  optimized load must carry. `c(1, 1)` (default) preserves the energy
  exactly; a range lets the optimizer drop energy — down to `min` — when
  the grid capacity cannot fit `max`.

- cumsum_min:

  numeric vector or `NULL`, minimum cumulative optimized load at each
  slot (in the units of `LF`): the energy owed to the sessions that have
  departed by then (see
  [`get_flex_envelope()`](https://resourcefully-dev.github.io/flextools/reference/get_flex_envelope.md)).
  Only applies to `direction = "forward"`, and is capped at `cumsum(LF)`
  so the original profile stays feasible.

- minimize_grid_congestion:

  character, `"volume"` or `"peak"`: how a window that cannot meet its
  grid capacities is solved, for the objectives priced on the grid flows
  (see
  [`optimize_demand()`](https://resourcefully-dev.github.io/flextools/reference/optimize_demand.md)).

## Value

numeric vector

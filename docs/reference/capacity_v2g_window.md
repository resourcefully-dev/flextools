# Capacity optimisation with bidirectional flexibility (single window)

The V2G counterpart of
[`demand_capacity_window()`](https://resourcefully-dev.github.io/flextools/reference/demand_capacity_window.md).
The slice that has to move may include discharge: the fleet may
discharge (within the connected power `LFmax` and only to cut import,
see
[`v2g_discharge_floor()`](https://resourcefully-dev.github.io/flextools/reference/v2g_discharge_floor.md))
to make room for energy it charges back in an export breach, within the
departure deadlines and SoC floor of `cumsum_min`. The slice is then
placed with
[`demand_grid_v2g_window()`](https://resourcefully-dev.github.io/flextools/reference/demand_grid_v2g_window.md)
charge-only (`LFmin = 0`): the placement only puts back the energy the
slice took, and never discharges the rest of the fleet to flatten slots
within the caps.

## Usage

``` r
capacity_v2g_window(
  G,
  LF,
  LS,
  direction,
  time_horizon,
  LFmax,
  import_capacity,
  export_capacity,
  lambda = 0,
  energy_ratio = c(1, 1),
  cumsum_min = NULL,
  discharge_floor = NULL,
  cumsum_target = NULL,
  headroom = NULL
)
```

## Arguments

- lambda:

  numeric, penalty on change of the placed slice.

- energy_ratio:

  numeric vector `c(min, max)`, share of the flexible load's energy the
  optimized load must carry. See
  [`demand_capacity_window()`](https://resourcefully-dev.github.io/flextools/reference/demand_capacity_window.md).

- discharge_floor:

  numeric vector or `NULL` (default), the
  [`v2g_discharge_floor()`](https://resourcefully-dev.github.io/flextools/reference/v2g_discharge_floor.md)
  of the slots.
  [`get_setpoints_v2g()`](https://resourcefully-dev.github.io/flextools/reference/get_setpoints_v2g.md)
  passes it counting only the load that is decided; `NULL` computes it
  from `LS`.

- cumsum_target:

  numeric vector or `NULL` (default), the departure deadlines with every
  session's energy due (see
  [`get_setpoints_v2g()`](https://resourcefully-dev.github.io/flextools/reference/get_setpoints_v2g.md)).

- headroom:

  numeric vector or `NULL`, the cumulative headroom of the sessions
  arrived by each slot (see
  [`v2g_headroom_cumsum()`](https://resourcefully-dev.github.io/flextools/reference/v2g_headroom_cumsum.md)).

## Details

With `cumsum_target`, the window is first planned with every session's
energy due at its departure and the sessions' `headroom` on top: the
slice may then charge more than it moves, into an export breach, and
give it back later only where that cuts an import breach. That plan
stands unless the sessions themselves take the site beyond a cap, beyond
what the rest of the site already imports above it, or beyond what the
site exports above it with the uncontrolled fleet: the vehicles are
never drained for a breach the site has without them. Otherwise the same
plan is tried against those caps, and only where the sessions' energy
does not fit under them either, the window is planned again with
`energy_ratio` and `cumsum_min` (energy dropped as far as the caps
force, no headroom).

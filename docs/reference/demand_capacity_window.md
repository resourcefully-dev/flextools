# Capacity optimisation of a flexible demand (single window)

A window within `import_capacity` and `export_capacity` is returned
unchanged. Otherwise the slice of the flexible load that has to move is
chosen with `select_capacity_slice()`: the least energy whose move
removes the breach, or, where the flexibility cannot remove it, brings
the excess over the caps down as far as it can (largest excess first).
Only that slice is placed again with the grid objective
([`demand_grid_window()`](https://resourcefully-dev.github.io/flextools/reference/demand_grid_window.md)),
on top of the rest of the load, which stays untouched. No slot ends up
beyond its cap by more than the selected slice leaves, nor beyond the
original profile's excess.

## Usage

``` r
demand_capacity_window(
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
  cumsum_min = NULL
)
```

## Arguments

- lambda:

  numeric, penalty on change of the placed slice (see
  [`demand_grid_window()`](https://resourcefully-dev.github.io/flextools/reference/demand_grid_window.md)).

- energy_ratio:

  numeric vector `c(min, max)`, share of the flexible load's energy the
  optimized load must carry. The maximum scales the whole profile;
  energy is dropped down to the minimum only where the caps leave no
  room for it.

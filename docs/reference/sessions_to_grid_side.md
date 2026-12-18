# Sessions in grid-side energy

A session's `Energy` is what reaches its battery and its `Power` is
drawn from the grid: at `Power` its battery gains `Power * Efficiency`.
The schedulers work in grid-side power and energy, so the session needs
`Energy / Efficiency` from the grid, and its charging hours, flexibility
and the `energy_min`/`energy_max` shares all follow from that.

## Usage

``` r
sessions_to_grid_side(sessions, stocks = character(0))
```

## Arguments

- sessions:

  tibble of sessions with a valid `Efficiency` column

- stocks:

  character, other columns in kWh of the battery to scale the same way
  (e.g. `"BatteryCapacity"` for
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md))

## Value

`sessions`, with `Energy` (and `stocks`) divided by `Efficiency`

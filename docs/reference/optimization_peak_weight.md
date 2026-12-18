# Price of the highest grid congestion, relative to its volume

With `minimize_grid_congestion = "peak"`, the highest congestion step of
a window (its largest slack) costs this fraction of the slack penalty
per kW, on top of the penalty every kW and slot of congestion already
pays. Below 1, so the volume comes first; far above any energy price, so
the peak comes before the cost.

## Usage

``` r
optimization_peak_weight()
```

## Value

numeric scalar

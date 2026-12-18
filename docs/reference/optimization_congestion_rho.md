# Initial OSQP step size of a problem held at its least congestion

The bounds of
[`optimization_least_congestion()`](https://resourcefully-dev.github.io/flextools/reference/optimization_least_congestion.md)
leave many slots a single value, and from OSQP's default step (0.1)
about one window in ten ran to the iteration limit. From this one 60
random windows of 96 slots took 4475 iterations at most.

## Usage

``` r
optimization_congestion_rho()
```

## Value

numeric scalar

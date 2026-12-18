# Validate the SoC ceiling of the V2G sessions

Validate the SoC ceiling of the V2G sessions

## Usage

``` r
check_soc_max(soc_max, soc_min, full = 1)
```

## Arguments

- soc_max:

  numeric, a single value with `soc_min < soc_max <= full`.

- soc_min:

  numeric, the SoC floor.

- full:

  numeric, a full battery: 1 for a fraction (the internal functions),
  100 for %
  ([`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)).

## Value

`TRUE`, invisibly. Stops with a clear message otherwise.

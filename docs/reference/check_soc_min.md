# Validate the SoC floor of the V2G sessions

Validate the SoC floor of the V2G sessions

## Usage

``` r
check_soc_min(soc_min, full = 1)
```

## Arguments

- soc_min:

  numeric, a single value with `0 <= soc_min < full`.

- full:

  numeric, a full battery: 1 for a fraction (the internal functions),
  100 for %
  ([`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)).

## Value

`TRUE`, invisibly. Stops with a clear message otherwise.

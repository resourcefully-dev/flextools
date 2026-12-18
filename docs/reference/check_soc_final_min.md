# Validate the minimum final SoC of the V2G sessions

Validate the minimum final SoC of the V2G sessions

## Usage

``` r
check_soc_final_min(soc_final_min, soc_min, soc_max)
```

## Arguments

- soc_final_min:

  numeric, a single value with `soc_min <= soc_final_min <= soc_max`.

- soc_min, soc_max:

  numeric, the SoC floor and ceiling.

## Value

`TRUE`, invisibly. Stops with a clear message otherwise.

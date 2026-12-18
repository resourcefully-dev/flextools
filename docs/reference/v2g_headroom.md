# Headroom of each V2G session

What a session may hold above the level its `Energy` takes it to:
`soc_max - soc_final_min` of its battery, never above `soc_max`. It
charges into it only where its objective gains, and never owes it back.

## Usage

``` r
v2g_headroom(sessions, soc_max, soc_final_min)
```

## Arguments

- sessions:

  tibble of sessions, with `StateOfCharge` (fraction)

- soc_max, soc_final_min:

  numeric, the SoC ceiling and the departure level (fractions)

## Value

numeric vector, kWh per session (battery-side), at or above 0

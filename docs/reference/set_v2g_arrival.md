# Set the arrival State-of-Charge of the V2G sessions from `soc_final_min`

A session's `Energy` is what it charges to reach `soc_final_min`: with a
`BatteryCapacity` column and no `StateOfCharge` column, each session
arrives at `soc_final_min - 100 * Energy / BatteryCapacity`, all in %. A
session whose energy does not fit below `soc_final_min` (it would arrive
below 0) is an error.

## Usage

``` r
set_v2g_arrival(sessions, soc_final_min)
```

## Arguments

- sessions:

  tibble of sessions

- soc_final_min:

  numeric, the departure level in %

## Value

`sessions`, with a `StateOfCharge` column when it has a
`BatteryCapacity` column and no `StateOfCharge` column

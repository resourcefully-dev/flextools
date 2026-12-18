# Cap the departure level of the V2G sessions at `soc_max`

`soc_min` and `soc_max` are always the limits of the battery: a session
whose departure level, `StateOfCharge + Energy / BatteryCapacity`, would
be above `soc_max` charges only up to it,
`(soc_max - StateOfCharge) * BatteryCapacity`. A session without
`BatteryCapacity` leaves full, so with `soc_max < 1` it is capped too;
its battery is then kept as the derived one,
`Energy / (1 - StateOfCharge)`, in the `BatteryCapacity` column. A
session arriving at or above `soc_max` has nothing to charge: an error.

## Usage

``` r
cap_v2g_departure(sessions, soc_max)
```

## Arguments

- sessions:

  tibble of sessions, with `StateOfCharge` (see
  [`set_state_of_charge()`](https://resourcefully-dev.github.io/flextools/reference/set_state_of_charge.md))

- soc_max:

  numeric, the SoC ceiling

## Value

`sessions`, with `Energy` capped

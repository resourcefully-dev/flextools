# Set and validate the arrival State-of-Charge of the V2G sessions

Adds `StateOfCharge` at half a battery when the column is absent, and
checks that every value is within `0 <= StateOfCharge < full` (a full
battery has no energy to charge, so it gives no battery size). When
`sessions` has a `BatteryCapacity` column, it also checks that every
value is a positive finite number (kWh).

## Usage

``` r
set_state_of_charge(sessions, full = 1)
```

## Arguments

- sessions:

  tibble of sessions

- full:

  numeric, a full battery: 1 for a fraction (the internal functions),
  100 for %
  ([`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)).

## Value

`sessions` with a `StateOfCharge` column

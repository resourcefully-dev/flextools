# Check that every V2G session fits in its battery

With a `BatteryCapacity` column, a session can charge at most what its
battery holds above its arrival SoC:
`Energy <= BatteryCapacity * (1 - StateOfCharge)`. Run on the sessions
as given to
[`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md),
before
[`evsim::adapt_charging_features()`](https://resourcefully-dev.github.io/evsim/reference/adapt_charging_features.html)
rounds their energy.

## Usage

``` r
check_v2g_battery_fit(sessions, tol = 1e-09)
```

## Arguments

- sessions:

  tibble of sessions, with `StateOfCharge` (see
  [`set_state_of_charge()`](https://resourcefully-dev.github.io/flextools/reference/set_state_of_charge.md))

- tol:

  numeric, tolerance in kWh

## Value

`TRUE`, invisibly. Stops naming the sessions that do not fit.

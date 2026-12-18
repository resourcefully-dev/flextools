# Battery capacity of a V2G session

The session's own `BatteryCapacity` when it has one. Otherwise its
energy takes the battery from its arrival State-of-Charge to full:
`Energy / (1 - StateOfCharge)` (twice the energy at 50%).

## Usage

``` r
v2g_battery_capacity(energy, state_of_charge, battery_capacity = NULL)
```

## Arguments

- energy:

  numeric, energy the session requires (kWh)

- state_of_charge:

  numeric, arrival State-of-Charge (fraction, \< 1)

- battery_capacity:

  numeric or `NULL`, the sessions' `BatteryCapacity` column (kWh),
  `NULL` when the sessions have none

## Value

numeric, battery capacity (kWh)

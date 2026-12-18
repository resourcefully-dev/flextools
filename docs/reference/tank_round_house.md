# Round the heat into the house to 2 decimals while tracking its level

As
[`tank_round_power()`](https://resourcefully-dev.github.io/flextools/reference/tank_round_power.md)
does for the compressor: each slot takes the 2-decimal heat that brings
the house's level closest to the level the unrounded solution reaches at
the end of that slot, rounded down where that would take the house above
its top and up where it would take it below its setpoint, whose floor is
hard.

## Usage

``` r
tank_round_house(target, heat_demand, init, kh, dt, Hcap)
```

## Arguments

- target:

  numeric vector, house level at the end of each slot under the
  unrounded heat (kWh)

- heat_demand:

  numeric vector, heat demand (kW thermal)

- init:

  numeric, house level before the first slot (kWh)

- kh:

  numeric, per-slot retention of the house `(1 - Hloss/100)^dt`

- dt:

  numeric, slot length in hours

- Hcap:

  numeric, the house's top at the end of each slot (kWh), one value or
  one per slot

## Value

numeric vector, the rounded heat from the tank to the house (kW)

# Unmet heat of a schedule

Per slot, the heat demand that takes the tank below its comfort floor:
the drop of the level below the floor (below the inlet temperature,
level 0, the demand not served at all), up to the heat demand of the
slot. The standing loss alone is never unmet heat, so a slot without
heat demand has none.

## Usage

``` r
tank_unmet_heat(power, heat_demand, cop, init, k, dt, backup, Smin, tol = 0)
```

## Arguments

- power:

  numeric vector, compressor electric power (kW)

- heat_demand:

  numeric vector, heat demand (kW thermal)

- cop:

  numeric vector, coefficient of performance

- init:

  numeric, level before the first slot (kWh thermal)

- k:

  numeric, per-slot retention `(1 - loss/100)^dt`

- dt:

  numeric, slot length in hours

- backup:

  numeric vector, backup heater power (kW, electric = thermal)

- Smin:

  numeric, comfort floor (kWh)

- tol:

  numeric, gap ignored (kWh)

## Value

numeric vector, unmet heat per slot (kW thermal), rounded to 2 decimals

## Details

A gap within half a rounding step of the power is carried to the next
slots, where the level climbing back cancels it, and counted once the
gaps add up beyond that step, in a slot with heat demand. The cap
applies to the drop before it is carried, so the carry only ever holds
demand. A second carry, of the drops without the cap, gives the unmet
heat with the standing loss counted in (the definition up to 1.30.0):
its running total bounds the reported one, which the rounding could
otherwise take a step above it.

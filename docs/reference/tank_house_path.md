# House level path (unrounded)

The level of the house behind a space-heating tank, in kWh above its
setpoint, at the start of each slot and after the last one:
`R[t] = kh * R[t-1] + (heat[t] - heat_demand[t]) * dt`. Nothing stops
it: the house's floor at the setpoint is held by `heat`, the heat the
tank passes to it.

## Usage

``` r
tank_house_path(heat, heat_demand, init, kh, dt)
```

## Arguments

- heat:

  numeric vector, heat from the tank to the house (kW thermal)

- heat_demand:

  numeric vector, heat demand (kW thermal)

- init:

  numeric, house level before the first slot (kWh)

- kh:

  numeric, per-slot retention of the house `(1 - Hloss/100)^dt`

- dt:

  numeric, slot length in hours

## Value

numeric vector of length `length(heat) + 1`

# Round the compressor power of several stores sharing one compressor

[`tank_round_power()`](https://resourcefully-dev.github.io/flextools/reference/tank_round_power.md)
for each store, slot by slot, and one rule more: where the stores'
rounded powers sum above `Pc` (at 2 decimals), one store rounds down by
0.01 kW in that slot, until the sum is within `Pc`: a store whose level
that step of heat leaves at or above its floor, and among them (or among
all, when none can) the one with the largest rounding remainder, its
rounded power above the power its level asks for. That store's backup
tracks the level in its place, as at the compressor's cap, and its level
is made up in the next slots as any rounding is.

## Usage

``` r
tank_round_stores(
  target,
  heat_demand,
  cop,
  init,
  k,
  dt,
  Pc,
  backup,
  Pb,
  power,
  Smax,
  Smin
)
```

## Arguments

- target, heat_demand, cop, backup, power:

  numeric matrices, one column per store, as the vectors of
  [`tank_round_power()`](https://resourcefully-dev.github.io/flextools/reference/tank_round_power.md)

- init, k, Pb, Smax:

  numeric vectors, one value per store

- dt:

  numeric, slot length in hours

- Pc:

  numeric, compressor cap (kW)

- Smin:

  numeric vector, each store's floor (kWh)

## Value

list of the rounded `power` and `backup` (kW), matrices with one column
per store

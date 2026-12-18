# One slot of [`tank_round_power()`](https://resourcefully-dev.github.io/flextools/reference/tank_round_power.md)

One slot of
[`tank_round_power()`](https://resourcefully-dev.github.io/flextools/reference/tank_round_power.md)

## Usage

``` r
tank_round_step(
  s,
  target,
  heat_demand,
  cop,
  backup,
  b_raw,
  power,
  k,
  dt,
  p_max,
  b_max,
  Smax,
  tol
)
```

## Arguments

- s:

  numeric, level at the start of the slot (kWh)

- target, heat_demand, cop, backup, b_raw, power:

  numbers, the slot's values of
  [`tank_round_power()`](https://resourcefully-dev.github.io/flextools/reference/tank_round_power.md)'s
  arguments, `backup` rounded and `b_raw` not; `power` is `NULL` where
  [`tank_round_power()`](https://resourcefully-dev.github.io/flextools/reference/tank_round_power.md)'s
  is

- k, dt, Smax:

  as in
  [`tank_round_power()`](https://resourcefully-dev.github.io/flextools/reference/tank_round_power.md)

- p_max, b_max:

  numeric, the 2-decimal caps of the compressor and the backup (kW)

- tol:

  numeric, the level below 0 kept as rounding (kWh)

## Value

list of the slot's rounded `power` and `backup` (kW), the unrounded
power the level asks for, `raw` (`NA` where the COP is 0), and the
`level` at the end of the slot (kWh)

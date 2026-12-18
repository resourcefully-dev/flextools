# Unmet heat of a tank schedule

The heat demand of each slot that a tank does not serve at its comfort
floor, for any compressor schedule: the static schedule's counterpart of
`attr(result, "unmet_heat_kw")` of
[`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md),
which uses this same function. Per slot of `dt` hours, with the level
`S` following
[`get_tank_level()`](https://resourcefully-dev.github.io/flextools/reference/get_tank_level.md)
(it stops at 0, the inlet temperature), `Smin = Tcap * SOCmin / 100`,
`k = (1 - loss/100)^dt` and
`S~[t] = k * S[t-1] + (cop[t] * power[t] + backup[t] - heat_demand[t]) * dt`
the level the balance asks for:

## Usage

``` r
get_tank_unmet_heat(
  power,
  heat_demand,
  cop,
  init,
  Tcap,
  SOCmin,
  loss = 0,
  time_resolution = 60,
  backup = 0
)
```

## Arguments

- power:

  numeric vector, compressor electric power (kW), such as the result of
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)

- heat_demand:

  numeric vector, heat demand (kW thermal)

- cop:

  numeric vector, coefficient of performance (heat per electric kWh)

- init:

  numeric, level before the first slot (in kWh, not %)

- Tcap:

  numeric, tank capacity (kWh thermal, \>= 0), as in
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md):
  the heat between the inlet water temperature and the top of the tank.
  At 0 (and `init = 0`), the unmet heat is the heat demand the
  compressor and the backup do not serve in the slot, up to the rounding
  carried as above.

- SOCmin:

  numeric, comfort floor (%, between 0 and 100)

- loss:

  numeric, standing loss of the level (% per hour)

- time_resolution:

  numeric, time resolution of the time-series (in minutes)

- backup:

  numeric, backup heat (kW thermal): `attr(result, "backup_kw")` of
  [`add_tank_optimization()`](https://resourcefully-dev.github.io/flextools/reference/add_tank_optimization.md)
  (a resistive heater, kW electric = kW thermal), or its
  `attr(result, "gas_backup_kw")` with a gas backup, or 0 without a
  backup

## Value

numeric vector of the unmet heat (kW thermal), one value per slot,
rounded to 2 decimals

## Details

`unmet[t] * dt = min(heat_demand[t] * dt, max(0, min(Smin, S[t-1]) - min(Smin, S~[t])))`

that is the drop of the level below the comfort floor, up to the heat
demand of the slot: the demand the tank gives from below its floor, plus
the demand it cannot serve at all at the inlet temperature. It is 0 in a
slot without heat demand, whatever the level does: a standing loss alone
that drains the tank below its floor is not unmet heat. It is 0 too
while the level stays at or above the floor or rises back towards it.
Where demand and standing loss lower the level together, the drop counts
as demand first.

A gap within half a rounding step of the power
(`0.005 * max(cop, 1) * dt` kWh) is carried over: the level climbing
back cancels it, and once the gaps carried add up beyond that step they
count in the next slot with heat demand. So small gaps add up, while the
level wiggling by a rounding step around the floor counts nothing, and a
slot can exceed its own demand by no more than the gap carried into it.
The sum never exceeds the sum of the heat demand.

Up to version 1.30.0 the standing loss below the floor counted as unmet
heat, also without heat demand. Without standing loss the result is the
same. With it, the running total is never above the one of that version.

## Examples

``` r
# A 3 kWh tank with its floor at 1 kWh, emptied by 2 kW for 2 hours
get_tank_unmet_heat(
  power = c(0, 0, 0), heat_demand = c(2, 2, 0), cop = 3,
  init = 3, Tcap = 3, SOCmin = 100 / 3
)
#> [1] 0 2 0
```

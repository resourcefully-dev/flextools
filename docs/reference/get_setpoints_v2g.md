# Set setpoints for smart V2G

The setpoint plans charge and discharge within the physical envelope of
the responsive sessions (see
[`get_flex_envelope()`](https://resourcefully-dev.github.io/flextools/reference/get_flex_envelope.md)):
at most their nominal power while connected, in both directions, and a
cumulative load that never drops below the energy owed to the departed
sessions minus what the connected ones can still discharge down to
`soc_min`.

## Usage

``` r
get_setpoints_v2g(
  sessions_window,
  opt_data,
  profiles_demand,
  opt_objective,
  lambda,
  soc_min = 0.2,
  discharge_eff = 1,
  soc_final_min = soc_max,
  cycle_cost = 0,
  soc_max = 1,
  minimize_grid_congestion = "volume"
)
```

## Arguments

- soc_min:

  numeric, SoC floor of the sessions, as a fraction (the `soc_min` of
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)
  divided by 100).

- discharge_eff:

  numeric, discharge efficiency of the vehicles, counted by the cost and
  combined objectives. See
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md).
  Ignored when the sessions carry an `Efficiency` column (see
  [`v2g_fleet_discharge_eff()`](https://resourcefully-dev.github.io/flextools/reference/v2g_fleet_discharge_eff.md)).

- soc_final_min, soc_max:

  numeric, the departure level and the SoC ceiling, as fractions: the
  headroom of each session (see
  [`v2g_headroom()`](https://resourcefully-dev.github.io/flextools/reference/v2g_headroom.md)).
  `soc_final_min = soc_max` (the default) gives none.

- cycle_cost:

  numeric, cost of one full battery cycle, counted by the cost and
  combined objectives per kWh discharged as
  `cycle_cost / BatteryCapacity`. See
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md).

- minimize_grid_congestion:

  character, `"volume"` or `"peak"`, passed to the cost and combined
  objectives. See
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md).

# Discharge efficiency of a V2G fleet in each slot

The setpoint plans each profile's responsive sessions as one fleet,
while each session has its own `Efficiency` `e` (see
[`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md)).
In the grid-side units of the internals a discharge of one kWh to the
grid drains `1 / e^2` kWh of the session's battery, so the fleet's
discharge efficiency in a slot is the mean `e^2` of the sessions
connected in it, weighted by their `Energy`. Exact for a fleet of one
efficiency; with several, the setpoint's charge-back of a discharge is
an estimate, and the scheduler, which counts each session's own losses,
charges back what each one lost. A per-session model would need one
discharge variable per session and slot in the setpoint's linear
programme, which plans the fleet's power alone.

## Usage

``` r
v2g_fleet_discharge_eff(sessions, dttm_seq, discharge_eff = 1)
```

## Arguments

- sessions:

  tibble of the profile's responsive sessions

- dttm_seq:

  datetime vector of the window

- discharge_eff:

  numeric, the scalar `discharge_eff` of
  [`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md),
  returned as is when the sessions carry no `Efficiency` column

## Value

numeric, `discharge_eff`, or a vector of `length(dttm_seq)` (1 in the
slots with no session connected)

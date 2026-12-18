# Stop curtailed sessions to meet the setpoint

Used by
[`schedule_sessions()`](https://resourcefully-dev.github.io/flextools/reference/schedule_sessions.md)
with `method = "curtail"` and `allow_interruptions = TRUE`, once every
flexible session is curtailed down to its `MinPowerTimeslot` and the
slot is still above the setpoint. Sessions are stopped (power 0) one at
a time, in the priority order of `method = "interrupt"` (most energy
charged first, then the latest arrival, then the most connection hours
left), until the slot is at or below the setpoint, or within the import
capacity (`cap_room` above the setpoint) where that is higher. Only
sessions that `"interrupt"` calls flexible are stopped: they still need
energy and can charge their minimum energy at nominal power in the rest
of their connection. A session whose nominal power is below
`charging_power_min` is never stopped: it is not flexible and charges as
uncontrolled. A stopped session frees the power it charges at after
curtailing, not its nominal power.

## Usage

``` r
stop_curtailed_sessions(
  sessions_timeslot,
  flex_req,
  cap_room = 0,
  charging_power_min = 0
)
```

## Arguments

- sessions_timeslot:

  tibble, the sessions of the time slot after curtailing, with `Power`
  set for every session

- flex_req:

  numeric, the flexibility still required in the slot (kW)

- cap_room:

  numeric, how far above the setpoint the import capacity lets the slot
  stay (kW, default 0: down to the setpoint)

- charging_power_min:

  numeric, minimum charging power in kW (default 0)

## Value

list with the updated `sessions` and the remaining `flex_req` (at most
`cap_room + SCHEDULE_FLEX_TOL_KW` unless no session could be stopped)

## Details

The last stop may bring the slot below the setpoint. That slack goes
back to the sessions still curtailed, in proportion to what each one
gave up, so the slot lands on the setpoint and no session charges
between 0 and its minimum. A slot left between the setpoint and the
capacity stays there.

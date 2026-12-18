# Charge V2G sessions into their headroom

Where the setpoint asks the sessions of a slot for `extra` kW more than
they charge towards their energy (`PowerTimeslot`), they charge it into
their headroom, each in proportion to the room it has: up to its nominal
power, and up to `EnergyCeiling` in its battery. Under a
`charging_power_min`, a session that would start charging below it
waits.

## Usage

``` r
v2g_charge_headroom(sessions_timeslot, extra, resolution, charging_power_min)
```

## Arguments

- sessions_timeslot:

  tibble, the sessions of the slot (see `schedule_sessions_v2g()`)

- extra:

  numeric, kW the setpoint asks for on top (none at or below 0)

- resolution:

  numeric, slot length in minutes

- charging_power_min:

  numeric, minimum power in kW

## Value

numeric vector, the power of each session in the slot

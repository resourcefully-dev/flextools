# Set setpoints for smart charging

Set setpoints for smart charging

## Usage

``` r
smart_charging_window(
  sessions_window,
  profiles_demand,
  setpoints,
  method,
  power_th = 0,
  charging_power_min = 0,
  energy_min = 1,
  energy_max = 1,
  include_log = FALSE,
  allow_interruptions = FALSE,
  opt_data = NULL
)
```

## Arguments

- sessions_window:

  tibble, sessions corresponding to a single windows

- profiles_demand:

  tibble, user profiles power demand

- setpoints:

  tibble, user profiles power setpoints

- method:

  character, scheduling method being `"none"`, `"postpone"`, `"curtail"`
  or `"interrupt"`. If `none`, the scheduling part is skipped and the
  sessions returned in the results will be identical to the original
  parameter.

- power_th:

  numeric, power threshold (between 0 and 1) accepted from setpoint. For
  example, with `power_th = 0.1` and `setpoint = 100` for a certain time
  slot, then sessions' demand can reach a value of `110` without needing
  to schedule sessions.

- charging_power_min:

  numeric, minimum charging power in kW. See
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md).

- energy_min:

  numeric, minimum allowed ratio (between 0 and 1) of required energy.

- energy_max:

  numeric, maximum allowed ratio (between 0 and 1) of required energy.

- include_log:

  logical, whether to output the algorithm messages for every user
  profile and time-slot

- allow_interruptions:

  logical, whether `method = "curtail"` may stop sessions. See
  [`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md).

- opt_data:

  tibble, the window's optimization data (after
  `check_optimization_data()`). Its `import_capacity` sets how far
  `allow_interruptions` stops sessions. `NULL` for none.

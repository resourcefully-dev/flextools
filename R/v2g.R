# V2G flexibility management -------------------------------------------------

#' Smart V2G algorithm
#'
#' Prototype vehicle-to-grid simulation built on top of `smart_charging()`
#' helpers. The current implementation mirrors the classic workflow
#' (responsiveness filtering, setpoint definition and scheduling placeholder)
#' but it isolates the new optimisation pieces so the existing API remains
#' untouched.
#'
#' @inheritParams smart_charging
#' @param discharge_eff numeric, deprecated since version 1.24.0: superseded
#'   by the `Efficiency` column of `sessions` (see Details), which counts the losses
#'   of every charge and discharge per session. It still works for sessions
#'   without that column; with the column it must stay 1, and anything else
#'   is an error. Efficiency (0, 1] of a discharge, counted as
#'   the round trip grid -> battery -> grid. For every kWh a session discharges
#'   to the grid, its battery loses `1 / discharge_eff` kWh, which it charges
#'   back from the grid before it leaves (0.9: 1.11 kWh). The sessions'
#'   `Energy` and `Power` are grid-side, as metered at the charge point, so
#'   they already include the charging losses of a normal charge, and there is
#'   no `charge_eff`. The losses of charging back the discharged energy are not
#'   separate either: pass the round-trip efficiency (about 0.9 for 95% each
#'   way) to count them, which also makes the SoC floor slightly conservative,
#'   because the battery bookkeeping counts grid-side kWh. The scheduler sizes
#'   each discharge so the session still meets its energy deadline and its SoC
#'   floor after the losses, and the `"cost"` and combined setpoints plan a
#'   discharge only when the price spread covers them.
#' @param charging_power_min numeric, minimum power in kW (default 0), for
#'   charging and for discharging alike: a responsive session charges at
#'   `charging_power_min` or more, discharges at `charging_power_min` or more
#'   (e.g. "discharge only from 4 kW upwards"), or does nothing. When the SoC
#'   floor or the energy deadline would only allow a smaller discharge (say
#'   -2 kW against a 4 kW minimum), the session does not discharge in that slot.
#'   When the setpoint leaves sessions a discharge below the minimum, the slot
#'   is decided for the fleet too: those sessions discharge at the minimum one
#'   at a time, most flexibility left first, only while the slot is above the
#'   `import_capacity` (or the setpoint given directly), or while the setpoint
#'   still asks for a whole minimum of discharge that the session can charge
#'   back to its full target. Otherwise they wait (0 kW). Up to 1.19.2 a
#'   -0.1 kW "grid" setpoint discharged at the minimum whenever the session's
#'   `soc_final_min` deadline allowed it.
#'   When the setpoint leaves sessions a charge below the minimum, the slot is
#'   decided for the fleet: those sessions stop (0 kW) one at a time, most
#'   flexibility left first, and the rest charge at the minimum. They stop
#'   until the slot is within the `import_capacity` of `opt_data`, or at or
#'   below the setpoint where that is higher, so a session gives up a slot
#'   only where the capacity needs it. Under a 4 kW minimum, two sessions
#'   that a "grid" setpoint spreads at 2.4 kW over the night, with 4 kW of
#'   room, charge one at a time at 4 kW. With a setpoint given directly to
#'   the scheduler (no capacity) they stop down to the setpoint, so an 11 kW
#'   session under a 2 kW setpoint charges 0 kW (up to 1.18.x it charged
#'   4 kW, and reached 0 only where the setpoint was 0 kW or less).
#'   The one exception is a session's last charging slot, where it may charge
#'   less than the minimum because it only needs that much to finish (the tail
#'   of its charge). A session whose nominal `Power` is below
#'   `charging_power_min` is not flexible: it is never responsive, charges as
#'   uncontrolled, never discharges, and the setpoint carries its load as
#'   fixed. Up to version 1.12.0 a value below 1 was a share of the nominal
#'   power; it is now always kW.
#' @param soc_min numeric, State-of-Charge floor of every V2G session, in % of
#'   its battery capacity (default 20, `0 <= soc_min < 100`). A session never
#'   discharges below it. A session that arrives below it (`StateOfCharge <
#'   soc_min`) charges up to the floor first, as fast as it needs to (at
#'   nominal power when necessary), and can neither be curtailed nor discharge
#'   before it reaches the floor. Up to version 1.16.0 it was a fraction
#'   (default 0.2).
#' @param soc_max numeric, State-of-Charge ceiling of every V2G session, in % of
#'   its battery capacity (default 100, `soc_min < soc_max <= 100`). No session
#'   holds more while connected. What lies between `soc_final_min` and it is
#'   headroom (see Details). A session whose departure level would be above
#'   `soc_max` (given its `StateOfCharge`) charges only up to it (`Energy`
#'   capped at `(soc_max - StateOfCharge) / 100 * BatteryCapacity`, with a
#'   message), and a session arriving at or above `soc_max` is an error.
#' @param soc_final_min numeric, State-of-Charge every V2G session plans to
#'   leave with, in % of its battery capacity (default `soc_max`, `soc_min <=
#'   soc_final_min <= soc_max`). With a `BatteryCapacity` column (and no
#'   `StateOfCharge` column) a session's `Energy` is what it charges to reach
#'   it: it arrives at `soc_final_min - 100 * Energy / BatteryCapacity`, and a
#'   session whose energy does not fit below `soc_final_min` (arriving below
#'   0 %) is an error. A session leaves at or above it, and lower only where
#'   the grid capacities cannot fit its energy (see Details). Up to version
#'   1.21.0 every session arrived at `soc_max` less its energy and aimed for
#'   `soc_max`, and `soc_final_min` was only how far the capacities could
#'   lower it. Up to version 1.17.1 `smart_v2g()` also took `energy_min` and
#'   `energy_max`.
#' @param cycle_cost numeric, degradation cost of one full cycle of a V2G
#'   battery, in Euro per `BatteryCapacity` kWh discharged (NOT Euro/kWh), as
#'   in `add_battery_optimization()`. Default 0. Divided by the battery
#'   capacity to obtain the per-kWh penalty, so a battery costing `p` Euro/kWh
#'   and rated for `n` cycles has `cycle_cost = p * BatteryCapacity / n`. The
#'   setpoint plans each profile's fleet as a whole, so it divides by the mean
#'   battery capacity of the profile's responsive sessions (exact for a fleet
#'   of one battery size). The `"cost"` objective adds the per-kWh penalty to
#'   every kWh discharged to the grid, so the fleet discharges only when the
#'   price spread, net of the `discharge_eff` losses, pays more than it. A
#'   combined objective `w` counts `(1 - w)` of it, the cost side's share. The
#'   `"grid"` and `"capacity"` objectives, which carry no prices and discharge
#'   only to cut import, do not count it. With an `Efficiency` column, a kWh
#'   discharged to the grid drains `1 / Efficiency` kWh of battery, so the
#'   penalty per kWh to the grid is `cycle_cost / (BatteryCapacity *
#'   Efficiency)` (the mean of `BatteryCapacity * Efficiency` over the fleet).
#' @param minimize_grid_congestion character, how `"cost"` and the combined
#'   objectives treat a grid capacity the vehicles cannot meet:
#'
#'   - `"volume"` (default): the import is held at the lowest level above the
#'     capacity the vehicles can sustain, and the objective decides alone below
#'     it. The results of flextools 1.28.1.
#'   - `"peak"`: the fewest kWh above `import_capacity` and `export_capacity`
#'     first, then the lowest highest step, then the objective. The departure
#'     levels stay ahead of the three: a session leaves below its energy only
#'     where `"volume"` would let it, when its charge does not fit beside what
#'     the rest of the site imports.
#'
#'   A window that can meet its capacities gives the same setpoint with either,
#'   as do `"grid"`, `"capacity"` and `"none"`.
#'
#' @details
#' The `sessions` tibble can carry a `StateOfCharge` column, the State-of-Charge
#' of each vehicle at arrival in % (`0 <= StateOfCharge < 100`); when it is
#' absent every session arrives at 50. Up to version 1.16.0 it was a fraction.
#' The returned `sessions` carry it in % too.
#'
#' It can also carry a `BatteryCapacity` column, the battery size of each
#' vehicle in kWh (a positive finite number). Without a `StateOfCharge`
#' column, each session's `Energy` then takes it to `soc_final_min`: it
#' arrives at `soc_final_min - 100 * Energy / BatteryCapacity` (21 kWh on a
#' 70 kWh battery arrives at 50 % with `soc_final_min = 80`), and can
#' discharge `(50 - soc_min) / 100 * 70` kWh while it still has the time to
#' charge it back. With a `StateOfCharge` column too, the session arrives at
#' it and plans to leave at `StateOfCharge + 100 * Energy / BatteryCapacity`;
#' it must fit in its battery, `Energy <= BatteryCapacity * (100 -
#' StateOfCharge) / 100`, or `smart_v2g()` stops and names it. When
#' `BatteryCapacity` is absent, each session's `Energy` takes its battery from
#' `StateOfCharge` to full, so its battery capacity is `Energy / (1 -
#' StateOfCharge / 100)` (twice the energy at 50 %).
#'
#' It can also carry an `Efficiency` column, the charging efficiency of each
#' session as a fraction in (0, 1], as in [smart_charging()], applied to every
#' charge and every discharge. A session's `Energy`, `BatteryCapacity` and
#' `StateOfCharge` are battery-side and its `Power` is grid-side: charging at
#' `P` its battery gains `P * Efficiency`, and discharging `P` to the grid it
#' loses `P / Efficiency`, so the round trip is `Efficiency^2` (0.81 at 0.9).
#' The SoC tracking, the `soc_min` floor, the departure at `soc_final_min`, the
#' headroom and the cost and combined setpoints all count it: a session at 0.9
#' that discharges 1 kWh to the grid loses 1.11 kWh of battery and charges it
#' back with 1.23 kWh from the grid. Without the column every session is
#' lossless, unless the deprecated `discharge_eff` is given; giving both is an
#' error. An `Efficiency` that is NA, at or below 0 or above 1 is an error
#' naming the sessions.
#'
#' The setpoint plans each profile's sessions as one fleet, so it counts the
#' discharge losses with one efficiency per time slot: the round trip
#' `Efficiency^2` of the sessions connected in it, weighted by their `Energy`.
#' That is exact for a fleet of one efficiency. With mixed efficiencies the
#' setpoint's estimate of what a discharge costs to charge back is off by the
#' spread between them, while the scheduler always counts each session's own
#' losses, so every session still meets its departure level and SoC floor.
#'
#' Like `SOCmin` and `SOCmax` of `add_battery_optimization()`, `soc_min` and
#' `soc_max` are the floor and the ceiling of the batteries (in %).
#'
#' Every objective plans each session's departure at its `Energy`
#' (`soc_final_min` without a `StateOfCharge` column), a lower bound: the
#' setpoint first plans the window with every session's energy due at its
#' departure. Only where the grid capacities cannot fit that, it drops energy
#' as far as they force, never below what a session arrived with (it never
#' leaves with less than it arrived with). The scheduler charges every session
#' towards its energy: it postpones charge and discharges what the session can
#' charge back first, and curtails or discharges it below its energy only as
#' far as the import capacity needs.
#'
#' Above its departure level each session has headroom: `soc_max -
#' soc_final_min` of its battery, never above `soc_max`. The setpoint charges
#' into it only where its objective gains: to absorb what the site would
#' export, or push over the export capacity, to discharge it later to lower a
#' peak or meet the import capacity, or, under `"cost"` and combined
#' objectives, to discharge it later at a price that pays for `discharge_eff`
#' and `cycle_cost`. What a session holds above its departure level when it
#' leaves is never owed back: no objective discharges a session to bring it
#' down to its departure level, and none rewards leaving above it. A window
#' whose capacities cannot fit every session's energy is planned without
#' headroom (under `"capacity"`, unless the headroom leaves less of the
#' breach). The scheduler charges a session into its headroom only where the
#' setpoint asks for more than the sessions charge towards their energy, and
#' never with `opt_objective = "none"`, whose setpoint is a limit. With the
#' default `soc_final_min = soc_max` there is no headroom. Up to version
#' 1.21.0 there was none at all, and every session aimed for `soc_max`; up to
#' 1.17.1 a session charged ahead to an exact final level and had to give it
#' back, discharging while the site exported.
#'
#' The setpoint plans charge and discharge only while the responsive sessions
#' are connected, within their nominal power in both directions (and
#' `load_capacity`), and keeps the energy owed to every session by its
#' departure: the cumulative flexible load never drops below the energy of the
#' sessions that have left (nothing, where the capacities cannot fit it),
#' minus what the connected sessions can still discharge down to `soc_min`,
#' and never rises above the uncontrolled one plus the headroom of the
#' sessions that have arrived.
#'
#' The `opt_objective` shapes that plan as in `smart_charging()`:
#' * `"grid"` minimises the squared net power of the site. The fleet
#'   discharges only to cut import (or to meet a negative `import_capacity`),
#'   never into a slot where the site already exports.
#' * `"cost"` minimises the energy cost of the site, `sum(import *
#'   price_imported - export * price_exported)` (plus the turn-up and
#'   turn-down prices, as in `smart_charging()`). The fleet charges in the
#'   cheap slots and discharges in the expensive ones, also into export when
#'   the export price pays for the energy charged back later (an evening export
#'   price above the night's import price); it never discharges into export
#'   that earns nothing. The import and export capacities still bind.
#' * A number `w` between 0 and 1 blends the two: `w` weighs the squared net
#'   power and `1 - w` the cost, as in `smart_charging()`. `w = 1` is `"grid"`
#'   and `w = 0` is `"cost"`; in between the fleet discharges only to cut
#'   import, as under `"grid"`.
#' * `"capacity"` moves only the slice of the plan that a breach of the grid
#'   capacities needs (see `smart_charging()`), and leaves windows within them
#'   unchanged. The slice may discharge, only to cut import: to cut an import
#'   breach, or to make room, while the site imports, for the energy it then
#'   charges back in an export breach. The rest of the fleet is not
#'   discharged to flatten slots within the caps.
#'
#' With several user profiles, the setpoint plans them one after the other,
#' each with the others as fixed load. "Only to cut import" counts the load
#' that is decided: the rest of the site, the profiles already planned and the
#' non-responsive sessions of the others, never the uncontrolled charge of a
#' profile not planned yet, which its own plan may move. Up to 1.19.2 a
#' profile discharged to cut the import of another one's uncontrolled charge,
#' and when that one moved its charge the fleet discharged into export.
#'
#' Under `"cost"` and combined objectives the setpoint counts the discharge
#' losses (`discharge_eff`): every discharged kWh is charged back as
#' `1 / discharge_eff` kWh, so a discharge is planned only when the price
#' spread covers the losses. The `"grid"` and `"capacity"` setpoints, which
#' discharge only to cut import, do not count them; the scheduler charges the
#' losses back on top under every objective.
#'
#' @return list with setpoints, sessions and demand similar to
#'   `smart_charging()`. With an `Efficiency` column in `sessions`, the
#'   `Energy` of every returned row is what the battery gained (negative
#'   where it discharged), its `EnergyToCharge` and `BatteryCapacity` are
#'   battery-side, and two more columns carry the row's losses in kWh, both at
#'   or above 0: `ChargingLosses`, the grid-side energy charged minus what
#'   reached the battery (`Power * ChargingHours * (1 - Efficiency)` on a
#'   charging row), and `DischargeLosses`, what left the battery minus the
#'   grid-side energy discharged (`|Power| * ChargingHours * (1 / Efficiency -
#'   1)` on a discharging row). A row's grid-side energy is `Energy +
#'   ChargingLosses + DischargeLosses`. The `setpoints` and `demand` are
#'   grid-side power. Without the column (also with `discharge_eff`) the rows
#'   are grid-side and carry neither loss column, as up to version 1.23.0.
#' @export
#'
smart_v2g <- function(
  sessions,
  opt_data,
  opt_objective = "grid",
  window_days,
  window_start_hour,
  responsive = NULL,
  power_th = 0,
  charging_power_min = 0,
  discharge_eff = 1,
  include_log = FALSE,
  show_progress = FALSE,
  lambda = 0,
  soc_min = 20,
  soc_max = 100,
  soc_final_min = soc_max,
  cycle_cost = 0,
  minimize_grid_congestion = c("volume", "peak")
) {
  if (show_progress) {
    cli::cli_h1("Set up (V2G)")
  }

  if (show_progress) {
    cli::cli_progress_step("Checking parameters")
  }

  if (is.null(sessions) || nrow(sessions) == 0) {
    stop("Error: `sessions` parameter is empty.")
  }

  sessions_basic_vars <- c(
    "Session",
    "Timecycle",
    "Profile",
    "ConnectionStartDateTime",
    "ConnectionHours",
    "Power",
    "Energy"
  )
  if (!all(sessions_basic_vars %in% colnames(sessions))) {
    stop(
      "Error: `sessions` does not contain all required variables (see Arguments description)"
    )
  }

  check_charging_power_min(charging_power_min)
  check_soc_min(soc_min, full = 100)
  check_soc_max(soc_max, soc_min, full = 100)
  check_soc_final_min(soc_final_min, soc_min, soc_max)
  check_cycle_cost(cycle_cost)
  minimize_grid_congestion <- optimization_check_grid_congestion(
    minimize_grid_congestion
  )
  sessions <- set_v2g_arrival(sessions, soc_final_min)
  sessions <- set_state_of_charge(sessions, full = 100)
  # The arguments and the `StateOfCharge` column are in %, as in
  # add_battery_optimization(); the V2G internals work with fractions.
  sessions$StateOfCharge <- sessions$StateOfCharge / 100
  soc_min <- soc_min / 100
  soc_final_min <- soc_final_min / 100
  soc_max <- soc_max / 100
  check_v2g_battery_fit(sessions)
  sessions <- cap_v2g_departure(sessions, soc_max)

  # Per-session charging efficiency (see Details). The levels above are
  # battery-side; from here on a session's energy and battery are counted in
  # the grid-side kWh it takes to charge them (`Energy / Efficiency`, likewise
  # `BatteryCapacity`), so a charge at `P` adds `P` and a discharge of `P` to
  # the grid takes `P / Efficiency^2`: the internals' round trip per session
  # (see schedule_sessions_v2g()). The SoC fractions are unchanged.
  has_efficiency <- check_sessions_efficiency(sessions)
  if (has_efficiency) {
    if (!isTRUE(discharge_eff == 1)) {
      stop(
        "Error: `discharge_eff` is superseded by the `Efficiency` column of ",
        "`sessions`. Give one of them, not both (leave `discharge_eff = 1`)."
      )
    }
    battery_capacity <- sessions[["BatteryCapacity"]]
    battery_sessions <- sessions$Session
    sessions <- sessions_to_grid_side(sessions, stocks = "BatteryCapacity")
  }

  if (is.null(opt_data)) {
    stop("Error: `opt_data` parameter is empty.")
  }
  if (!("datetime" %in% colnames(opt_data))) {
    stop("Error: `opt_data` does not contain `datetime` variable")
  }
  if (!any(sessions$ConnectionStartDateTime %in% opt_data$datetime)) {
    stop(
      "Error: `sessions` do not charge during `datetime` period in `opt_data`"
    )
  }

  if (opt_objective == "none") {
    if (
      !any(
        c(
          unique(sessions$Profile),
          "grid_capacity",
          "import_capacity",
          "export_capacity"
        ) %in%
          names(opt_data)
      )
    ) {
      stop(
        'Error: when `opt_objective` = "none" you must set a setpoint in `opt_data` with grid capacity or a user profile name.'
      )
    }
  }

  if (is.null(responsive)) {
    responsive <- purrr::map(
      purrr::set_names(unique(sessions$Timecycle)),
      ~ purrr::map(
        purrr::set_names(unique(sessions$Profile)),
        ~1
      )
    )
  }

  has_explicit_export_capacity <- any(
    c("grid_capacity", "export_capacity") %in% names(opt_data)
  )

  opt_data$flexible <- 0
  opt_data <- check_optimization_data(opt_data, opt_objective)

  # V2G still uses a signed net-power formulation for the grid objective. In
  # that formulation a negative `import_capacity` means that the site is forced
  # to export power. If the user did not provide an explicit export capacity,
  # the shared optimisation defaults would set `export_capacity = 0`, which
  # makes the V2G bounds contradictory (`lb > ub`) as soon as a negative import
  # limit appears. To preserve the original V2G semantics, missing export
  # capacity remains unconstrained in those signed-capacity windows.
  if (
    !has_explicit_export_capacity &&
      any(opt_data$import_capacity < 0, na.rm = TRUE)
  ) {
    opt_data$export_capacity <- Inf
  }

  if (show_progress) {
    cli::cli_progress_step("Defining optimisation windows")
  }

  dttm_seq <- opt_data$datetime
  time_resolution <- timefully::get_time_resolution(dttm_seq, units = "mins")
  sessions <- sessions %>%
    evsim::adapt_charging_features(time_resolution = time_resolution)

  flex_windows_idx <- get_flex_windows(
    dttm_seq,
    window_days,
    window_start_hour
  )

  if (show_progress) {
    cli::cli_progress_step("Calculating EV demand")
  }
  profiles_demand <- evsim::get_demand(sessions, dttm_seq)

  if (show_progress) {
    cli::cli_h1("Smart V2G")
  }

  if (show_progress) {
    cli::cli_progress_step("Setting responsiveness")
  }

  windows_data <- purrr::map(
    flex_windows_idx$flex_idx,
    function(flex_idx) {
      list(
        sessions_window = sessions %>%
          dplyr::filter(
            .data$ChargingStartDateTime >= dttm_seq[flex_idx[1]],
            .data$ChargingStartDateTime <= dttm_seq[flex_idx[length(flex_idx)]]
          ) %>%
          set_responsive(
            dttm_seq[flex_idx],
            responsive,
            time_resolution,
            charging_power_min
          ),
        profiles_demand = profiles_demand[flex_idx, ],
        opt_data = opt_data[flex_idx, ]
      )
    }
  )

  if (show_progress) {
    cli::cli_progress_step("Defining V2G setpoints")
  }

  setpoints_lst <- get_setpoints_v2g_parallel(
    windows_data,
    opt_objective,
    lambda,
    soc_min,
    discharge_eff,
    soc_final_min,
    cycle_cost,
    soc_max,
    minimize_grid_congestion
  )

  if (show_progress) {
    cli::cli_progress_step("Scheduling V2G sessions")
  }

  # A setpoint given directly (`"none"`) is a limit, not a plan: no objective
  # gains from the headroom there, so no session charges into it.
  scheduling_lst <- smart_v2g_window_parallel(
    windows_data,
    setpoints_lst,
    power_th,
    charging_power_min,
    discharge_eff,
    include_log,
    soc_min,
    if (identical(opt_objective, "none")) soc_max else soc_final_min,
    soc_max
  )

  if (show_progress) {
    cli::cli_progress_step("Cleaning data set")
  }

  setpoints <- list_rbind(setpoints_lst)

  setpoints_opt <- profiles_demand
  opt_dttm_idx <- setpoints_opt$datetime %in% setpoints$datetime
  setpoints_opt[opt_dttm_idx, names(setpoints)] <- setpoints

  sessions_considered <- purrr::map(
    scheduling_lst,
    ~ .x$sessions
  ) %>%
    list_rbind()

  if (nrow(sessions_considered) > 0) {
    sessions_not_considered <- sessions[
      !(sessions$Session %in% sessions_considered$Session),
    ]
  } else {
    sessions_not_considered <- sessions %>%
      dplyr::mutate(
        Responsive = NA,
        Flexible = NA,
        Exploited = NA
      )
  }

  sessions_opt <- dplyr::bind_rows(
    sessions_not_considered,
    sessions_considered
  ) %>%
    dplyr::select(any_of(names(sessions)), dplyr::everything()) %>%
    dplyr::mutate(
      Session = factor(.data$Session, levels = sessions$Session)
    ) %>%
    dplyr::arrange(
      .data$Session,
      .data$ConnectionStartDateTime,
      .data$ConnectionEndDateTime
    ) %>%
    dplyr::mutate(Session = as.character(.data$Session)) %>%
    dplyr::distinct()

  demand <- purrr::map(
    scheduling_lst,
    ~ .x$demand
  ) %>%
    list_rbind()

  demand_opt <- profiles_demand
  opt_dttm_idx <- demand_opt$datetime %in% demand$datetime
  demand_opt[opt_dttm_idx, names(demand)] <- demand

  log_lst <- purrr::map(scheduling_lst, ~ .x$log)
  log <- do.call(c, log_lst)

  # Back to %, as given
  sessions_opt$StateOfCharge <- round(sessions_opt$StateOfCharge * 100, 8)
  # Back to battery-side kWh, with the losses of every row
  if (has_efficiency) {
    sessions_opt <- sessions_to_battery_side(sessions_opt, 2)
    if (!is.null(battery_capacity)) {
      sessions_opt$BatteryCapacity <- battery_capacity[
        match(sessions_opt$Session, battery_sessions)
      ]
    }
  }

  structure(
    list(
      sessions = sessions_opt,
      setpoints = setpoints_opt,
      demand = demand_opt,
      log = log
    ),
    class = c("SmartV2G", "list")
  )
}


#' Set setpoints for smart V2G
#'
#' The setpoint plans charge and discharge within the physical envelope of the
#' responsive sessions (see `get_flex_envelope()`): at most their nominal power
#' while connected, in both directions, and a cumulative load that never drops
#' below the energy owed to the departed sessions minus what the connected ones
#' can still discharge down to `soc_min`.
#'
#' @param soc_min numeric, SoC floor of the sessions, as a fraction (the
#'   `soc_min` of [smart_v2g()] divided by 100).
#' @param discharge_eff numeric, discharge efficiency of the vehicles, counted
#'   by the cost and combined objectives. See [smart_v2g()]. Ignored when the
#'   sessions carry an `Efficiency` column (see `v2g_fleet_discharge_eff()`).
#' @param soc_final_min,soc_max numeric, the departure level and the SoC
#'   ceiling, as fractions: the headroom of each session (see
#'   `v2g_headroom()`). `soc_final_min = soc_max` (the default) gives none.
#' @param cycle_cost numeric, cost of one full battery cycle, counted by the
#'   cost and combined objectives per kWh discharged as `cycle_cost /
#'   BatteryCapacity`. See [smart_v2g()].
#' @param minimize_grid_congestion character, `"volume"` or `"peak"`, passed to
#'   the cost and combined objectives. See [smart_v2g()].
#'
#' @keywords internal
#'
get_setpoints_v2g <- function(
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
) {
  if (nrow(sessions_window) == 0) {
    return(sessions_window)
  }

  # As in optimize_demand(): the end weights of a combined objective are the
  # pure objectives (`w = 1` minimises the net power, `w = 0` the cost).
  if (is.numeric(opt_objective)) {
    if (opt_objective <= 0) {
      opt_objective <- "cost"
    } else if (opt_objective >= 1) {
      opt_objective <- "grid"
    }
  }

  dttm_seq <- opt_data$datetime

  if ("static" %in% colnames(opt_data)) {
    L_fixed <- opt_data$static
  } else {
    L_fixed <- rep(0, nrow(opt_data))
  }

  opt_profiles <- get_opt_profiles(sessions_window)
  setpoints <- profiles_demand

  # The profiles are planned one after the other, each with the others as
  # fixed load, and a profile not planned yet still carries its uncontrolled
  # load, which its plan may move away. The discharge floor counts only the
  # load that is decided: the profiles already planned, and the non-responsive
  # sessions of the rest. Otherwise one profile discharges to cut the import of
  # another one's uncontrolled charge, which that one then moves, and the
  # fleet discharges into a slot where the site exports.
  decided_load <- setpoints
  for (profile in setdiff(opt_profiles, colnames(opt_data))) {
    decided_load[[profile]] <- profile_non_responsive_load(
      sessions_window,
      profile,
      dttm_seq
    )
  }

  for (profile in opt_profiles) {
    if (profile %in% colnames(opt_data)) {
      setpoints[[profile]] <- opt_data[[profile]]
    } else {
      sessions_window_prof_flex <- sessions_window %>%
        dplyr::filter(.data$Profile == profile & .data$Responsive)

      L_fixed_prof <- profile_non_responsive_load(
        sessions_window,
        profile,
        dttm_seq
      )

      # The optimization flexible load is the load of the responsive sessions
      LF <- setpoints[[profile]] - L_fixed_prof

      # Static load
      # Here we consider `setpoints` instead of `profiles_demand` because we
      # update it in every iteration (optimization)
      L_others <- setpoints %>%
        dplyr::select(-any_of(c(profile, "datetime"))) %>%
        rowSums()
      if (length(L_others) == 0) {
        L_others <- rep(0, length(dttm_seq))
      }
      LS <- L_fixed + L_others + L_fixed_prof
      # The load the discharge floor counts (see `decided_load` above)
      L_others_decided <- decided_load %>%
        dplyr::select(-any_of(c(profile, "datetime"))) %>%
        rowSums()
      if (length(L_others_decided) == 0) {
        L_others_decided <- rep(0, length(dttm_seq))
      }
      LS_decided <- L_fixed + L_others_decided + L_fixed_prof

      # sessions_window_prof_flex$ConnectionEndDateTime[
      #   (sessions_window_prof_flex$ConnectionEndDateTime >=
      #     dttm_seq[length(dttm_seq)])
      # ] <- dttm_seq[length(dttm_seq)]

      if (opt_objective != "none") {
        window_prof_dttm <- c(
          min(sessions_window_prof_flex$ConnectionStartDateTime),
          min(
            max(sessions_window_prof_flex$ConnectionEndDateTime),
            dttm_seq[length(dttm_seq)]
          )
        )
        opt_idxs <- (dttm_seq >= window_prof_dttm[1]) &
          (dttm_seq <= window_prof_dttm[2])

        # Each session's energy is due at its departure (`cumsum_target`), and
        # it may hold its headroom on top. Where the grid capacities cannot
        # fit that, the window is planned again owing nothing below the
        # arrival levels (`cumsum_min`, energy down to 0), with a reward for
        # every unit of energy kept, so a session gives up only what the caps
        # force. Both are shares of the responsive sessions' own demand `LF`;
        # the non-responsive demand `L_fixed_prof` is added back untouched
        # below.
        sessions_soc <- set_state_of_charge(sessions_window_prof_flex)
        energy_ratio <- c(0, 1)
        envelope <- get_flex_envelope(
          sessions_soc,
          dttm_seq = dttm_seq,
          profile = profile,
          load_capacity = opt_data$load_capacity,
          energy_min = 1,
          soc_min = soc_min
        )
        LFmax_prof <- envelope$LFmax[opt_idxs]
        cumsum_target <- (envelope$owed - envelope$reserve)[opt_idxs]
        cumsum_min <- -envelope$reserve[opt_idxs]
        headroom <- v2g_headroom_cumsum(
          sessions_soc,
          v2g_headroom(sessions_soc, soc_max, soc_final_min),
          dttm_seq
        )[opt_idxs]
        # Wear per kWh discharged: the cost of a full cycle over the mean
        # battery of the profile's responsive sessions.
        discharge_cost <- 0
        if (cycle_cost > 0) {
          capacity <- v2g_battery_capacity(
            sessions_soc$Energy,
            sessions_soc$StateOfCharge,
            sessions_soc[["BatteryCapacity"]]
          )
          # With an `Efficiency` column the capacity is counted in grid-side
          # kWh (`BatteryCapacity / Efficiency`, see smart_v2g()), and a kWh
          # discharged to the grid drains `1 / Efficiency` kWh of battery:
          # the wear per grid-side kWh is `cycle_cost / (BatteryCapacity *
          # Efficiency)`.
          if ("Efficiency" %in% names(sessions_soc)) {
            capacity <- capacity * sessions_soc$Efficiency^2
          }
          discharge_cost <- cycle_cost / mean(capacity)
        }
        # The discharge losses of the fleet in each slot (see
        # v2g_fleet_discharge_eff()); the scalar `discharge_eff` without an
        # `Efficiency` column.
        discharge_eff_prof <- v2g_fleet_discharge_eff(
          sessions_soc,
          dttm_seq,
          discharge_eff
        )
        if (length(discharge_eff_prof) > 1) {
          discharge_eff_prof <- discharge_eff_prof[opt_idxs]
        }
        # The objectives with a squared-net-power term (grid, combined and
        # capacity) discharge only to cut import (see v2g_discharge_floor()).
        discharge_floor <- v2g_discharge_floor(
          G = opt_data$production[opt_idxs],
          LS = LS_decided[opt_idxs],
          import_capacity = opt_data$import_capacity[opt_idxs]
        )

        if (opt_objective == "grid") {
          O <- demand_grid_v2g_window(
            G = opt_data$production[opt_idxs],
            LF = LF[opt_idxs],
            LS = LS[opt_idxs],
            direction = "forward",
            time_horizon = NULL,
            LFmax = LFmax_prof,
            import_capacity = opt_data$import_capacity[opt_idxs],
            export_capacity = opt_data$export_capacity[opt_idxs],
            lambda = lambda,
            energy_ratio = energy_ratio,
            cumsum_min = cumsum_min,
            LFmin = discharge_floor,
            cumsum_target = cumsum_target,
            headroom = headroom
          )
        } else if (opt_objective == "cost") {
          # No discharge floor: the cost LP discharges into export only when
          # the export price pays for the energy charged back later (see
          # demand_cost_v2g_window()).
          O <- demand_cost_v2g_window(
            G = opt_data$production[opt_idxs],
            LF = LF[opt_idxs],
            LS = LS[opt_idxs],
            PI = opt_data$price_imported[opt_idxs],
            PE = opt_data$price_exported[opt_idxs],
            PTD = opt_data$price_turn_down[opt_idxs],
            PTU = opt_data$price_turn_up[opt_idxs],
            direction = "forward",
            time_horizon = NULL,
            LFmax = LFmax_prof,
            import_capacity = opt_data$import_capacity[opt_idxs],
            export_capacity = opt_data$export_capacity[opt_idxs],
            lambda = lambda,
            energy_ratio = energy_ratio,
            cumsum_min = cumsum_min,
            discharge_eff = discharge_eff_prof,
            discharge_cost = discharge_cost,
            cumsum_target = cumsum_target,
            headroom = headroom,
            minimize_grid_congestion = minimize_grid_congestion
          )
        } else if (opt_objective == "capacity") {
          O <- capacity_v2g_window(
            G = opt_data$production[opt_idxs],
            LF = LF[opt_idxs],
            LS = LS[opt_idxs],
            direction = "forward",
            time_horizon = NULL,
            LFmax = LFmax_prof,
            import_capacity = opt_data$import_capacity[opt_idxs],
            export_capacity = opt_data$export_capacity[opt_idxs],
            lambda = lambda,
            energy_ratio = energy_ratio,
            cumsum_min = cumsum_min,
            discharge_floor = v2g_discharge_floor(
              round(opt_data$production[opt_idxs], 2),
              round(LS_decided[opt_idxs], 2),
              opt_data$import_capacity[opt_idxs]
            ),
            cumsum_target = cumsum_target,
            headroom = headroom
          )
        } else if (is.numeric(opt_objective)) {
          O <- demand_combined_v2g_window(
            G = opt_data$production[opt_idxs],
            LF = LF[opt_idxs],
            LS = LS[opt_idxs],
            PI = opt_data$price_imported[opt_idxs],
            PE = opt_data$price_exported[opt_idxs],
            PTD = opt_data$price_turn_down[opt_idxs],
            PTU = opt_data$price_turn_up[opt_idxs],
            direction = "forward",
            time_horizon = NULL,
            LFmax = LFmax_prof,
            import_capacity = opt_data$import_capacity[opt_idxs],
            export_capacity = opt_data$export_capacity[opt_idxs],
            w = opt_objective,
            lambda = lambda,
            energy_ratio = energy_ratio,
            cumsum_min = cumsum_min,
            LFmin = discharge_floor,
            discharge_eff = discharge_eff_prof,
            discharge_cost = discharge_cost,
            cumsum_target = cumsum_target,
            headroom = headroom,
            minimize_grid_congestion = minimize_grid_congestion
          )
        } else {
          stop("Error: `opt_objective` not valid")
        }

        setpoints[[profile]][opt_idxs] <- O + L_fixed_prof[opt_idxs]
      } else if ("import_capacity" %in% colnames(opt_data)) {
        # Calculate available capacity for this profile
        capacity_available <- pmax(
          opt_data$import_capacity +
            opt_data$production -
            (opt_data$static + L_others),
          -opt_data$export_capacity # Allow negative power
        )

        setpoints[[profile]] <- capacity_available
      } else {
        stop(paste(
          "Error: `opt_objective` is 'none' but no setpoint or grid capacity
            is configured in `opt_data` for Profile",
          profile
        ))
      }
    }
    decided_load[[profile]] <- setpoints[[profile]]
  }

  return(setpoints)
}


get_setpoints_v2g_parallel <- function(
  windows_data,
  opt_objective,
  lambda,
  soc_min = 0.2,
  discharge_eff = 1,
  soc_final_min = soc_max,
  cycle_cost = 0,
  soc_max = 1,
  minimize_grid_congestion = "volume"
) {
  reset_message_once()

  purrr::map(
    windows_data,
    ~ get_setpoints_v2g(
      sessions_window = .x$sessions_window,
      opt_data = .x$opt_data,
      profiles_demand = .x$profiles_demand,
      opt_objective = opt_objective,
      lambda = lambda,
      soc_min = soc_min,
      discharge_eff = discharge_eff,
      soc_final_min = soc_final_min,
      cycle_cost = cycle_cost,
      soc_max = soc_max,
      minimize_grid_congestion = minimize_grid_congestion
    )
  )
}


smart_v2g_window <- function(
  sessions_window,
  profiles_demand,
  setpoints,
  opt_data = NULL,
  power_th = 0,
  charging_power_min = 0,
  discharge_eff = 1,
  include_log = FALSE,
  soc_min = 0.2,
  soc_final_min = soc_max,
  soc_max = 1
) {
  if (nrow(setpoints) == 0) {
    return(list(
      sessions = sessions_window,
      demand = profiles_demand,
      setpoints = profiles_demand,
      log = list()
    ))
  }

  dttm_seq <- setpoints$datetime
  log <- list()
  log_window_name <- as.character(date(dttm_seq[1]))
  log[[log_window_name]] <- character(0) # In the `log` object even though `include_log = FALSE`

  if (nrow(sessions_window) == 0) {
    return(list(
      sessions = sessions_window,
      demand = profiles_demand,
      setpoints = setpoints,
      log = log
    ))
  }

  window_profiles <- unique(sessions_window$Profile)

  sessions_window_flex <- sessions_window %>%
    dplyr::filter(.data$Responsive)

  non_responsive_sessions <- sessions_window %>%
    dplyr::filter(!.data$Responsive | is.na(.data$Responsive))

  if (nrow(non_responsive_sessions) > 0) {
    L_fixed_total <- non_responsive_sessions %>%
      evsim::get_demand(dttm_seq = dttm_seq, by = "Profile") %>%
      dplyr::select(-"datetime") %>%
      rowSums()
  } else {
    L_fixed_total <- rep(0, length(dttm_seq))
  }

  setpoint_total <- setpoints %>%
    dplyr::select(any_of(window_profiles)) %>%
    rowSums()
  if (length(setpoint_total) == 0) {
    setpoint_total <- rep(0, length(dttm_seq))
  }

  setpoint_flex <- dplyr::tibble(
    datetime = dttm_seq,
    setpoint = setpoint_total - L_fixed_total
  )
  # The sessions give up energy (below their full target) only as far as the
  # import capacity needs it: `power_cap` is the most the flexible load may
  # draw with the rest of the site as the setpoint plans it, never below 0,
  # so they are never drained for a breach the rest of the site has without
  # them (see solve_optimization_window_v2g()). A setpoint below what they
  # can postpone or discharge, within that cap, comes from planning the fleet
  # as a whole, and there they keep their energy.
  if (!is.null(opt_data) && "import_capacity" %in% names(opt_data)) {
    other_profiles <- setpoints %>%
      dplyr::select(-"datetime", -any_of(window_profiles)) %>%
      rowSums()
    if (length(other_profiles) == 0) {
      other_profiles <- 0
    }
    setpoint_flex$power_cap <- pmax(
      opt_data$import_capacity - opt_data$static + opt_data$production -
        L_fixed_total - other_profiles,
      0
    )
  }

  results_log <- character(0)
  if (nrow(sessions_window_flex) > 0) {
    results <- schedule_sessions_v2g(
      sessions = sessions_window_flex,
      setpoint = setpoint_flex,
      charging_power_min = charging_power_min,
      discharge_eff = discharge_eff,
      include_log = include_log,
      show_progress = FALSE,
      power_th = power_th,
      soc_min = soc_min,
      soc_final_min = soc_final_min,
      soc_max = soc_max
    )
    sessions_window_flex_final <- results$sessions
    results_log <- results$log
  } else {
    sessions_window_flex_final <- dplyr::tibble()
  }

  sessions_window_final <- dplyr::bind_rows(
    sessions_window_flex_final,
    non_responsive_sessions
  )

  if (nrow(sessions_window_final) > 0) {
    sessions_window_final_demand <- evsim::get_demand(
      sessions_window_final,
      dttm_seq = dttm_seq,
      by = "Profile"
    )
    profile_cols <- intersect(window_profiles, names(profiles_demand))
    profiles_demand[profile_cols] <-
      sessions_window_final_demand[profile_cols]
  }

  sessions_considered <- sessions_window_final

  if (include_log) {
    log[[log_window_name]] <- results_log
  }

  list(
    sessions = sessions_considered,
    demand = profiles_demand,
    setpoints = setpoints,
    log = log
  )
}


smart_v2g_window_parallel <- function(
  windows_data,
  setpoints_lst,
  power_th,
  charging_power_min,
  discharge_eff,
  include_log,
  soc_min = 0.2,
  soc_final_min = soc_max,
  soc_max = 1
) {
  if (
    !requireNamespace("mirai", quietly = TRUE) ||
      !requireNamespace("carrier", quietly = TRUE)
  ) {
    scheduling_lst <- purrr::map2(
      windows_data,
      setpoints_lst,
      \(x, y) {
        smart_v2g_window(
          sessions_window = x$sessions_window,
          profiles_demand = x$profiles_demand,
          setpoints = y,
          opt_data = x$opt_data,
          power_th = power_th,
          charging_power_min = charging_power_min,
          discharge_eff = discharge_eff,
          include_log = include_log,
          soc_min = soc_min,
          soc_final_min = soc_final_min,
          soc_max = soc_max
        )
      }
    )
  } else {
    scheduling_lst <- purrr::map2(
      windows_data,
      setpoints_lst,
      in_parallel(
        \(x, y) {
          smart_v2g_window(
            sessions_window = x$sessions_window,
            profiles_demand = x$profiles_demand,
            setpoints = y,
            opt_data = x$opt_data,
            power_th = power_th,
            charging_power_min = charging_power_min,
            discharge_eff = discharge_eff,
            include_log = include_log,
            soc_min = soc_min,
            soc_final_min = soc_final_min,
            soc_max = soc_max
          )
        },
        smart_v2g_window = smart_v2g_window,
        power_th = power_th,
        charging_power_min = charging_power_min,
        discharge_eff = discharge_eff,
        include_log = include_log,
        soc_min = soc_min,
        soc_final_min = soc_final_min,
        soc_max = soc_max
      )
    )
  }
  return(scheduling_lst)
}


#' Capacity optimisation with bidirectional flexibility (single window)
#'
#' The V2G counterpart of `demand_capacity_window()`. The slice that has to
#' move may include discharge: the fleet may discharge (within the connected
#' power `LFmax` and only to cut import, see `v2g_discharge_floor()`) to make
#' room for energy it charges back in an export breach, within the departure
#' deadlines and SoC floor of `cumsum_min`. The slice is then placed with
#' `demand_grid_v2g_window()` charge-only (`LFmin = 0`): the placement only
#' puts back the energy the slice took, and never discharges the rest of the
#' fleet to flatten slots within the caps.
#'
#' With `cumsum_target`, the window is first planned with every session's
#' energy due at its departure and the sessions' `headroom` on top: the slice
#' may then charge more than it moves, into an export breach, and give it back
#' later only where that cuts an import breach. That plan stands unless the
#' sessions themselves take the site beyond a cap, beyond what the rest of the
#' site already imports above it, or beyond what the site exports above it
#' with the uncontrolled fleet: the vehicles are never drained for a breach
#' the site has without them. Otherwise the same plan is
#' tried against those caps, and only where the sessions' energy does not fit
#' under them either, the window is planned again with `energy_ratio` and
#' `cumsum_min` (energy dropped as far as the caps force, no headroom).
#'
#' @param lambda numeric, penalty on change of the placed slice.
#' @param energy_ratio numeric vector `c(min, max)`, share of the flexible
#'   load's energy the optimized load must carry. See
#'   `demand_capacity_window()`.
#' @param discharge_floor numeric vector or `NULL` (default), the
#'   `v2g_discharge_floor()` of the slots. `get_setpoints_v2g()` passes it
#'   counting only the load that is decided; `NULL` computes it from `LS`.
#' @param cumsum_target numeric vector or `NULL` (default), the departure
#'   deadlines with every session's energy due (see `get_setpoints_v2g()`).
#' @param headroom numeric vector or `NULL`, the cumulative headroom of the
#'   sessions arrived by each slot (see `v2g_headroom_cumsum()`).
#'
#' @keywords internal
#'
capacity_v2g_window <- function(
  G,
  LF,
  LS,
  direction,
  time_horizon,
  LFmax,
  import_capacity,
  export_capacity,
  lambda = 0,
  energy_ratio = c(1, 1),
  cumsum_min = NULL,
  discharge_floor = NULL,
  cumsum_target = NULL,
  headroom = NULL
) {
  time_slots <- length(LF)
  LFmax <- as.numeric(rep_len(LFmax, time_slots))
  if (is.null(discharge_floor)) {
    discharge_floor <- v2g_discharge_floor(
      round(as.numeric(G), 2),
      round(as.numeric(LS), 2),
      import_capacity
    )
  }

  plan <- function(energy_ratio, cumsum_min, headroom, import_capacity,
                   export_capacity) {
    capacity_window(
      G = G,
      LF = LF,
      LS = LS,
      direction = direction,
      time_horizon = time_horizon,
      LFmax = LFmax,
      import_capacity = import_capacity,
      export_capacity = export_capacity,
      place_slice = function(LF, time_horizon, LS, LFmax, import_capacity,
                             export_capacity, energy_ratio, cumsum_min) {
        demand_grid_v2g_window(
          G = G,
          LF = LF,
          LS = LS,
          direction = direction,
          time_horizon = time_horizon,
          LFmax = LFmax,
          import_capacity = import_capacity,
          export_capacity = export_capacity,
          lambda = lambda,
          energy_ratio = energy_ratio,
          cumsum_min = cumsum_min,
          # Charge-only: the placement puts back the slice's energy and never
          # discharges the rest of the fleet (which would reshape slots within
          # the caps). Any discharge the breach needs is already in the slice.
          LFmin = 0
        )
      },
      energy_ratio = energy_ratio,
      cumsum_min = cumsum_min,
      LFmin = pmin(pmax(-LFmax, discharge_floor), 0),
      headroom = headroom
    )
  }

  if (is.null(cumsum_target)) {
    return(plan(
      energy_ratio,
      cumsum_min,
      NULL,
      import_capacity,
      export_capacity
    ))
  }
  G <- round(as.numeric(G), 2)
  LS <- round(as.numeric(LS), 2)
  # What the rest of the site already imports beyond the cap, and exports
  # beyond it with the uncontrolled fleet (see
  # solve_optimization_window_v2g())
  import_own <- pmax(import_capacity, LS - G)
  export_own <- pmax(export_capacity, G - LS - round(as.numeric(LF), 2))
  breach <- function(O, import_cap, export_cap) {
    net <- LS + O - G
    sum(pmax(net - import_cap, 0) + pmax(-net - export_cap, 0))
  }
  O_target <- plan(
    c(1, 1),
    cumsum_target,
    headroom,
    import_capacity,
    export_capacity
  )
  if (breach(O_target, import_own, export_own) < 0.01) {
    return(O_target)
  }
  O_target <- plan(c(1, 1), cumsum_target, headroom, import_own, export_own)
  if (breach(O_target, import_own, export_own) < 0.01) {
    return(O_target)
  }
  message_once(
    "\u26A0\uFE0F V2G optimisation warning: the grid capacities cannot fit the energy of every session in some windows. Those sessions leave below their departure level, as little as the capacities allow."
  )
  plan(energy_ratio, cumsum_min, NULL, import_own, export_own)
}


#' Minimisation of net power with bidirectional flexibility (single window)
#'
#' @param energy_ratio numeric vector `c(min, max)`, share of the flexible
#'   load's energy the optimized load must carry (net of discharge). `c(1, 1)`
#'   (default) preserves the energy exactly; a range lets the optimizer drop
#'   energy - down to `min` - when the grid capacity cannot fit `max`.
#' @param LFmin numeric vector (or `NULL`, default), per-slot floor of the
#'   optimized load on top of `-LFmax`. `get_setpoints_v2g()` (for the grid
#'   and combined objectives) and `capacity_v2g_window()` pass
#'   `v2g_discharge_floor()`, so the fleet never discharges where that only
#'   adds export.
#' @param cumsum_target,headroom numeric vectors or `NULL` (default): the
#'   departure deadlines with every session's energy due, and the cumulative
#'   headroom of the sessions. See `solve_optimization_window_v2g()`.
#'
#' @keywords internal
#'
demand_grid_v2g_window <- function(
  G,
  LF,
  LS,
  direction,
  time_horizon,
  LFmax,
  import_capacity,
  export_capacity,
  lambda = 0,
  energy_ratio = c(1, 1),
  cumsum_min = NULL,
  LFmin = NULL,
  cumsum_target = NULL,
  headroom = NULL
) {
  time_slots <- length(LF)
  identityMat <- diag(time_slots)

  P <- 2 * identityMat * (1 + lambda)
  q <- 2 * (LS - G - lambda * LF)

  solve_optimization_window_v2g(
    G,
    LF,
    LS,
    direction,
    time_horizon,
    LFmax,
    import_capacity,
    export_capacity,
    P,
    q,
    energy_ratio,
    cumsum_min,
    LFmin,
    cumsum_target = cumsum_target,
    headroom = headroom
  )
}


#' Minimisation of the energy cost with bidirectional flexibility (single
#' window)
#'
#' The V2G counterpart of `demand_cost_window()`: the optimized load `O` may be
#' negative (discharge), within the same bounds as `demand_grid_v2g_window()`
#' (`get_bounds_v2g()`), and the site's import `I` and export `E` are priced
#' at `PI` and `PE`. A binary grid mode keeps the site from importing and
#' exporting in the same slot (when `lambda = 0`; otherwise the problem is a
#' QP with the export price clipped to the import price, as in
#' `demand_cost_window()`).
#'
#' No discharge floor (`v2g_discharge_floor()`) applies by default: the fleet
#' discharges into export when the export price pays for the energy charged
#' back later, which is the economic case of V2G. A fourth block of variables,
#' the fleet's net discharge `D >= max(-O, 0)`, carries a tiny cost so that a
#' discharge that earns nothing (a tie, e.g. discharging into a flat export
#' price to charge in another exporting slot) is never chosen. It also carries
#' the `discharge_cost` of the batteries, so the fleet discharges only when
#' the price spread pays for it.
#'
#' @inheritParams demand_cost_window
#' @param lambda numeric, penalty on the change of the optimized load between
#'   slots, `lambda * sum((O_t - O_{t-1})^2)`, as in `demand_cost_window()`.
#' @param LFmin numeric vector or `NULL` (default), per-slot floor of the
#'   optimized load. See `demand_grid_v2g_window()`.
#' @param discharge_eff numeric, discharge efficiency (0, 1] of the vehicles,
#'   one value or one per slot (see `v2g_fleet_discharge_eff()`).
#'   Below 1, every kWh discharged must be charged back as `1 / discharge_eff`
#'   kWh, as the scheduler counts it, so a discharge pays only when the price
#'   spread covers the losses (see `solve_optimization_window_v2g()`).
#' @param discharge_cost numeric, cost per kWh discharged to the grid
#'   (default 0), on top of the tie-break price.
#' @param minimize_grid_congestion character, `"volume"` or `"peak"` (see
#'   [smart_v2g()])
#' @inheritParams demand_grid_v2g_window
#'
#' @return numeric vector, the optimized load
#' @keywords internal
#'
demand_cost_v2g_window <- function(
  G,
  LF,
  LS,
  PI,
  PE,
  PTD,
  PTU,
  direction,
  time_horizon,
  LFmax,
  import_capacity,
  export_capacity,
  lambda = 0,
  energy_ratio = c(1, 1),
  cumsum_min = NULL,
  LFmin = NULL,
  discharge_eff = 1,
  discharge_cost = 0,
  cumsum_target = NULL,
  headroom = NULL,
  minimize_grid_congestion = "volume"
) {
  time_slots <- length(LF)
  PI <- rep_len(as.numeric(PI), time_slots)
  PE <- rep_len(as.numeric(PE), time_slots)
  PTD <- rep_len(as.numeric(PTD), time_slots)
  PTU <- rep_len(as.numeric(PTU), time_slots)

  # Unknown variable: X = [O, I, E, D]
  # As in demand_cost_window(), the quadratic term penalizes ramping, with a
  # tiny diagonal term that makes it positive definite for OSQP.
  P <- matrix(0, 4 * time_slots, 4 * time_slots)
  P[seq_len(time_slots), seq_len(time_slots)] <- 2 *
    lambda *
    (get_lambda_matrix(time_slots) + 1e-6 * diag(time_slots))
  # The tie-break price goes on the discharge and on the export: a discharge
  # that earns nothing is not made, and one that earns as much by cutting
  # import as by exporting cuts import.
  tiebreak <- v2g_discharge_tiebreak(c(PI, PE, PTD, PTU))
  q <- c(
    PTD - PTU,
    PI,
    -PE + tiebreak,
    rep(tiebreak + discharge_cost, time_slots)
  )

  solve_optimization_window_v2g(
    G,
    LF,
    LS,
    direction,
    time_horizon,
    LFmax,
    import_capacity,
    export_capacity,
    P,
    q,
    energy_ratio,
    cumsum_min,
    LFmin,
    discharge_eff = discharge_eff,
    cumsum_target = cumsum_target,
    headroom = headroom,
    headroom_tiebreak = tiebreak,
    minimize_grid_congestion = minimize_grid_congestion
  )
}


#' Combined optimisation with bidirectional flexibility (single window)
#'
#' Blends `demand_grid_v2g_window()` and `demand_cost_v2g_window()` as
#' `demand_combined_window()` blends the one-way objectives: `w` weighs the
#' squared net power (normalised by the squared mean import price) and `1 - w`
#' the energy cost. `w = 1` minimises the net power and `w = 0` the cost;
#' `get_setpoints_v2g()` routes those end weights to the pure objectives. The
#' problem is a QP (export price clipped to the import price), and
#' `get_setpoints_v2g()` passes the discharge floor of the grid objective,
#' because the squared net-power term trades a shallow export for a deeper one
#' (see `v2g_discharge_floor()`).
#'
#' With a `discharge_cost` above 0, a fourth block of variables, the net
#' discharge `D` (as in `demand_cost_v2g_window()`), carries `(1 - w) *
#' discharge_cost`, the cost side's share.
#'
#' @inheritParams demand_cost_v2g_window
#' @param w numeric, optimization objective weight (`w = 1` minimizes net
#'   power while `w = 0` minimizes cost).
#'
#' @return numeric vector, the optimized load
#' @keywords internal
#'
demand_combined_v2g_window <- function(
  G,
  LF,
  LS,
  PI,
  PE,
  PTD,
  PTU,
  direction,
  time_horizon,
  LFmax,
  import_capacity,
  export_capacity,
  w,
  lambda = 0,
  energy_ratio = c(1, 1),
  cumsum_min = NULL,
  LFmin = NULL,
  discharge_eff = 1,
  discharge_cost = 0,
  cumsum_target = NULL,
  headroom = NULL,
  minimize_grid_congestion = "volume"
) {
  time_slots <- length(LF)
  PI <- rep_len(as.numeric(PI), time_slots)
  PE <- rep_len(as.numeric(PE), time_slots)
  PTD <- rep_len(as.numeric(PTD), time_slots)
  PTU <- rep_len(as.numeric(PTU), time_slots)
  scale <- mean(PI)^2

  # Unknown variable: X = [O, I, E]
  # Grid term normalized by the squared mean import price, ramping penalty as
  # in demand_combined_window().
  P <- matrix(0, 3 * time_slots, 3 * time_slots)
  P[seq_len(time_slots), seq_len(time_slots)] <-
    2 * w * scale * diag(time_slots) +
    2 * lambda * get_lambda_matrix(time_slots)
  q <- c(
    (1 - w) * (PTD - PTU) - 2 * w * scale * (round(G, 2) - round(LS, 2)),
    (1 - w) * PI,
    -(1 - w) * PE
  )
  if (discharge_cost > 0) {
    # X = [O, I, E, D], with the net discharge `D` priced at the cost side's
    # share of the degradation.
    P <- rbind(
      cbind(P, matrix(0, 3 * time_slots, time_slots)),
      matrix(0, time_slots, 4 * time_slots)
    )
    q <- c(q, rep((1 - w) * discharge_cost, time_slots))
  }

  solve_optimization_window_v2g(
    G,
    LF,
    LS,
    direction,
    time_horizon,
    LFmax,
    import_capacity,
    export_capacity,
    P,
    q,
    energy_ratio,
    cumsum_min,
    LFmin,
    discharge_eff = discharge_eff,
    cumsum_target = cumsum_target,
    headroom = headroom,
    headroom_tiebreak = (1 - w) * v2g_discharge_tiebreak(c(PI, PE, PTD, PTU)),
    minimize_grid_congestion = minimize_grid_congestion
  )
}


#' Cost of a unit of V2G discharge that breaks ties
#'
#' A linear cost objective is indifferent between many profiles: with a flat
#' export price, discharging in one exporting slot to charge in another earns
#' exactly nothing. `demand_cost_v2g_window()` charges the fleet's net
#' discharge this tiny price, 1e-4 of the largest absolute price (1e-4 when
#' every price is 0), so such round trips are never chosen, while a discharge
#' that earns more than that still is.
#'
#' @param prices numeric vector, the prices of the window.
#'
#' @return numeric scalar
#' @keywords internal
#'
v2g_discharge_tiebreak <- function(prices) {
  prices <- abs(prices[is.finite(prices)])
  largest <- max(c(prices, 0))
  1e-4 * if (largest > 0) largest else 1
}


#' Grid capacities the connected V2G vehicles can reach
#'
#' A cap can ask for more than the connected vehicles can give (an import cap
#' of -20 kW with 15 kW of vehicles plugged in, or any cap before the first
#' arrival). Each cap is raised only as far as the fleet's physical reach
#' (`LFmax` in both directions), so the setpoint still gets as close to it as
#' the vehicles allow.
#'
#' @param G,LS,LFmax,import_capacity,export_capacity numeric vectors of the
#'   window (see `solve_optimization_window_v2g()`)
#'
#' @return list with `import_cap` and `export_cap`, or `NULL` when every cap
#'   is within reach
#' @keywords internal
#'
v2g_reach_caps <- function(G, LS, LFmax, import_capacity, export_capacity) {
  time_slots <- length(G)
  LFmax <- rep_len(as.numeric(LFmax), time_slots)
  if (!any(is.finite(LFmax))) {
    return(NULL)
  }
  import_cap <- rep_len(as.numeric(import_capacity), time_slots)
  export_cap <- rep_len(as.numeric(export_capacity), time_slots)
  import_reach <- pmax(import_cap, LS - G - LFmax)
  export_reach <- pmax(export_cap, G - LS - LFmax)
  unreachable <- (import_reach > import_cap) | (export_reach > export_cap)
  if (!any(unreachable, na.rm = TRUE)) {
    return(NULL)
  }
  list(import_cap = import_reach, export_cap = export_reach)
}

v2g_reach_message <- "\u26A0\uFE0F V2G optimisation warning: the connected vehicles cannot reach the grid capacity in some slots. Approaching it as far as their power allows."


solve_optimization_window_v2g <- function(
  G,
  LF,
  LS,
  direction,
  time_horizon,
  LFmax,
  import_capacity,
  export_capacity,
  P,
  q,
  energy_ratio = c(1, 1),
  cumsum_min = NULL,
  LFmin = NULL,
  discharge_eff = 1,
  discharge_slots = NULL,
  cumsum_target = NULL,
  headroom = NULL,
  headroom_tiebreak = 0,
  plan = NULL,
  minimize_grid_congestion = "volume"
) {
  G <- round(G, 2)
  LF <- round(LF, 2)
  LS <- round(LS, 2)

  time_slots <- length(G)
  if (is.null(time_horizon)) {
    time_horizon <- time_slots
  }

  # `q` longer than the window: the cost and combined objectives, whose
  # unknown is X = [O, I, E] (and the net discharge `D`, see
  # demand_cost_v2g_window()) instead of the optimized load alone.
  has_grid_flows <- length(q) > time_slots

  # Discharge losses (cost and combined objectives): a kWh discharged to the
  # grid drains `1 / discharge_eff` kWh from the battery, which the vehicle
  # must charge back, as the scheduler counts it (schedule_sessions_v2g()).
  # Counting them with a discharge variable `D >= -O` would let the solver
  # waste energy (claim losses it does not have) whenever charging more pays,
  # e.g. to absorb a PV export under the combined objective. Two passes keep
  # the model convex and exact instead: the first plans without losses and
  # fixes the slots that discharge; the second weighs the optimized load of
  # those slots by `1 / discharge_eff` in the energy and departure rows, with
  # discharge only (and charge only elsewhere), so it may trim a discharge the
  # losses make not worth it. When the second pass is infeasible the first
  # plan stands. The second pass keeps the plan of the first (see below).
  if (has_grid_flows && any(discharge_eff < 1) && is.null(discharge_slots)) {
    solve_pass <- function(discharge_eff, discharge_slots, plan) {
      solve_optimization_window_v2g(
        G,
        LF,
        LS,
        direction,
        time_horizon,
        LFmax,
        import_capacity,
        export_capacity,
        P,
        q,
        energy_ratio,
        cumsum_min,
        LFmin,
        discharge_eff = discharge_eff,
        discharge_slots = discharge_slots,
        cumsum_target = cumsum_target,
        headroom = headroom,
        headroom_tiebreak = headroom_tiebreak,
        plan = plan,
        minimize_grid_congestion = minimize_grid_congestion
      )
    }
    O_lossless <- solve_pass(1, NULL, NULL)
    discharging <- O_lossless < 0
    if (!any(discharging)) {
      return(O_lossless)
    }
    O_losses <- solve_pass(discharge_eff, discharging, attr(O_lossless, "plan"))
    if (is.null(O_losses)) {
      message_once(
        "\u26A0\uFE0F V2G optimisation warning: the discharge losses do not fit in some windows. Planning them without the losses; the scheduler still charges them back."
      )
      return(O_lossless)
    }
    return(O_losses)
  }

  if (has_grid_flows) {
    P <- optimization_normalize_quadratic(
      P,
      problem_name = "V2G optimisation"
    )
  }

  # Energy the optimized load must carry: by default exactly the profile's own
  # (`energy_ratio = c(1, 1)`), otherwise the range `[min, max] * sum(LF)`.
  energy_ratio <- demand_check_energy_ratio(
    energy_ratio,
    direction,
    time_horizon,
    time_slots
  )
  LF_energy <- sum(LF)
  energy_share <- function(ratio) {
    if (ratio < 1) round(ratio * LF_energy, 2) else LF_energy
  }
  energy_lb <- energy_share(energy_ratio[1])
  energy_ub <- energy_share(energy_ratio[2])
  q_on_target <- q

  solve_with_caps <- function(
    import_cap,
    export_cap,
    clamp_to_lf = FALSE,
    energy_floor = energy_lb,
    energy_ceiling = energy_ub,
    cumsum_lb = cumsum_min,
    headroom_cumsum = NULL,
    q_solve = q,
    least_congestion = FALSE
  ) {
    bounds <- get_bounds_v2g(
      time_slots,
      G,
      LF,
      LS,
      direction,
      time_horizon,
      LFmax,
      import_cap,
      export_cap,
      cumsum_lb,
      LFmin,
      headroom = headroom_cumsum
    )

    # Minimal-relaxation retry: guarantee the original profile O = LF is a
    # feasible point. LFmax can sit below LF (e.g. when the caller pre-shrinks
    # the max power for discharge conversion losses), which would pull ub_O
    # under LF, so widen the optimized-load box to admit it.
    if (clamp_to_lf) {
      bounds$ub_O <- pmax(bounds$ub_O, LF)
      bounds$lb_O <- pmin(bounds$lb_O, LF)
    }

    if (!is.null(discharge_slots)) {
      # Second pass of the discharge losses (see above): delivered energy is
      # `O / discharge_eff` in the discharging slots and `O` elsewhere.
      weight <- ifelse(discharge_slots, 1 / discharge_eff, 1)
      bounds$Amat_cumsum <- sweep(bounds$Amat_cumsum, 2, weight, `*`)
      bounds$Amat_energy <- bounds$Amat_energy * matrix(weight, nrow = 1)
      bounds$ub_O[discharge_slots] <- pmin(bounds$ub_O[discharge_slots], 0)
      bounds$lb_O[!discharge_slots] <- pmax(bounds$lb_O[!discharge_slots], 0)
    }

    # The departure deadlines never ask for more than the energy row: both
    # are rounded separately and must not contradict each other.
    bounds$lb_cumsum <- pmin(bounds$lb_cumsum, energy_floor)

    if (least_congestion) {
      bounds <- v2g_least_congestion(
        bounds,
        net0 = LS - G,
        import_capacity = import_capacity,
        export_capacity = export_capacity,
        import_cap = import_cap,
        export_cap = export_cap,
        energy_floor = energy_floor,
        energy_ceiling = energy_ceiling,
        keep_energy = energy_floor < LF_energy
      )
      if (is.null(bounds)) {
        return(list(result = list(status_message = "Infeasible"), x = NULL))
      }
      energy_floor <- bounds$lb_energy
      energy_ceiling <- bounds$ub_energy
    }

    if (has_grid_flows) {
      return(solve_grid_flows_v2g(
        bounds,
        G,
        LS,
        P,
        q_solve,
        energy_floor,
        energy_ceiling,
        rho = if (least_congestion) optimization_congestion_rho()
      ))
    }

    constraint_mats <- list(
      bounds$Amat_O,
      bounds$Amat_cumsum,
      bounds$Amat_energy
    )
    A <- Matrix::Matrix(do.call(rbind, constraint_mats), sparse = TRUE)
    l_vec <- c(bounds$lb_O, bounds$lb_cumsum, energy_floor)
    u_vec <- c(bounds$ub_O, bounds$ub_cumsum, energy_ceiling)

    solve_osqp(
      P = P,
      q = q_solve,
      A = A,
      lb = l_vec,
      ub = u_vec
    )
  }

  # The objective improves when load is removed, so an energy range would be
  # read as "deliver the minimum". Reward each unit of optimized load kept by
  # more than the objective can gain from dropping it (see
  # demand_solve_window()): the solver keeps as much energy as the caps admit
  # and shapes it after.
  rewarded_q <- function(import_cap, export_cap) {
    base_bounds <- get_bounds_v2g(
      time_slots,
      G,
      LF,
      LS,
      direction,
      time_horizon,
      LFmax,
      import_cap,
      export_cap,
      cumsum_min,
      LFmin
    )
    reward <- demand_energy_reward(
      P,
      q,
      envelope = max(abs(base_bounds$ub_O[is.finite(base_bounds$ub_O)]), 0) +
        max(abs(LS - G))
    )
    # Rewarded is the energy delivered, as the energy row counts it: in the
    # second pass of the discharge losses a discharge drains `1 /
    # discharge_eff`, so a discharge and its recharge earn nothing.
    if (!is.null(discharge_slots)) {
      reward <- reward * ifelse(discharge_slots, 1 / discharge_eff, 1)
    }
    q[seq_len(time_slots)] <- q[seq_len(time_slots)] - reward
    q
  }
  tol <- optimization_solution_tolerance()

  # The V2G plans (`cumsum_target`, see get_setpoints_v2g()), tried in turn
  # until one solves:
  #   1. Every session's energy due at its departure, with its headroom on
  #      top, under the grid capacities as given. There is no reward for
  #      energy: the energy row starts at the sessions' energy, so the headroom
  #      is charged only where the objective gains. A linear objective can be
  #      indifferent to it (a free export), so the cost and combined
  #      objectives price each kWh above the energy at their tie-break.
  #   2. The same, with each cap relaxed only as far as the connected
  #      vehicles' power cannot reach it (see v2g_reach_caps()).
  #   2b. Where 2 does not solve, the import breach lowered as far as the
  #      vehicles can: see below.
  #   3. The same, with the import cap raised to what the rest of the site
  #      already imports beyond it, and the export cap to what the site
  #      exports beyond it with the uncontrolled fleet: the vehicles are never
  #      drained for a breach the site has without them, never take less of
  #      an export breach than uncontrolled, and still take export and
  #      discharge into a peak where their objective gains.
  #   4. Energy dropped as far as those caps force, without headroom: a
  #      session gives up energy only where its own charge does not fit.
  # With `minimize_grid_congestion = "peak"`, a plan priced on the grid flows
  # goes from 2 to the caps of 3 (2p) and then of 4 (4p), and leaves the least
  # energy above the capacities, with the lowest highest step, before its
  # objective. The departure levels come first: 4p only drops energy that 3
  # has no room for, and before the congestion is looked at. 2b to 4 stay
  # behind them for a window the solver could not finish.
  # A second pass of the discharge losses solves the plan of the first one
  # only (`plan`), and returns NULL when it does not solve.
  if (!is.null(cumsum_target)) {
    headroom_cumsum <- if (is.null(headroom)) {
      rep(0, time_slots)
    } else {
      round(rep_len(as.numeric(headroom), time_slots), 2)
    }
    q_on_target[seq_len(time_slots)] <- q_on_target[seq_len(time_slots)] +
      headroom_tiebreak
    planned <- function(plan) {
      O <- if (plan$on_target) {
        solve_with_caps(
          plan$import_cap,
          plan$export_cap,
          energy_floor = LF_energy,
          energy_ceiling = LF_energy + headroom_cumsum[time_slots],
          cumsum_lb = cumsum_target,
          headroom_cumsum = headroom_cumsum,
          q_solve = q_on_target,
          least_congestion = isTRUE(plan$least_congestion)
        )
      } else {
        solve_with_caps(
          plan$import_cap,
          plan$export_cap,
          energy_floor = energy_lb,
          energy_ceiling = energy_ub,
          # The plan of the least congestion fixes the energy itself
          q_solve = if (isTRUE(plan$least_congestion)) {
            q
          } else {
            rewarded_q(plan$import_cap, plan$export_cap)
          },
          least_congestion = isTRUE(plan$least_congestion)
        )
      }
      if (demand_highs_is_optimal(O$result)) {
        structure(round(O$x[seq_len(time_slots)], 2), plan = plan)
      }
    }
    if (!is.null(plan)) {
      return(planned(plan))
    }

    plans <- list(list(
      on_target = TRUE,
      import_cap = import_capacity,
      export_cap = export_capacity
    ))
    reach <- v2g_reach_caps(G, LS, LFmax, import_capacity, export_capacity)
    if (!is.null(reach)) {
      plans <- c(plans, list(list(
        on_target = TRUE,
        import_cap = reach$import_cap + tol,
        export_cap = reach$export_cap + tol,
        message = v2g_reach_message
      )))
    }
    import_own <- pmax(import_capacity, LS - G) + tol
    export_own <- pmax(export_capacity, G - LS - LF) + tol
    energy_message <- "\u26A0\uFE0F V2G optimisation warning: the grid capacities cannot fit the energy of every session in some windows. Those sessions leave below their departure level, as little as the capacities allow."
    if (
      has_grid_flows &&
        minimize_grid_congestion == "peak" &&
        any(import_own > import_capacity + 2 * tol |
          export_own > export_capacity + 2 * tol)
    ) {
      plans <- c(plans, list(
        list(
          on_target = TRUE,
          import_cap = import_own,
          export_cap = export_own,
          least_congestion = TRUE,
          message = "\u26A0\uFE0F V2G optimisation warning: the grid capacity cannot be met in some windows. Leaving the least energy above it there, with the lowest highest step."
        ),
        list(
          on_target = FALSE,
          import_cap = import_own,
          export_cap = export_own,
          least_congestion = TRUE,
          message = energy_message
        )
      ))
    }
    for (plan in plans) {
      O <- planned(plan)
      if (!is.null(O)) {
        if (!is.null(plan$message)) {
          message_once(plan$message)
        }
        return(O)
      }
    }

    # 2b. Where the vehicles cannot cover the whole import breach, they still
    #     lower it: the import held at the lowest uniform level `z` above the
    #     cap that their energy and power sustain, found by bisection, and
    #     never above what the rest of the site imports.
    cap_vec <- rep_len(as.numeric(import_capacity), time_slots)
    breach <- pmax(LS - G - cap_vec, 0)
    breach[!is.finite(breach)] <- 0
    if (any(breach > tol)) {
      level_plan <- function(z) {
        list(
          on_target = TRUE,
          import_cap = pmin(pmax(cap_vec, LS - G), cap_vec + z) + tol,
          export_cap = export_own,
          message = "\u26A0\uFE0F V2G optimisation warning: the grid capacity cannot be met in some windows. The vehicles hold the import at the lowest level their energy and power can sustain."
        )
      }
      lo <- 0
      hi <- max(breach)
      best <- planned(level_plan(hi))
      if (!is.null(best)) {
        for (i in seq_len(10)) {
          mid <- (lo + hi) / 2
          O_mid <- planned(level_plan(mid))
          if (is.null(O_mid)) {
            lo <- mid
          } else {
            best <- O_mid
            hi <- mid
          }
        }
        message_once(attr(best, "plan")$message)
        return(best)
      }
    }

    plans <- list(
      list(
        on_target = TRUE,
        import_cap = import_own,
        export_cap = export_own,
        message = "\u26A0\uFE0F V2G optimisation warning: the rest of the site breaks the grid capacity in some windows. The vehicles keep their energy and add nothing to the breach."
      ),
      list(
        on_target = FALSE,
        import_cap = import_own,
        export_cap = export_own,
        message = energy_message
      )
    )
    for (plan in plans) {
      O <- planned(plan)
      if (!is.null(O)) {
        if (!is.null(plan$message)) {
          message_once(plan$message)
        }
        return(O)
      }
    }
  }

  if (energy_lb < energy_ub) {
    q <- rewarded_q(import_capacity, export_capacity)
  }

  # First solve: keep the original grid limits.
  O <- solve_with_caps(import_capacity, export_capacity)
  if (demand_highs_is_optimal(O$result)) {
    return(round(O$x[seq_len(time_slots)], 2))
  }
  if (!is.null(discharge_slots)) {
    # Second pass of the discharge losses: no fallbacks, the first pass stands.
    return(NULL)
  }

  # Fallback solves: the original grid limits make the problem infeasible.
  # Instead of removing the grid constraints entirely, raise the per-slot caps
  # only as far as a reference profile already needs (import LS + LF_ref - G,
  # export G - LS - LF_ref). Slots within their caps keep the true capacity, so
  # the optimiser can never create a violation worse than that profile had.
  # The retry with the original profile is feasible BY CONSTRUCTION: O = LF
  # satisfies energy equality (sum(O) = sum(LF)) and cumsum bounds (derived
  # from LF) trivially, the relaxed caps admit its net flows, and clamp_to_lf
  # lifts ub_O to LF when LFmax would otherwise pull it below. The
  # minimum-energy retry tried first is the same construction on the scaled
  # profile (see demand_solve_window()). A small tolerance absorbs the
  # 2-decimal rounding of the bounds (`tol`).
  relax_to <- function(LF_ref, energy) {
    solve_with_caps(
      pmax(import_capacity, LS + LF_ref - G) + tol,
      pmax(export_capacity, G - LS - LF_ref) + tol,
      clamp_to_lf = TRUE,
      energy_floor = energy,
      energy_ceiling = energy
    )
  }

  # Reach first (see v2g_reach_caps()), so the setpoint still gets as close to
  # the cap as the vehicles allow instead of falling back to the original
  # profile in the whole window. Not feasible by construction (the energy and
  # departure rows may still conflict), hence the retries below.
  reach <- v2g_reach_caps(G, LS, LFmax, import_capacity, export_capacity)
  if (!is.null(reach)) {
    O <- solve_with_caps(reach$import_cap + tol, reach$export_cap + tol)
    if (demand_highs_is_optimal(O$result)) {
      message_once(v2g_reach_message)
      return(round(O$x[seq_len(time_slots)], 2))
    }
  }

  # Energy first: when the range admits less than the full profile, relax the
  # caps only as far as the minimum-energy profile needs and deliver that
  # minimum. Then add as much of the range on top as fits with no more import
  # than that solution (the energy reward above): only an import breach needs
  # less energy, while an export breach needs more, so the minimum alone would
  # make it worse. A minimum of 0 is skipped (no profile to relax towards).
  LF_min <- if (energy_lb < round(LF_energy, 2) && LF_energy > 0) {
    round(LF * energy_lb / LF_energy, 2)
  } else {
    LF
  }
  if (!identical(LF_min, LF) && sum(LF_min) > 0) {
    message_once(
      "\u26A0\uFE0F V2G optimisation warning: even the minimum energy does not fit under the grid capacity in some windows. Relaxing grid capacity to the minimum-energy profile in the affected windows."
    )
    O <- relax_to(LF_min, sum(LF_min))
    if (demand_highs_is_optimal(O$result)) {
      O_min <- O$x[seq_len(time_slots)]
      O <- solve_with_caps(
        pmax(import_capacity, LS + O_min - G) + tol,
        pmax(export_capacity, G - LS - LF_min) + tol,
        energy_floor = min(energy_lb, sum(O_min)),
        energy_ceiling = energy_ub
      )
      if (demand_highs_is_optimal(O$result)) {
        O_min <- O$x[seq_len(time_slots)]
      }
      return(round(O_min, 2))
    }
  }

  # Capacity second: the original, unshifted profile.
  message_once(
    "\u26A0\uFE0F V2G optimisation warning: optimisation not feasible in some windows. Relaxing grid capacity to the original profile in the affected windows."
  )
  O <- relax_to(LF, LF_energy)
  if (demand_highs_is_optimal(O$result)) {
    return(round(O$x[seq_len(time_slots)], 2))
  }

  # Unreachable for well-formed inputs: the relaxation above is feasible by
  # construction, so reaching here means the solver crashed. Surface it loudly
  # and fall back to the untouched input profile as a last resort.
  message_once(paste0(
    "\u26A0\uFE0F V2G optimisation warning: ",
    O$result$status_message,
    ". No optimisation provided."
  ))
  LF
}


#' Bounds of a V2G window held at its least grid congestion
#'
#' Tightens the output of `get_bounds_v2g()` to the plans with the most energy
#' within `[energy_floor, energy_ceiling]` (with `keep_energy`), then the least energy above the grid capacities, then the
#' lowest highest step (see [optimization_least_congestion()]).
#'
#' @param bounds list, output of `get_bounds_v2g()` for the caps `import_cap`
#'   and `export_cap`
#' @param net0 numeric vector, net flow without the vehicles (kW)
#' @param import_capacity,export_capacity numeric vectors, the capacities
#' @param import_cap,export_cap numeric vectors, what each slot may reach
#' @param energy_floor,energy_ceiling numeric, energy range of the window
#' @param keep_energy logical, whether to fix the energy at its most first
#'
#' @return `bounds` with its `lb_O`, `ub_O`, `lb_cumsum`, `ub_cumsum`,
#'   `lb_energy` and `ub_energy` tightened, or `NULL` without a solution
#' @keywords internal
#'
v2g_least_congestion <- function(
  bounds,
  net0,
  import_capacity,
  export_capacity,
  import_cap,
  export_cap,
  energy_floor,
  energy_ceiling,
  keep_energy
) {
  time_slots <- length(net0)
  rows <- seq_len(time_slots)
  if (any(bounds$lb_O > bounds$ub_O)) {
    return(NULL)
  }
  A <- rbind(bounds$Amat_cumsum, bounds$Amat_energy)
  lhs <- round(c(bounds$lb_cumsum, energy_floor), 2)
  rhs <- round(c(bounds$ub_cumsum, energy_ceiling), 2)

  if (keep_energy) {
    most <- highs::highs_solve(
      L = as.numeric(bounds$Amat_energy),
      lower = bounds$lb_O,
      upper = bounds$ub_O,
      A = A,
      lhs = lhs,
      rhs = rhs,
      maximum = TRUE,
      control = optimization_highs_options()
    )
    if (!identical(most$status_message, "Optimal")) {
      return(NULL)
    }
    lhs[time_slots + 1] <- max(
      energy_floor,
      most$objective_value - optimization_solution_tolerance()
    )
  }

  # A slot misses its capacity only where its cap was raised for it, by more
  # than the tolerance the caps carry.
  slack <- function(cap, capacity) {
    excess <- rep_len(cap, time_slots) - rep_len(capacity, time_slots)
    ifelse(
      is.finite(excess) & excess > 2 * optimization_solution_tolerance(),
      excess,
      0
    )
  }
  least <- optimization_least_congestion(
    A = A,
    lhs = lhs,
    rhs = rhs,
    lower = bounds$lb_O,
    upper = bounds$ub_O,
    net0 = net0,
    import_capacity = import_capacity,
    export_capacity = export_capacity,
    import_slack = slack(import_cap, import_capacity),
    export_slack = slack(export_cap, export_capacity)
  )
  if (is.null(least)) {
    return(NULL)
  }
  # Outwards: solve_grid_flows_v2g() rounds its bounds to 2 decimals, and a
  # highest step rounded down would leave no plan under it.
  bounds$lb_O <- floor(least$lower * 100 + 1e-6) / 100
  bounds$ub_O <- ceiling(least$upper * 100 - 1e-6) / 100
  bounds$lb_cumsum <- least$lhs[rows]
  bounds$ub_cumsum <- least$rhs[rows]
  bounds$lb_energy <- least$lhs[time_slots + 1]
  bounds$ub_energy <- least$rhs[time_slots + 1]
  bounds
}


#' Solve a V2G window priced on its grid flows
#'
#' Builds the problem of `demand_cost_v2g_window()` and
#' `demand_combined_v2g_window()` on the bounds of `get_bounds_v2g()`. The
#' unknown is `X = [O, I, E]`, or `[O, I, E, D]` with the net discharge `D`:
#' the optimized load keeps the box, departure and energy rows of the grid
#' objective, and the site balance `O - I + E = G - LS` ties it to the import
#' and the export. Their upper bounds follow from the box of `O` (which already
#' carries the grid capacities, also negative ones), so the original-profile
#' fallbacks of `solve_optimization_window_v2g()` stay feasible by
#' construction: `I` and `E` are the profile's own net flows and
#' `D = max(-O, 0)`. Solved as in `demand_solve_window()`: a MILP with a binary
#' grid mode (no import and export in the same slot) when the objective is
#' linear, otherwise a QP with the export price clipped to the import price.
#'
#' @param bounds list, output of `get_bounds_v2g()`.
#' @param G,LS numeric vectors, production and static load.
#' @param P numeric matrix or `NULL`, normalised quadratic term.
#' @param q numeric vector, linear term.
#' @param energy_floor,energy_ceiling numeric, energy range of the window.
#' @param rho numeric or `NULL`, initial OSQP step (see `solve_osqp()`).
#'
#' @return list with `result` (its `status_message`) and `x`
#' @keywords internal
#'
solve_grid_flows_v2g <- function(
  bounds,
  G,
  LS,
  P,
  q,
  energy_floor,
  energy_ceiling,
  rho = NULL
) {
  time_slots <- length(G)
  n_blocks <- length(q) %/% time_slots
  has_discharge <- n_blocks == 4
  identityMat <- diag(time_slots)
  zeroMat <- identityMat * 0
  row_block <- function(O, I = O * 0, E = O * 0, D = O * 0) {
    if (has_discharge) cbind(O, I, E, D) else cbind(O, I, E)
  }

  # The tightest grid flows the optimized-load box admits (its bounds already
  # carry the grid capacities).
  import_mode_ub <- round(pmax(bounds$ub_O + LS - G, 0), 2)
  export_mode_ub <- round(pmax(G - LS - bounds$lb_O, 0), 2)

  A <- rbind(
    row_block(identityMat),
    row_block(zeroMat, I = identityMat),
    row_block(zeroMat, E = identityMat),
    # Site balance: O - I + E = G - LS
    row_block(identityMat, I = -identityMat, E = identityMat),
    row_block(bounds$Amat_cumsum),
    row_block(bounds$Amat_energy)
  )
  lb <- c(
    bounds$lb_O,
    rep(0, time_slots),
    rep(0, time_slots),
    G - LS,
    bounds$lb_cumsum,
    energy_floor
  )
  ub <- c(
    bounds$ub_O,
    import_mode_ub,
    export_mode_ub,
    G - LS,
    bounds$ub_cumsum,
    energy_ceiling
  )
  if (has_discharge) {
    # Net discharge: 0 <= D <= max(-lb_O, 0) and D + O >= 0.
    A <- rbind(
      A,
      row_block(zeroMat, D = identityMat),
      row_block(identityMat, D = identityMat)
    )
    lb <- c(lb, rep(0, time_slots), rep(0, time_slots))
    ub <- c(ub, round(pmax(-bounds$lb_O, 0), 2), rep(Inf, time_slots))
  }

  lb <- round(as.numeric(lb), 2)
  ub <- round(as.numeric(ub), 2)
  if (any(lb > ub)) {
    # An empty box (e.g. a negative import capacity the connected vehicles
    # cannot reach): infeasible, as OSQP reports for the grid objective, so
    # the caller moves on to its fallbacks without a HiGHS warning.
    return(list(result = list(status_message = "Infeasible"), x = NULL))
  }

  solver_data <- list(
    time_slots = time_slots,
    n_variables = n_blocks * time_slots,
    optimized_idx = seq_len(time_slots),
    import_idx = time_slots + seq_len(time_slots),
    export_idx = 2 * time_slots + seq_len(time_slots),
    grid_mode_idx = n_blocks * time_slots + seq_len(time_slots),
    A = A,
    P = P,
    q = q,
    has_grid_flows = TRUE,
    rho = rho,
    # HiGHS's default relative gap (1e-4) is measured against the whole
    # window's cost, the site's fixed import included, and lets a round trip
    # that earns nothing through (a discharge and its recharge at a flat
    # price): the tie-break that rules it out is smaller than the gap.
    mip_rel_gap = 0
  )
  solve_window_problem <- demand_select_window_solver(solver_data)
  solve_window_problem(
    solver_data,
    list(
      lb = lb,
      ub = ub,
      import_mode_ub = import_mode_ub,
      export_mode_ub = export_mode_ub
    )
  )
}


#' Discharge floor of the V2G optimized load
#'
#' Under the objectives with a squared net-power term (`"grid"`, combined and
#' `"capacity"`), discharge only serves to cut import, or to meet a negative
#' import capacity: in a slot where the site already exports, a discharge only
#' adds export. The
#' floor lets the fleet discharge at most down to a net power of
#' `min(import_capacity, 0)`, so not at all in a slot where the site exports
#' without it (under a non-negative import capacity). Without it the
#' minimum-squared-net-power LP trades a shallow export for a deeper one
#' (discharging into the first to charge more in the second), which raises the
#' export and can push it over `export_capacity`.
#'
#' The floor is always `<= 0 <= LF`, so the original profile stays a feasible
#' point for the fallbacks of `solve_optimization_window_v2g()`.
#'
#' The `"cost"` objective has no floor: there, discharging into export earns
#' the export price, and the fleet does it when that pays for the energy
#' charged back later (see `demand_cost_v2g_window()`).
#'
#' @param G,LS,import_capacity numeric vectors, production, static load and
#'   import capacity of the slots.
#'
#' @return numeric vector, the per-slot floor (`<= 0`) of the optimized load.
#' @keywords internal
#'
v2g_discharge_floor <- function(G, LS, import_capacity) {
  G <- as.numeric(G)
  import_capacity <- rep_len(as.numeric(import_capacity), length(G))
  pmin(G - as.numeric(LS) + pmin(import_capacity, 0), 0)
}


#' Load of a profile's non-responsive sessions
#'
#' @param sessions_window tibble, the sessions of the window, with `Responsive`.
#' @param profile character, the user profile.
#' @param dttm_seq datetime vector of the window.
#'
#' @return numeric vector, kW per slot (0 without such sessions).
#' @keywords internal
#'
profile_non_responsive_load <- function(sessions_window, profile, dttm_seq) {
  non_responsive_sessions <- sessions_window %>%
    dplyr::filter(
      .data$Profile == profile &
        (!.data$Responsive | is.na(.data$Responsive))
    )
  if (nrow(non_responsive_sessions) == 0) {
    return(rep(0, length(dttm_seq)))
  }
  non_responsive_sessions %>%
    evsim::get_demand(dttm_seq = dttm_seq, by = "Profile") %>%
    dplyr::pull(!!rlang::sym(profile))
}


get_bounds_v2g <- function(
  time_slots,
  G,
  LF,
  LS,
  direction,
  time_horizon,
  LFmax,
  import_capacity,
  export_capacity,
  cumsum_min = NULL,
  LFmin = NULL,
  headroom = NULL
) {
  identityMat <- diag(time_slots)
  cumsumMat <- triangulate_matrix(matrix(1, time_slots, time_slots), "l")
  # The headroom the sessions arrived by each slot may hold on top of their
  # energy (see v2g_headroom_cumsum()): `cumsum(O)` may run ahead of
  # `cumsum(LF)` by that much, forward only.
  headroom <- if (is.null(headroom)) 0 else rep_len(headroom, time_slots)

  # `rep_len`, not `rep`: callers such as capacity_v2g_window pass a per-slot
  # LFmax vector, and `rep(vec, time_slots)` would tile it to length
  # time_slots^2 and silently corrupt every downstream bound.
  LFmax_vct <- rep_len(LFmax, time_slots)
  LFmin_vct <- -LFmax_vct
  # An extra per-slot floor on the optimized load (see capacity_v2g_window()),
  # never above the nominal-power ceiling.
  if (!is.null(LFmin)) {
    LFmin_vct <- pmax(LFmin_vct, pmin(rep_len(LFmin, time_slots), LFmax_vct))
  }

  lb_O <- round(pmax(G - LS - export_capacity, LFmin_vct), 2)
  ub_O <- round(pmin(G - LS + import_capacity, LFmax_vct), 2)

  Amat_cumsum <- cumsumMat
  if (direction == "forward") {
    if (time_horizon == time_slots) {
      horizonMat_cumsum <- matrix(0, time_slots, time_slots)
    } else {
      horizonMat_cumsum <- triangulate_matrix(
        matrix(1, time_slots, time_slots),
        "l",
        -time_horizon
      )
    }
    horizonMat_identity <- triangulate_matrix(
      triangulate_matrix(matrix(1, time_slots, time_slots), "l"),
      "u",
      -time_horizon
    )

    ub_cumsum <- cumsumMat %*% LF + headroom
    # Without departure deadlines the load may discharge without limit. With
    # them (`cumsum_min`, see get_flex_envelope()), `cumsum(O)` must stay above
    # the energy owed to the departed sessions minus what the connected ones
    # can still discharge down to their SoC floor. Capped at `cumsum(LF)`, so
    # the original profile stays a feasible point for the fallback.
    lb_cumsum <- if (is.null(cumsum_min)) {
      rep(-Inf, time_slots)
    } else {
      pmin(rep_len(as.numeric(cumsum_min), time_slots), cumsumMat %*% LF)
    }

    ub_shift <- horizonMat_identity %*% LF + headroom
    ub_O <- pmin(pmax(ub_shift, lb_O), ub_O)
  } else {
    horizonMat_cumsum <- triangulate_matrix(
      matrix(1, time_slots, time_slots),
      "l",
      time_horizon
    )
    horizonMat_identity <- triangulate_matrix(
      triangulate_matrix(matrix(1, time_slots, time_slots), "u"),
      "l",
      time_horizon
    )

    lb_cumsum <- cumsumMat %*% LF
    ub_cumsum <- horizonMat_cumsum %*% LF

    ub_shift <- horizonMat_identity %*% LF
    ub_O <- pmin(pmax(ub_shift, lb_O), ub_O)
  }

  Amat_energy <- matrix(1, ncol = time_slots)
  lb_energy <- sum(LF)
  ub_energy <- sum(LF)

  list(
    Amat_O = identityMat,
    lb_O = lb_O,
    ub_O = ub_O,
    Amat_cumsum = Amat_cumsum,
    lb_cumsum = lb_cumsum,
    ub_cumsum = ub_cumsum,
    Amat_energy = Amat_energy,
    lb_energy = lb_energy,
    ub_energy = ub_energy
  )
}


schedule_sessions_v2g <- function(
  sessions,
  setpoint,
  power_th = 0,
  charging_power_min = 0,
  discharge_eff = 1,
  include_log = FALSE,
  show_progress = FALSE,
  soc_min = 0.2,
  soc_final_min = soc_max,
  soc_max = 1
) {
  if (show_progress) {
    cli::cli_h1("Scheduling V2G sessions")
  }

  log <- c()

  if (is.null(sessions) || nrow(sessions) == 0) {
    return(list(
      sessions = dplyr::tibble(),
      log = log
    ))
  }
  if (!all(c("datetime", "setpoint") %in% colnames(setpoint))) {
    stop(
      "Error: `setpoint` does not contain all required variables
      (see Arguments description)"
    )
  }

  resolution <- timefully::get_time_resolution(
    setpoint$datetime,
    units = "mins"
  )
  dttm_tz <- lubridate::tz(setpoint$datetime)

  check_charging_power_min(charging_power_min)
  check_soc_min(soc_min)
  check_soc_max(soc_max, soc_min)
  check_soc_final_min(soc_final_min, soc_min, soc_max)
  if (
    !is.numeric(discharge_eff) ||
      length(discharge_eff) != 1 ||
      is.na(discharge_eff) ||
      discharge_eff <= 0 ||
      discharge_eff > 1
  ) {
    stop("`discharge_eff` should be a numeric value in (0, 1]")
  }

  # `Energy` is the net target the session charges towards (`EnergyRequired`,
  # set by `expand_sessions()`), so it stops charging once it has it net of
  # discharge (`EnergyToCharge` grows by the discharged energy grossed up by
  # `discharge_eff`). Where the import capacity forces it, it leaves with
  # less, never below its arrival level. `EnergyHeadroom` is what it may hold
  # above its target where the setpoint asks for more (see v2g_headroom()),
  # without owing it back: `EnergyToCharge` then goes below 0.
  sessions_sch <- sessions %>%
    set_state_of_charge() %>%
    dplyr::filter(.data$ConnectionStartDateTime %in% setpoint$datetime)
  sessions_sch$EnergyHeadroom <- v2g_headroom(
    sessions_sch,
    soc_max,
    soc_final_min
  )
  sessions_sch <- sessions_sch %>%
    dplyr::mutate(ChargingHours = .data$Energy / .data$Power)

  if (nrow(sessions_sch) == 0) {
    message("Error: no `sessions` for `setpoint$datetime` period")
    return(list(
      sessions = dplyr::tibble(),
      log = log
    ))
  }

  sessions_expanded <- sessions_sch %>%
    evsim::expand_sessions(resolution = resolution)
  sessions_expanded <- sessions_expanded %>%
    left_join(
      select(
        sessions_sch,
        any_of(c(
          "Session",
          "ConnectionStartDateTime",
          "FlexibilityHours",
          "StateOfCharge",
          "BatteryCapacity",
          "EnergyHeadroom",
          "Efficiency"
        ))
      ),
      by = "Session"
    )
  # Without a `BatteryCapacity` column, the requirement takes the battery from
  # its arrival SoC to full.
  sessions_expanded$BatteryCapacity <- v2g_battery_capacity(
    sessions_expanded$EnergyRequired,
    sessions_expanded$StateOfCharge,
    sessions_expanded[["BatteryCapacity"]]
  )
  # The round trip of each session: `discharge_eff`, or, with an `Efficiency`
  # column, `Efficiency^2`. smart_v2g() counts the energy and the battery in
  # the grid-side kWh it takes to charge them, so a discharge of `d` kWh to
  # the grid drains `d / Efficiency^2` of them.
  sessions_expanded$DischargeEff <- if (
    "Efficiency" %in% names(sessions_expanded)
  ) {
    sessions_expanded$Efficiency^2
  } else {
    rep(discharge_eff, nrow(sessions_expanded))
  }
  sessions_expanded <- sessions_expanded %>%
    mutate(
      Power = 0,
      EnergyToCharge = .data$EnergyRequired,
      Flexible = NA,
      Exploited = NA,
      EnergyInBattery = .data$BatteryCapacity * .data$StateOfCharge,
      EnergyCeiling = .data$EnergyInBattery + .data$EnergyRequired +
        .data$EnergyHeadroom
    )

  timeslot_dttm <- NULL
  if (show_progress) {
    cli::cli_progress_step(
      "Simulating timeslot: {timeslot_dttm}",
      spinner = TRUE
    )
  }

  # How far the sessions are behind the setpoint's cumulative energy (kW per
  # slot). They charge into their headroom only up to it: where the scheduler
  # leaves out a discharge the setpoint planned (one below
  # `charging_power_min`), the charge that would have put it back must not
  # end up in the headroom.
  behind_plan <- 0

  for (timeslot in setpoint$datetime) {
    timeslot_dttm <- format(
      lubridate::as_datetime(timeslot, tz = dttm_tz),
      "%d/%m/%Y %H:%M"
    )
    setpoint_planned <- setpoint$setpoint[setpoint$datetime == timeslot]

    if (include_log) {
      log <- c(
        log,
        paste(
          "\u2500\u2500",
          timeslot_dttm,
          # "\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
          # \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
          # \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
          # \u2500\u2500\u2500\u2500\u2500\u2500"
          "\u2500\u2500"
        )
      )
    }

    if (show_progress) {
      cli::cli_progress_update()
    }

    # Filter sessions that are connected during this time slot
    # and calculate:
    #   - `PowerTimeslot`: average charging power in the timeslot.
    #     The `PowerTimeslot` is the `PowerNominal` in all time slots,
    #     except when sessions finish charging in the middle of a time slot.
    #   - `EnergyCharged`: energy already charged before this time slot.
    #   - `MinEnergyToCharge`: minimum energy that must be charged to leave at
    #       least at the arrival level (what a discharge took).
    #   - `PossibleEnergyRest`: energy that can be charged at nominal power
    #       during the rest of connection hours (excluding this time slot).
    idx_timeslot <- sessions_expanded$Timeslot == timeslot
    if (!any(idx_timeslot)) {
      behind_plan <- behind_plan + setpoint_planned
      next
    }
    sessions_timeslot <- sessions_expanded[idx_timeslot, ]

    sessions_timeslot <- sessions_timeslot %>%
      mutate(
        # Above its target (headroom) a session has nothing left to charge
        PowerTimeslot = pmax(
          pmin(.data$EnergyToCharge / (resolution / 60), .data$PowerNominal),
          0
        ),
        EnergyCharged = .data$EnergyRequired - .data$EnergyToCharge,
        MinEnergyToCharge = pmax(-.data$EnergyCharged, 0),
        ChargingPowerMin = pmin(.data$PowerNominal, charging_power_min),
        PossibleEnergyRest = .data$PowerNominal *
          pmax(.data$ConnectionHoursLeft - resolution / 60, 0)
      )

    # Flexibility definition for V2G ---------------------------
    # The minimum power that can be charged in this time slot is
    # lower than the nominal power. The minimum power is defined by:
    #  - The minimum energy that must be charged in the time slot, defined by
    #      - The energy that must be charged to reach the minimum energy at departure
    #      - The minimum State-of-Charge (`soc_min`) allowed
    #      - The energy that can be charged at nominal power the rest of connection hours

    # `MinPowerTimeslot` keeps the minimum energy (`MinEnergyToCharge`), and
    # `FullPowerTimeslot` the full one (`EnergyToCharge`): down to it the
    # session only postpones its charge or discharges what it can still charge
    # back, so it still leaves at its full target.
    min_power_timeslot <- function(energy_to_charge) {
      min_energy <- pmax(
        # Can be negative (discharging)
        # Difference between energy to reach the target and possible
        # energy that can be charged the rest of connection.
        # If it is negative, it means that we have time to charge later
        # so now we can discharge.
        energy_to_charge - sessions_timeslot$PossibleEnergyRest,
        # Difference between energy to reach min SOC and
        # energy in battery
        # If it is negative, it means that we are above min SOC
        # so now we can discharge
        sessions_timeslot$BatteryCapacity * soc_min -
          sessions_timeslot$EnergyInBattery
      )
      # Both slacks are battery-side: a discharge of `d` kWh to the grid
      # drains `d / DischargeEff` from the battery and adds as much to the
      # energy to charge, so the session can discharge only
      # `slack * DischargeEff` to the grid without missing its deadline or
      # going below its SoC floor.
      min_energy <- ifelse(
        min_energy < 0,
        min_energy * sessions_timeslot$DischargeEff,
        min_energy
      )
      min_power <- pmax(
        # Can be negative (discharging)
        min_energy / (resolution / 60),
        -sessions_timeslot$PowerNominal # Maximum discharging power
      )
      ifelse(
        sessions_timeslot$ChargingPowerMin > 0 & min_power > 0,
        pmax(min_power, sessions_timeslot$ChargingPowerMin), # Charging
        min_power # Discharging or no min power defined
      )
    }
    sessions_timeslot$MinPowerTimeslot <- min_power_timeslot(
      sessions_timeslot$MinEnergyToCharge
    )
    sessions_timeslot$FullPowerTimeslot <- pmin(
      pmax(
        min_power_timeslot(sessions_timeslot$EnergyToCharge),
        sessions_timeslot$MinPowerTimeslot
      ),
      sessions_timeslot$PowerTimeslot
    )

    sessions_timeslot <- sessions_timeslot %>%
      mutate(
        MaxPowerReduction = .data$PowerTimeslot - .data$MinPowerTimeslot,
        Flexible = ifelse(
          # Added error tolerance
          .data$MaxPowerReduction > 0.1,
          TRUE,
          FALSE
        )
      )

    # Flexibility exploitation ------------------------------------------------

    # Set `Exploited` to `FALSE` by default
    sessions_timeslot$Exploited <- FALSE

    # Power demand in this time slot
    sessions_timeslot_power <- sum(sessions_timeslot$PowerTimeslot)

    # Setpoint of power for this time slot
    setpoint_power_timeslot <- setpoint$setpoint[
      setpoint$datetime == timeslot
    ]
    if (setpoint_power_timeslot > 0) {
      setpoint_power_timeslot <- setpoint_power_timeslot * (1 + power_th)
    } else {
      setpoint_power_timeslot <- setpoint_power_timeslot * (1 - power_th)
    }

    # Flexibility requirement
    flex_req <- round(
      sessions_timeslot_power - setpoint_power_timeslot,
      2
    )

    # If demand should be reduced
    if (flex_req > 0) {
      if (include_log) {
        log_message <- c(
          paste("\u2139 Flexibility requirement of", flex_req, "kW"),
          paste("\u2139", nrow(sessions_timeslot), "connected vehicles")
        )

        # message(log_message)
        log <- c(
          log,
          log_message
        )
      }

      # Power flexibility (V2G) ----------------------------------------------------------------

      if (any(sessions_timeslot$Flexible)) {
        # All `Flexible` sessions are `Exploited` with "V2G"
        sessions_timeslot$Exploited[sessions_timeslot$Flexible] <- TRUE

        # The setpoint is met in stages, each in proportion to what the
        # `Flexible` sessions can give in it, and the next one only for what
        # is left:
        #   1. postpone charge (down to 0, or to what the session must charge
        #      now to still reach its full target),
        #   2. curtail below the full target, down to the arrival level,
        #   3. discharge what the session can still charge back to its full
        #      target, and the headroom it holds above it,
        #   4. discharge below it, down to the arrival level.
        # Stages 2 and 4 give up energy (below the departure level), so they
        # go only as far as the import capacity needs (`power_cap`,
        # see smart_v2g_window()). Where the setpoint goes below `power_cap`,
        # the fleet plan discharges there to charge back later under the caps,
        # so stage 3 runs first for that part of the setpoint: a session is
        # never curtailed below its full target for a capacity another one's
        # discharge makes room for. Down to `power_cap` the order stands: a
        # session never discharges into another one that is still charging
        # when postponing or curtailing suffices, as a cap that binds may not
        # leave room to charge the discharge back.
        flex_idx <- sessions_timeslot$Flexible
        full_floor <- pmin(
          pmax(sessions_timeslot$FullPowerTimeslot, 0),
          sessions_timeslot$PowerTimeslot
        )
        min_floor <- pmin(pmax(sessions_timeslot$MinPowerTimeslot, 0), full_floor)
        levels <- list(
          sessions_timeslot$PowerTimeslot,
          full_floor,
          min_floor,
          pmin(sessions_timeslot$FullPowerTimeslot, full_floor),
          sessions_timeslot$MinPowerTimeslot
        )
        levels[[5]] <- pmin(levels[[5]], levels[[3]], levels[[4]])
        # Without a `power_cap` (a setpoint given directly), as far as the
        # setpoint asks
        power_cap <- if ("power_cap" %in% names(setpoint)) {
          setpoint$power_cap[setpoint$datetime == timeslot]
        } else {
          -Inf
        }
        power <- levels[[1]]
        req <- flex_req
        # The levels in stage order: postpone, the discharge charged back for
        # the part of the setpoint below `power_cap`, curtail, the rest of the
        # discharge charged back, discharge below the full target
        stages <- c(2, 4, 3, 4, 5)
        for (i in seq_along(stages)) {
          k <- stages[i]
          stage_req <- req
          if (i == 2) {
            stage_req <- min(
              req,
              round(power_cap - setpoint_power_timeslot, 2)
            )
          }
          if (k %in% c(3, 5)) {
            # Below the full target only down to the import capacity
            stage_req <- min(req, round(sum(power) - power_cap, 2))
          }
          # The reduction from the current power to this stage's level
          reduction <- pmax(power - levels[[k]], 0)[flex_idx]
          if (stage_req <= 0 || sum(reduction) <= 0) {
            next
          }
          factor <- min(stage_req / sum(reduction), 1)
          # A stage given in full lands exactly on its level (no rounding
          # residue, which would split the session into more segments)
          if (factor > 1 - 1e-9) {
            factor <- 1
          }
          power[flex_idx] <- if (factor == 1) {
            pmin(power, levels[[k]])[flex_idx]
          } else {
            power[flex_idx] - reduction * factor
          }
          req <- req - factor * sum(reduction)
        }
        # Rounded so that no floating-point residue (which differs between
        # platforms) splits a session into more segments
        sessions_timeslot$Power[flex_idx] <- round(power[flex_idx], 8)

        # Clamp target power to respect `charging_power_min`.
        # Only needed when `MinPowerTimeslot <= 0` (discharging allowed),
        # because the lower-bound constraint does not prevent small-magnitude
        # powers inside (-charging_power_min, +charging_power_min).
        # Allowed zones: [-PowerNominal, -charging_power_min], 0 and
        # [charging_power_min, PowerNominal].
        #  - A discharge inside (-min, 0) goes to 0 or down to -min, decided
        #    for the fleet: these sessions start at 0 and, most flexibility
        #    left first, discharge at the minimum one at a time while the slot
        #    is above the import capacity (`power_cap`, or the setpoint
        #    without one), or while the setpoint still asks for a whole
        #    minimum of discharge and the session can charge it back to its
        #    full target (`FullPowerTimeslot`). Only the SoC floor and the
        #    `soc_final_min` deadline (`MinPowerTimeslot`) bound a discharge
        #    for the capacity. Up to 1.19.2 every such discharge went to -min
        #    whenever the deadline allowed it: a "grid" setpoint of -0.1 kW
        #    discharged 4 kW all morning, which the import capacity had no
        #    room to charge back, and the session then broke the capacity to
        #    leave at `soc_final_min`.
        #  - A charge inside (0, min) goes to 0 or up to the minimum (or to
        #    `PowerTimeslot` when the session needs less than the minimum to
        #    finish, the tail of its charge), decided for the fleet: these
        #    sessions stop one at a time until the slot is at or below the
        #    setpoint, or at or below the import capacity (`power_cap`) where
        #    the setpoint is below it, and the rest go up. Up to 1.18.x they
        #    all went up, so a session reached 0 only where the setpoint asked
        #    for 0 or less.
        #    Down to the import capacity, not to the setpoint: a setpoint
        #    below `power_cap` spreads the fleet's energy over the connection
        #    (a "grid" setpoint of 2.4 kW over a night), and against a 4 kW
        #    minimum it sits below one session in every slot. Stopping down to
        #    it stopped every session in every slot, and they left at
        #    `soc_final_min` with energy the capacity had room for. A slot
        #    above the setpoint but within the capacity charges that energy
        #    sooner instead, the same way stages 3 and 5 give up energy only
        #    for the capacity. (Keeping the last session at the minimum
        #    instead would hold the slot above the setpoint by up to one
        #    minimum also where the capacity is what binds, and change the
        #    rule where the setpoint is given directly.) Without a
        #    `power_cap` (a setpoint given directly) it is the setpoint.
        #    They stop most flexibility left first (the most energy they could
        #    still charge at nominal power after this slot beyond what they
        #    need, `PossibleEnergyRest - EnergyToCharge`): the session that can
        #    best catch up later gives up the slot, and one that must charge
        #    now to leave at its full target is the last to stop.
        if (charging_power_min > 0) {
          idx_exploited <- sessions_timeslot$Exploited

          idx_neg <- idx_exploited &
            sessions_timeslot$MinPowerTimeslot <= 0 &
            sessions_timeslot$Power < 0 &
            sessions_timeslot$Power > -sessions_timeslot$ChargingPowerMin
          if (any(idx_neg)) {
            sessions_timeslot$Power[idx_neg] <- 0
            slot_power <- sum(ifelse(
              idx_exploited,
              sessions_timeslot$Power,
              sessions_timeslot$PowerTimeslot
            ))
            neg <- which(
              idx_neg &
                sessions_timeslot$MinPowerTimeslot <=
                  -sessions_timeslot$ChargingPowerMin
            )
            neg <- neg[order(
              -(sessions_timeslot$PossibleEnergyRest[neg] -
                sessions_timeslot$EnergyToCharge[neg]),
              -sessions_timeslot$ConnectionHoursLeft[neg]
            )]
            cap_target <- if (is.finite(power_cap)) {
              power_cap
            } else {
              setpoint_power_timeslot
            }
            for (s in neg) {
              p_min <- sessions_timeslot$ChargingPowerMin[s]
              for_cap <- round(slot_power - cap_target, 2) > 0
              for_plan <- sessions_timeslot$FullPowerTimeslot[s] <= -p_min &&
                round(slot_power - p_min - setpoint_power_timeslot, 2) >= 0
              if (for_cap || for_plan) {
                sessions_timeslot$Power[s] <- -p_min
                slot_power <- slot_power - p_min
              }
            }
          }

          idx_pos <- idx_exploited &
            sessions_timeslot$MinPowerTimeslot <= 0 &
            sessions_timeslot$Power > 0 &
            sessions_timeslot$Power < sessions_timeslot$ChargingPowerMin
          if (any(idx_pos)) {
            sessions_timeslot$Power[idx_pos] <- pmin(
              sessions_timeslot$ChargingPowerMin[idx_pos],
              sessions_timeslot$PowerTimeslot[idx_pos]
            )
            # The slot's total with the sessions not exploited at
            # `PowerTimeslot` (their `Power` is set below)
            slot_power <- sum(ifelse(
              idx_exploited,
              sessions_timeslot$Power,
              sessions_timeslot$PowerTimeslot
            ))
            pos <- which(idx_pos)
            pos <- pos[order(
              -(sessions_timeslot$PossibleEnergyRest[pos] -
                sessions_timeslot$EnergyToCharge[pos]),
              -sessions_timeslot$ConnectionHoursLeft[pos]
            )]
            stop_target <- max(setpoint_power_timeslot, power_cap)
            for (s in pos) {
              if (round(slot_power - stop_target, 2) <= 0) break
              slot_power <- slot_power - sessions_timeslot$Power[s]
              sessions_timeslot$Power[s] <- 0
            }
          }
        }

        # Update flexibility requirement
        flex_provided <- round(
          sum(
            sessions_timeslot$PowerTimeslot[sessions_timeslot$Exploited] -
              sessions_timeslot$Power[sessions_timeslot$Exploited]
          ),
          2
        )
        flex_req <- round(flex_req - flex_provided, 2)
      } else {
        flex_provided <- 0
      }

      # Update the charging power of sessions that are NOT curtailed
      sessions_timeslot$Power[!sessions_timeslot$Exploited] <-
        sessions_timeslot$PowerTimeslot[!sessions_timeslot$Exploited]

      if (include_log) {
        if (flex_req > 0) {
          log_message <- paste0(
            "\u2716 Not enough flexibility available (",
            flex_provided,
            " kW)"
          )
          log <- c(
            log,
            log_message
          )
        }
      }
    } else {
      # No flexibility required: charge all sessions, and into their
      # headroom where the setpoint asks for more
      sessions_timeslot$Power <- v2g_charge_headroom(
        sessions_timeslot,
        min(
          -flex_req,
          behind_plan + setpoint_planned - sessions_timeslot_power
        ),
        resolution,
        charging_power_min
      )
      sessions_timeslot$Exploited <- sessions_timeslot$Power >
        sessions_timeslot$PowerTimeslot
    }
    behind_plan <- behind_plan + setpoint_planned -
      sum(sessions_timeslot$Power)

    # Set `Exploited` to `NA` if sessions are not `Flexible`
    sessions_timeslot$Exploited[!sessions_timeslot$Flexible] <- NA

    # Update data set ----------------------------------------------------------------

    # For every session update in `sessions_expanded` table
    #   1. The charging power during THIS TIME SLOT (session id == `ID`)
    #       If energy left is less than the energy that can be charged in this
    #       time slot, then only charge the energy left, so the AVERAGE charging
    #       power will be calculated with the energy left (lower than nominal power)
    #   2. The energy left and the available flexibility for the FOLLOWING time
    #       slots of THIS SESSION (session id == `Session`)
    for (s in seq_len(nrow(sessions_timeslot))) {
      # Update `Power`
      sessions_expanded$Power[
        sessions_expanded$ID == sessions_timeslot$ID[s]
      ] <- sessions_timeslot$Power[s]
      # Update `Flexible`
      sessions_expanded$Flexible[
        sessions_expanded$ID == sessions_timeslot$ID[s]
      ] <- sessions_timeslot$Flexible[s]
      # Update `Exploited`
      sessions_expanded$Exploited[
        sessions_expanded$ID == sessions_timeslot$ID[s]
      ] <- sessions_timeslot$Exploited[s]

      # If there are more time slots afterwards, update `EnergyToCharge`
      session_after_idx <- (sessions_expanded$Session ==
        sessions_timeslot$Session[s]) &
        (sessions_expanded$ID > sessions_timeslot$ID[s])

      if (length(session_after_idx) > 0) {
        session_energy <- sessions_timeslot$Power[s] * resolution / 60
        if (session_energy < 0) {
          # Account for discharge losses: more energy must be recharged later.
          session_energy <- session_energy / sessions_timeslot$DischargeEff[s]
        }

        # Update `EnergyToCharge`
        # We assume that the session is charging the whole timeslot, so:
        # `ChargingHours = resolution/60`
        session_energy_to_charge <- sessions_timeslot$EnergyToCharge[s] -
          session_energy
        sessions_expanded$EnergyToCharge[
          session_after_idx
        ] <- session_energy_to_charge

        # Update `EnergyInBattery`
        session_energy_in <- sessions_timeslot$EnergyInBattery[s] +
          session_energy
        sessions_expanded$EnergyInBattery[
          session_after_idx
        ] <- session_energy_in
      } else {
        session_energy_to_charge <- 0
        session_energy_in <- 0
      }
    }

    # Log message ----------------------------------------------------------------
    if (include_log) {
      exploited_sessions <- sessions_timeslot %>% filter(.data$Exploited)

      for (s in seq_len(nrow(exploited_sessions))) {
        power_reduction <- round(
          exploited_sessions$PowerTimeslot[s] - exploited_sessions$Power[s],
          2
        )
        if (power_reduction > 0) {
          pct_power_reduction <- round(
            power_reduction / exploited_sessions$PowerTimeslot[s] * 100,
            1
          )
          log_message <- paste0(
            "| \u2714 Session ",
            exploited_sessions$Session[s],
            " provides ",
            power_reduction,
            " kW of flexibility (",
            pct_power_reduction,
            "% power reduction)"
          )
        } else {
          log_message <- NULL
        }

        log <- c(
          log,
          log_message
        )
      }
    }
  }

  if (show_progress) {
    cli::cli_progress_step("Cleaning data set")
  }

  # Update the sessions data set with all variables from the original data set
  sessions_segmented <- sessions_expanded %>%
    select(any_of(c(
      evsim::sessions_feature_names,
      "Timeslot",
      "EnergyToCharge",
      "ConnectionHoursLeft",
      "Flexible",
      "Exploited"
    ))) %>%
    dplyr::mutate(
      ConnectionStartDateTime = .data$Timeslot,
      # Elapsed time: a clock-time period lands in the spring-forward gap (NA)
      ConnectionEndDateTime = .data$Timeslot + lubridate::dminutes(resolution),
      ChargingStartDateTime = .data$Timeslot,
      ChargingEndDateTime = .data$Timeslot + lubridate::dminutes(resolution),
      ConnectionHours = resolution / 60,
      ChargingHours = ifelse(.data$Power != 0, resolution / 60, 0),
      Energy = .data$Power * (.data$ConnectionHours)
    ) %>%
    summarise_by_segment() %>%
    mutate_if(is.numeric, round, 2)

  sessions_sch_flex <- sessions_sch %>%
    select("Session", !any_of(names(sessions_segmented))) %>%
    left_join(sessions_segmented, by = "Session") %>%
    select(
      any_of(setdiff(names(sessions_sch), "EnergyHeadroom")),
      "Flexible",
      "Exploited",
      "EnergyToCharge",
      "ConnectionHoursLeft"
    )

  list(
    sessions = sessions_sch_flex,
    log = log
  )
}


#' Charge V2G sessions into their headroom
#'
#' Where the setpoint asks the sessions of a slot for `extra` kW more than
#' they charge towards their energy (`PowerTimeslot`), they charge it into
#' their headroom, each in proportion to the room it has: up to its nominal
#' power, and up to `EnergyCeiling` in its battery. Under a
#' `charging_power_min`, a session that would start charging below it waits.
#'
#' @param sessions_timeslot tibble, the sessions of the slot (see
#'   `schedule_sessions_v2g()`)
#' @param extra numeric, kW the setpoint asks for on top (none at or below 0)
#' @param resolution numeric, slot length in minutes
#' @param charging_power_min numeric, minimum power in kW
#'
#' @return numeric vector, the power of each session in the slot
#' @keywords internal
#'
v2g_charge_headroom <- function(
  sessions_timeslot,
  extra,
  resolution,
  charging_power_min
) {
  power <- sessions_timeslot$PowerTimeslot
  room <- pmax(
    pmin(
      sessions_timeslot$PowerNominal,
      (sessions_timeslot$EnergyCeiling - sessions_timeslot$EnergyInBattery) /
        (resolution / 60)
    ) -
      power,
    0
  )
  room[room < 0.01] <- 0
  if (extra < 0.01 || sum(room) == 0) {
    return(power)
  }
  added <- room * min(extra / sum(room), 1)
  waits <- power == 0 & added < sessions_timeslot$ChargingPowerMin &
    charging_power_min > 0
  added[waits] <- 0
  round(power + added, 8)
}


#' Validate the SoC floor of the V2G sessions
#'
#' @param soc_min numeric, a single value with `0 <= soc_min < full`.
#' @param full numeric, a full battery: 1 for a fraction (the internal
#'   functions), 100 for % ([smart_v2g()]).
#'
#' @return `TRUE`, invisibly. Stops with a clear message otherwise.
#' @keywords internal
#'
check_soc_min <- function(soc_min, full = 1) {
  if (
    !is.numeric(soc_min) ||
      length(soc_min) != 1 ||
      !is.finite(soc_min) ||
      soc_min < 0 ||
      soc_min >= full
  ) {
    stop(
      "Error: `soc_min` must be a single number with 0 <= soc_min < ", full
    )
  }
  invisible(TRUE)
}


#' Validate the SoC ceiling of the V2G sessions
#'
#' @param soc_max numeric, a single value with `soc_min < soc_max <= full`.
#' @param soc_min numeric, the SoC floor.
#' @inheritParams check_soc_min
#'
#' @return `TRUE`, invisibly. Stops with a clear message otherwise.
#' @keywords internal
#'
check_soc_max <- function(soc_max, soc_min, full = 1) {
  if (
    !is.numeric(soc_max) ||
      length(soc_max) != 1 ||
      !is.finite(soc_max) ||
      soc_max <= soc_min ||
      soc_max > full
  ) {
    stop(
      "Error: `soc_max` must be a single number with soc_min < soc_max <= ",
      full
    )
  }
  invisible(TRUE)
}


#' Validate the cycle cost of the V2G batteries
#'
#' @param cycle_cost numeric, a single value `>= 0`.
#'
#' @return `TRUE`, invisibly. Stops with a clear message otherwise.
#' @keywords internal
#'
check_cycle_cost <- function(cycle_cost) {
  if (
    !is.numeric(cycle_cost) ||
      length(cycle_cost) != 1 ||
      !is.finite(cycle_cost) ||
      cycle_cost < 0
  ) {
    stop("Error: `cycle_cost` must be a single number >= 0")
  }
  invisible(TRUE)
}


#' Set and validate the arrival State-of-Charge of the V2G sessions
#'
#' Adds `StateOfCharge` at half a battery when the column is absent, and
#' checks that every value is within `0 <= StateOfCharge < full` (a full
#' battery has no energy to charge, so it gives no battery size). When
#' `sessions` has a `BatteryCapacity` column, it also checks that every value
#' is a positive finite number (kWh).
#'
#' @param sessions tibble of sessions
#' @inheritParams check_soc_min
#'
#' @return `sessions` with a `StateOfCharge` column
#' @keywords internal
#'
set_state_of_charge <- function(sessions, full = 1) {
  if (!("StateOfCharge" %in% names(sessions))) {
    sessions$StateOfCharge <- rep(0.5 * full, nrow(sessions))
  }
  soc <- sessions$StateOfCharge
  if (!is.numeric(soc) || any(!is.finite(soc)) || any(soc < 0 | soc >= full)) {
    stop(
      "Error: `StateOfCharge` in `sessions` must be within 0 <= StateOfCharge < ",
      full,
      if (full == 100) " (%)" else " (fraction)"
    )
  }
  if ("BatteryCapacity" %in% names(sessions)) {
    check_battery_capacity(sessions)
  }
  sessions
}


#' Validate the `BatteryCapacity` column of the V2G sessions
#'
#' @param sessions tibble of sessions with a `BatteryCapacity` column
#'
#' @return `TRUE`, invisibly. Stops naming the sessions whose capacity is not
#'   a positive finite number.
#' @keywords internal
#'
check_battery_capacity <- function(sessions) {
  capacity <- sessions$BatteryCapacity
  if (!is.numeric(capacity)) {
    stop("Error: `BatteryCapacity` in `sessions` must be numeric (kWh)")
  }
  bad <- !is.finite(capacity) | capacity <= 0
  if (any(bad)) {
    stop(
      "Error: `BatteryCapacity` in `sessions` must be a positive finite number (kWh). Sessions: ",
      paste(unique(sessions$Session[bad]), collapse = ", ")
    )
  }
  invisible(TRUE)
}


#' Validate the minimum final SoC of the V2G sessions
#'
#' @param soc_final_min numeric, a single value with `soc_min <= soc_final_min
#'   <= soc_max`.
#' @param soc_min,soc_max numeric, the SoC floor and ceiling.
#'
#' @return `TRUE`, invisibly. Stops with a clear message otherwise.
#' @keywords internal
#'
check_soc_final_min <- function(soc_final_min, soc_min, soc_max) {
  if (
    !is.numeric(soc_final_min) ||
      length(soc_final_min) != 1 ||
      !is.finite(soc_final_min) ||
      soc_final_min < soc_min ||
      soc_final_min > soc_max
  ) {
    stop(
      "Error: `soc_final_min` must be a single number with soc_min (",
      soc_min, ") <= soc_final_min <= soc_max (", soc_max, ")"
    )
  }
  invisible(TRUE)
}


#' Set the arrival State-of-Charge of the V2G sessions from `soc_final_min`
#'
#' A session's `Energy` is what it charges to reach `soc_final_min`: with a
#' `BatteryCapacity` column and no `StateOfCharge` column, each session arrives
#' at `soc_final_min - 100 * Energy / BatteryCapacity`, all in %. A session
#' whose energy does not fit below `soc_final_min` (it would arrive below 0) is
#' an error.
#'
#' @param sessions tibble of sessions
#' @param soc_final_min numeric, the departure level in %
#'
#' @return `sessions`, with a `StateOfCharge` column when it has a
#'   `BatteryCapacity` column and no `StateOfCharge` column
#' @keywords internal
#'
set_v2g_arrival <- function(sessions, soc_final_min) {
  if (
    !("BatteryCapacity" %in% names(sessions)) ||
      "StateOfCharge" %in% names(sessions)
  ) {
    return(sessions)
  }
  check_battery_capacity(sessions)
  soc <- soc_final_min - 100 * sessions$Energy / sessions$BatteryCapacity
  too_big <- soc < -1e-9
  if (any(too_big)) {
    stop(
      "Error: the `Energy` of some sessions does not fit below ",
      "`soc_final_min` (`Energy > soc_final_min / 100 * BatteryCapacity`, ",
      "arriving below 0 %). Sessions: ",
      paste(unique(sessions$Session[too_big]), collapse = ", ")
    )
  }
  sessions$StateOfCharge <- pmax(soc, 0)
  sessions
}


#' Headroom of each V2G session
#'
#' What a session may hold above the level its `Energy` takes it to:
#' `soc_max - soc_final_min` of its battery, never above `soc_max`. It charges
#' into it only where its objective gains, and never owes it back.
#'
#' @param sessions tibble of sessions, with `StateOfCharge` (fraction)
#' @param soc_max,soc_final_min numeric, the SoC ceiling and the departure
#'   level (fractions)
#'
#' @return numeric vector, kWh per session (battery-side), at or above 0
#' @keywords internal
#'
v2g_headroom <- function(sessions, soc_max, soc_final_min) {
  capacity <- v2g_battery_capacity(
    sessions$Energy,
    sessions$StateOfCharge,
    sessions[["BatteryCapacity"]]
  )
  departure <- sessions$StateOfCharge * capacity + sessions$Energy
  pmax(
    pmin((soc_max - soc_final_min) * capacity, soc_max * capacity - departure),
    0
  )
}


#' Cumulative headroom of the V2G sessions arrived by each slot
#'
#' @param sessions tibble of sessions
#' @param headroom numeric vector, kWh per session (see `v2g_headroom()`)
#' @param dttm_seq datetime vector of the window
#'
#' @return numeric vector of `length(dttm_seq)`, in the units of the setpoint
#'   (kW per slot, i.e. kWh divided by the slot length in hours)
#' @keywords internal
#'
v2g_headroom_cumsum <- function(sessions, headroom, dttm_seq) {
  n_slots <- length(dttm_seq)
  arrived <- rep(0, n_slots)
  slot_hours <- timefully::get_time_resolution(dttm_seq, units = "mins") / 60
  arrival_idx <- pmax(
    findInterval(
      as.numeric(sessions$ConnectionStartDateTime),
      as.numeric(dttm_seq)
    ),
    1
  )
  for (i in which(headroom > 0 & arrival_idx <= n_slots)) {
    arrived[arrival_idx[i]] <- arrived[arrival_idx[i]] +
      headroom[i] / slot_hours
  }
  cumsum(arrived)
}


#' Check that every V2G session fits in its battery
#'
#' With a `BatteryCapacity` column, a session can charge at most what its
#' battery holds above its arrival SoC: `Energy <= BatteryCapacity * (1 -
#' StateOfCharge)`. Run on the sessions as given to `smart_v2g()`, before
#' `evsim::adapt_charging_features()` rounds their energy.
#'
#' @param sessions tibble of sessions, with `StateOfCharge` (see
#'   `set_state_of_charge()`)
#' @param tol numeric, tolerance in kWh
#'
#' @return `TRUE`, invisibly. Stops naming the sessions that do not fit.
#' @keywords internal
#'
check_v2g_battery_fit <- function(sessions, tol = 1e-9) {
  if (!("BatteryCapacity" %in% names(sessions))) {
    return(invisible(TRUE))
  }
  room <- sessions$BatteryCapacity * (1 - sessions$StateOfCharge)
  too_big <- sessions$Energy > room + tol
  if (any(too_big)) {
    stop(
      "Error: the `Energy` of some sessions does not fit in their battery ",
      "(`Energy > BatteryCapacity * (100 - StateOfCharge) / 100`). Sessions: ",
      paste(unique(sessions$Session[too_big]), collapse = ", ")
    )
  }
  invisible(TRUE)
}


#' Cap the departure level of the V2G sessions at `soc_max`
#'
#' `soc_min` and `soc_max` are always the limits of the battery: a session
#' whose departure level, `StateOfCharge + Energy / BatteryCapacity`, would be
#' above `soc_max` charges only up to it, `(soc_max - StateOfCharge) *
#' BatteryCapacity`. A session without `BatteryCapacity` leaves full, so with
#' `soc_max < 1` it is capped too; its battery is then kept as the derived
#' one, `Energy / (1 - StateOfCharge)`, in the `BatteryCapacity` column. A
#' session arriving at or above `soc_max` has nothing to charge: an error.
#'
#' @param sessions tibble of sessions, with `StateOfCharge` (see
#'   `set_state_of_charge()`)
#' @param soc_max numeric, the SoC ceiling
#'
#' @return `sessions`, with `Energy` capped
#' @keywords internal
#'
cap_v2g_departure <- function(sessions, soc_max) {
  above <- sessions$StateOfCharge >= soc_max
  if (any(above)) {
    stop(
      "Error: some sessions arrive at or above `soc_max`, with nothing to charge. Sessions: ",
      paste(unique(sessions$Session[above]), collapse = ", ")
    )
  }
  capacity <- v2g_battery_capacity(
    sessions$Energy,
    sessions$StateOfCharge,
    sessions[["BatteryCapacity"]]
  )
  room <- (soc_max - sessions$StateOfCharge) * capacity
  capped <- sessions$Energy > room + 1e-9
  if (!any(capped)) {
    return(sessions)
  }
  message(
    "\u2139 ", sum(capped), " V2G session(s) would leave above `soc_max`: ",
    "they charge only up to it. Sessions: ",
    paste(unique(sessions$Session[capped]), collapse = ", ")
  )
  sessions$BatteryCapacity <- capacity
  sessions$Energy[capped] <- room[capped]
  sessions
}


#' Battery capacity of a V2G session
#'
#' The session's own `BatteryCapacity` when it has one. Otherwise its energy
#' takes the battery from its arrival State-of-Charge to full: `Energy / (1 -
#' StateOfCharge)` (twice the energy at 50%).
#'
#' @param energy numeric, energy the session requires (kWh)
#' @param state_of_charge numeric, arrival State-of-Charge (fraction, < 1)
#' @param battery_capacity numeric or `NULL`, the sessions' `BatteryCapacity`
#'   column (kWh), `NULL` when the sessions have none
#'
#' @return numeric, battery capacity (kWh)
#' @keywords internal
#'
v2g_battery_capacity <- function(
  energy,
  state_of_charge,
  battery_capacity = NULL
) {
  if (!is.null(battery_capacity)) {
    return(battery_capacity)
  }
  energy / (1 - state_of_charge)
}


#' Discharge efficiency of a V2G fleet in each slot
#'
#' The setpoint plans each profile's responsive sessions as one fleet, while
#' each session has its own `Efficiency` `e` (see [smart_v2g()]). In the
#' grid-side units of the internals a discharge of one kWh to the grid drains
#' `1 / e^2` kWh of the session's battery, so the fleet's discharge efficiency
#' in a slot is the mean `e^2` of the sessions connected in it, weighted by
#' their `Energy`. Exact for a fleet of one efficiency; with several, the
#' setpoint's charge-back of a discharge is an estimate, and the scheduler,
#' which counts each session's own losses, charges back what each one lost. A
#' per-session model would need one discharge variable per session and slot
#' in the setpoint's linear programme, which plans the fleet's power alone.
#'
#' @param sessions tibble of the profile's responsive sessions
#' @param dttm_seq datetime vector of the window
#' @param discharge_eff numeric, the scalar `discharge_eff` of [smart_v2g()],
#'   returned as is when the sessions carry no `Efficiency` column
#'
#' @return numeric, `discharge_eff`, or a vector of `length(dttm_seq)` (1 in
#'   the slots with no session connected)
#' @keywords internal
#'
v2g_fleet_discharge_eff <- function(sessions, dttm_seq, discharge_eff = 1) {
  if (!("Efficiency" %in% names(sessions)) || nrow(sessions) == 0) {
    return(discharge_eff)
  }
  slots <- as.numeric(dttm_seq)
  connected <- outer(slots, as.numeric(sessions$ConnectionStartDateTime), ">=") &
    outer(slots, as.numeric(sessions$ConnectionEndDateTime), "<")
  weight <- connected * rep(sessions$Energy, each = length(slots))
  total <- rowSums(weight)
  ifelse(
    total > 0,
    as.numeric(weight %*% sessions$Efficiency^2) / pmax(total, 1e-12),
    1
  )
}

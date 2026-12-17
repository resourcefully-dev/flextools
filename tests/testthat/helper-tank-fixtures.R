# Fixtures follow the "flextools spec" of the FLEX+ thermal model plan
# (Phase 2). No PV unless a test says otherwise, so the COP-0 rule and the
# fallback are tested without surplus to absorb.

tank_data <- function(
  days = 1,
  resolution = 60,
  heat_demand = 1,
  cop = 3,
  flexible = 0.33,
  static = 0,
  production = 0,
  cheap_hours = 0:5
) {
  n <- days * 24 * 60 / resolution
  datetime <- as.POSIXct("2024-01-01", tz = "UTC") +
    resolution * 60 * (seq_len(n) - 1)
  tibble(
    datetime = datetime,
    production = rep_len(production, n),
    static = rep_len(static, n),
    heat_demand = rep_len(heat_demand, n),
    cop = rep_len(cop, n),
    flexible = rep_len(flexible, n),
    price_imported = ifelse(lubridate::hour(datetime) %in% cheap_hours, 0.1, 0.3),
    price_exported = 0
  )
}


# Evening peak: 6 kW of heat for 3 hours against a 1 kW compressor at COP 3
# (3 kW of heat) and a 3 kWh tank. The peak lacks 3 * 3 - 3 = 6 kWh of heat.
peak_data <- function(...) {
  heat_demand <- rep(1, 24)
  heat_demand[18:20] <- 6
  tank_data(heat_demand = heat_demand, ...)
}


# A FLEX+ space-heating tank on a sunny day without heat demand: 50 L between
# 25 and 35 degrees C (0.58 kWh), a 4 kW compressor, 15-minute slots. PV peaks
# at 5.5 kW at noon over a 14-hour day under a 0.5 kW household load, and the
# COP swings between 3 (at 22:00) and 6 (at 10:00). `heat_demand` is the
# day's heat demand in kWh, spread evenly.
small_tank_day <- function(heat_demand = 0) {
  datetime <- seq(
    as.POSIXct("2025-05-28 00:00", tz = "Europe/Amsterdam"),
    by = "15 min",
    length.out = 96
  )
  h <- (seq_len(96) - 1) / 4
  tibble(
    datetime = datetime,
    production = 5.5 * pmax(0, sin(pi * (h - 5) / 14)),
    static = 0.5,
    heat_demand = heat_demand / 24,
    cop = 4.5 - 1.5 * cos(2 * pi * (h - 22) / 24),
    flexible = 0,
    import_capacity = 17,
    export_capacity = 17,
    price_imported = 0.25,
    price_exported = 0.05
  )
}

small_tank_args <- list(
  Pc = 4,
  SOCmin = 0,
  SOCmax = 100,
  SOCini = 100,
  loss = 0.5,
  on_failure = "error"
)

# Runs whose windows OSQP solves, with their results pinned in
# `golden-tank-schedules.rds` from flextools 1.18.1, before the level was
# normalised, and again from 1.27.0, without the end-of-window target (and
# `small_day_3kwh` from 1.29.0, which leaves a tank without demand idle): the
# small-tank day with a larger tank or with demand, and the
# OSQP fixtures below (grid, combined and ramping objectives, hourly and
# 15-minute, with and without the soft floor and the backup heater).
tank_golden_cases <- function() {
  evening <- tank_data(static = c(rep(0.5, 17), rep(3, 4), rep(0.5, 3)))
  quarter <- tank_data(resolution = 15)
  cases <- list(
    small_day_3kwh = list(small_tank_day(), c(list("grid", Tcap = 3), small_tank_args)),
    small_day_demand = list(
      small_tank_day(heat_demand = 3),
      c(list("grid", Tcap = 0.58), small_tank_args)
    ),
    evening_grid_3 = list(evening, list("grid", Tcap = 3, Pc = 3, SOCini = 100)),
    evening_w05_3 = list(evening, list(0.5, Tcap = 3, Pc = 3, SOCini = 100)),
    evening_grid_30 = list(evening, list("grid", Tcap = 30, Pc = 1, SOCini = 0)),
    evening_w05_30 = list(evening, list(0.5, Tcap = 30, Pc = 1, SOCini = 0)),
    evening_ramp = list(evening, list("grid", Tcap = 3, Pc = 3, lambda = 0.5)),
    quarter_grid_loss = list(quarter, list("grid", Tcap = 3, Pc = 3, loss = 1)),
    quarter_w05_loss = list(quarter, list(0.5, Tcap = 3, Pc = 3, loss = 1)),
    peak_backup_grid = list(peak_data(), list("grid", Tcap = 3, Pc = 1, Pb = 3)),
    peak_backup_w05 = list(peak_data(), list(0.5, Tcap = 3, Pc = 1, Pb = 3)),
    peak_soft_grid = list(peak_data(), list("grid", Tcap = 3, Pc = 1)),
    peak_soft_w05 = list(peak_data(), list(0.5, Tcap = 3, Pc = 1)),
    peak_soft_backup_grid = list(peak_data(), list("grid", Tcap = 3, Pc = 1, Pb = 1))
  )
  cases
}

run_tank_case <- function(case) {
  suppressMessages(do.call(add_tank_optimization, c(list(case[[1]]), case[[2]])))
}


# Two winter days of a heat pump the size of a FLEX+ hospital's, 15-minute
# slots from 06:00: 1550 kW of heat at a COP of 2.2, then from 06:00 on the
# second day 1900 kW until 14:00 and 1000 kW at a COP of 2.8 after, next to
# a static load of 165 to 205 kW. `flexible` runs the compressor at its cap
# from the start of each hour until it has made the hour's heat.
hospital_tank_days <- function() {
  h <- rep(0:47, each = 4)
  heat_demand <- ifelse(h < 24, 1550, ifelse(h < 32, 1900, 1000))
  cop <- ifelse(h < 32, 2.2, 2.8)
  slot <- rep(0:3, 48)
  tibble(
    datetime = as.POSIXct("2025-01-04 06:00", tz = "Europe/Amsterdam") +
      900 * (seq_along(h) - 1),
    production = 0,
    static = 185 + 20 * sin(2 * pi * h / 24),
    heat_demand = heat_demand,
    cop = cop,
    flexible = round(pmin(pmax(4 * heat_demand / cop - 1000 * slot, 0), 1000), 2),
    import_capacity = 1553,
    export_capacity = 1553,
    price_imported = 0.25,
    price_exported = 0.05
  )
}

hospital_tank_args <- list(
  "grid",
  Tcap = 1312.1947222222223,
  Pc = 1000,
  Pb = 500,
  SOCmin = 0,
  SOCmax = 100,
  window_start_hour = 6,
  loss = 0.5,
  on_failure = "error"
)


# Runs with a gas backup, with their results pinned in
# `golden-tank-gas-1.28.1.rds` from flextools 1.28.1, before `gas_price`:
# the gas backup's tests below (the peak, the COP at 0, the import capacity,
# a PV surplus, the soft floor), on every objective and solver, a store that
# holds nothing, and two stores behind one compressor. The two stores differ
# (their demand, COP and size) and hold their floors, so the optimum does not
# depend on how a solver splits a tie between them; their gas runs where the
# hot-water store's COP is 0.
tank_gas_cases <- function() {
  cop0 <- tank_data(
    cop = replace(rep(3, 24), 11:15, 0),
    heat_demand = replace(rep(1, 24), 11:15, 3)
  )
  capped <- peak_data()
  capped$import_capacity <- replace(rep(1000, 24), 18:20, 0.5)
  capped_soft <- capped
  capped_soft$flexible <- 1
  surplus <- tank_data(
    production = replace(rep(0, 24), 10:16, 2),
    static = c(rep(0.5, 17), rep(3, 4), rep(0.5, 3)),
    heat_demand = replace(rep(1, 24), 18:20, 6)
  )
  two <- peak_data()
  two$heat_demand_dhw <- replace(rep(0.3, 24), c(8, 20), 4)
  two$cop_dhw <- replace(rep(2.5, 24), 20, 0)
  two$flexible_dhw <- 0.2
  two$heat_demand_space <- two$heat_demand
  two$cop_space <- two$cop
  two$flexible_space <- 0.5
  two <- dplyr::select(two, -heat_demand, -cop, -flexible)
  list(
    peak_grid = list(peak_data(), list("grid", Tcap = 3, Pc = 1, Pg = 3)),
    peak_cost = list(peak_data(), list("cost", Tcap = 3, Pc = 1, Pg = 3)),
    peak_w05 = list(peak_data(), list(0.5, Tcap = 3, Pc = 1, Pg = 3)),
    peak_w1 = list(peak_data(), list(1, Tcap = 3, Pc = 1, Pg = 3)),
    peak_ramp = list(peak_data(), list("cost", Tcap = 3, Pc = 1, Pg = 3, ramp = 0.002)),
    peak_lambda = list(peak_data(), list("cost", Tcap = 3, Pc = 1, Pg = 3, lambda = 0.1)),
    cop0_grid = list(cop0, list("grid", Tcap = 3, Pc = 3, SOCmin = 100 / 3, Pg = 3)),
    cop0_cost = list(cop0, list("cost", Tcap = 3, Pc = 3, SOCmin = 100 / 3, Pg = 3)),
    cop0_soft = list(cop0, list("cost", Tcap = 3, Pc = 3, SOCmin = 100 / 3, Pg = 2)),
    capped_cost = list(capped, list("cost", Tcap = 3, Pc = 1, Pg = 5)),
    capped_w05 = list(capped, list(0.5, Tcap = 3, Pc = 1, Pg = 5)),
    capped_soft = list(capped_soft, list("cost", Tcap = 3, Pc = 1, Pg = 5)),
    surplus_cost = list(surplus, list("cost", Tcap = 3, Pc = 1, Pg = 3)),
    surplus_w05 = list(surplus, list(0.5, Tcap = 3, Pc = 1, Pg = 3)),
    no_tank_cost = list(peak_data(), list("cost", Tcap = 0, Pc = 1, Pg = 5)),
    stores_cost = list(two, list(
      "cost", Tcap = c(2, 9), Pc = 1.5, Pg = c(3, NA), stores = c("dhw", "space")
    ))
  )
}


# A day without heat demand and without surplus, 15-minute slots: a static
# load of 30 kW with a morning and an evening peak, and a COP between 3 and 6.
# OSQP stalled on it behind a 20 kW heat pump with a partly full 3.5 kWh tank.
idle_stall_day <- function() {
  h <- (0:95) / 4
  tibble(
    datetime = as.POSIXct("2025-07-01", tz = "UTC") + 900 * (0:95),
    production = 0,
    static = 30 + 60 * exp(-(h - 19)^2 / 4) + 30 * exp(-(h - 8)^2 / 3),
    heat_demand = 0,
    cop = 4.5 - 1.5 * cos(2 * pi * (h - 16) / 24),
    flexible = 0,
    price_imported = 0.25,
    price_exported = 0.05
  )
}


# A space-heating store and a hot-water store behind one compressor, hourly:
# `space` and `dhw` scale each day's demand of the store (0: none that day).
# 2 kW of household load, with a PV surplus of up to 3 kW at noon.
two_store_days <- function(space, dhw) {
  days <- length(space)
  h <- rep(0:23, days)
  by_day <- function(x) rep(x, each = 24)
  d <- tank_data(days = days, static = 2, production = 5 * pmax(0, sin(pi * (h - 6) / 12)))
  d$heat_demand_space <- by_day(space) * ifelse(h %in% 6:22, 2, 1)
  d$cop_space <- 4
  d$flexible_space <- d$heat_demand_space / 4
  d$heat_demand_dhw <- by_day(dhw) * ifelse(h %in% c(7, 20), 3, 0.2)
  d$cop_dhw <- 2.5
  d$flexible_dhw <- d$heat_demand_dhw / 2.5
  dplyr::select(d, -heat_demand, -cop, -flexible)
}


# `tank_unmet_heat()` as it was in flextools 1.30.0, which counted the
# standing loss below the comfort floor as unmet heat, also without demand.
# Kept to compare with: never update it.
tank_unmet_heat_1_30 <- function(
  power,
  heat_demand,
  cop,
  init,
  k,
  dt,
  backup,
  Smin,
  tol = 0
) {
  n <- length(power)
  unmet <- numeric(n)
  # Heat given from below the floor and not counted yet: a gap within a
  # rounding step waits here, and the level climbing back takes it back, so a
  # rounding wiggle counts nothing while a slow drain (a standing loss of a
  # few Wh per slot) adds up
  pending <- 0
  s <- init
  for (t in seq_len(n)) {
    s_raw <- k * s + (cop[t] * power[t] + backup[t] - heat_demand[t]) * dt
    # Below the floor, and below the inlet temperature (not served at all).
    # The standing loss below the floor is heat the tank gives too.
    pending <- max(pending + min(Smin, s) - min(Smin, s_raw), 0)
    if (pending > tol) {
      # Down to 2 decimals, the rest carried, so the slots add up
      unmet[t] <- floor(pending / dt * 100 + 1e-9) / 100
      pending <- max(pending - unmet[t] * dt, 0)
    }
    s <- if (s_raw < -tol) 0 else s_raw
  }
  round(unmet, 2)
}

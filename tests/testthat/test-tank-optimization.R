library(dplyr)

# Unrounded level path, start of each slot plus the end of the last one. It
# stops at the inlet temperature (level 0).
tank_path <- function(P, d, init, loss = 0, resolution = 60, backup = 0) {
  dt <- resolution / 60
  tank_level_path(
    P,
    d$heat_demand,
    d$cop,
    init,
    (1 - loss / 100)^dt,
    dt,
    backup
  )
}

# delivered - (demand served + losses + change in level), the demand served
# being what the tank could give above the inlet temperature
tank_balance_gap <- function(P, d, init, loss = 0, resolution = 60, backup = 0) {
  dt <- resolution / 60
  k <- (1 - loss / 100)^dt
  path <- tank_path(P, d, init, loss, resolution, backup)
  n <- length(P)
  backup <- rep_len(backup, n)
  heat_in <- (d$cop * P + backup - d$heat_demand) * dt
  # Below 0 by more than rounding: demand the tank did not serve
  s_raw <- k * path[seq_len(n)] + heat_in
  tol <- 0.005 * max(d$cop, 1) * dt + 1e-9
  not_served <- sum(ifelse(s_raw < -tol, -s_raw, 0))
  delivered <- sum((d$cop * P + backup) * dt)
  served <- sum(d$heat_demand * dt) - not_served
  losses <- sum((1 - k) * path[seq_len(n)])
  delivered - (served + losses + (path[n + 1] - init))
}

net_cost <- function(P, d) {
  net <- d$static + P - d$production
  sum(d$price_imported * pmax(net, 0) - d$price_exported * pmax(-net, 0))
}

# Rounding the power to 2 decimals moves the level by at most half a
# rounding step of heat per slot: 0.005 * cop * dt.
rounding_tol <- 0.005 * 3 + 1e-9


test_that("one tank: heat and electricity add up and the level stays in the band", {
  d <- tank_data()
  P <- add_tank_optimization(d, "cost", Tcap = 3, Pc = 3, SOCini = 100)

  expect_type(P, "double")
  expect_length(P, nrow(d))
  # The window has no end target: the 3 kWh the tank starts with serve the
  # last hours of the demand, and the compressor makes the other 21 kWh
  expect_equal(sum(d$cop * P), 24 - 3, tolerance = 0.02)
  expect_equal(sum(P), 7, tolerance = 0.01)

  level <- tank_path(P, d, init = 3)
  expect_gte(min(level), 0 - rounding_tol)
  expect_lte(max(level), 3 + rounding_tol)
  expect_lte(level[25], rounding_tol)

  # The tank is full when the cheap hours end: the electricity sits in the
  # cheap hours as far as the capacity allows.
  expect_equal(level[7], 3, tolerance = rounding_tol)
  expect_equal(sum(P[7:24]), (18 - 3) / 3, tolerance = 0.01)

})

test_that("the optimised level never goes above the top of the band", {
  # A small lossy tank with a high COP, held at its top with no demand: the
  # loss asks for less than a rounding step of power per slot, and a 0.01 kW
  # step is 0.0175 kWh of heat at COP 7, so a rounding to the nearest step
  # overshoots the top. Without the loss, the demand does the same.
  for (loss in c(0, 1)) {
    d <- tank_data(
      days = 2,
      resolution = 15,
      heat_demand = if (loss > 0) 0 else 0.13,
      cop = 7,
      cheap_hours = c(0:5, 12:15)
    )
    P <- add_tank_optimization(
      d, "cost", Tcap = 2.33, Pc = 4, SOCmin = 50, SOCmax = 100, loss = loss
    )
    path <- tank_path(P, d, init = 2.33, loss = loss, resolution = 15)
    expect_lte(max(path), 2.33 + 1e-9)
    level <- get_tank_level(
      P, d$heat_demand, d$cop, init = 2.33, loss = loss, time_resolution = 15
    )
    expect_lte(max(level), 2.33)
  }
})

test_that("the compressor cap binds", {
  d <- tank_data()
  P1 <- add_tank_optimization(d, "cost", Tcap = 30, Pc = 1, SOCini = 0)
  P3 <- add_tank_optimization(d, "cost", Tcap = 30, Pc = 3, SOCini = 0)

  expect_lte(max(P1), 1)
  expect_gt(max(P3), 1)
  # With the larger cap the whole day's heat fits in the cheap hours
  expect_equal(sum(P3[1:6]), 8, tolerance = 0.01)
})

test_that("below its comfort floor the tank cools, and that heat is unmet", {
  # Day 2: 5 kW of heat for 3 hours against 3 kW from the compressor, 6 kWh
  # short. The tank holds 3 kWh above the inlet temperature (level 0), 2.4 of
  # them above the comfort floor.
  heat_demand <- rep(1, 72)
  heat_demand[24 + 9:11] <- 5
  d <- tank_data(days = 3, heat_demand = heat_demand, flexible = 0.33)
  expect_message(
    P <- add_tank_optimization(
      d,
      "cost",
      Tcap = 3,
      Pc = 1,
      SOCmin = 20,
      SOCini = 100
    ),
    "below its comfort floor"
  )

  expect_equal(attr(P, "backup_kw"), rep(0, 72))
  unmet <- attr(P, "unmet_heat_kw")
  expect_equal(unmet[-(25:48)], rep(0, 48))
  # Everything beyond the 2.4 kWh above the floor is unmet: the 0.6 kWh the
  # tank gives below it, and the 3 kWh it cannot give at all
  expect_equal(sum(unmet), 6 - 2.4, tolerance = 0.02)

  # The level goes below the floor, down to the inlet temperature and not
  # below, and the heat balance closes
  path <- tank_path(P, d, init = 3)
  expect_equal(min(path[25:49]), 0, tolerance = rounding_tol)
  expect_gte(min(path), 0)
  expect_equal(tank_balance_gap(P, d, init = 3), 0, tolerance = 1e-9)
  # Heat is unmet only in slots that end below the floor
  expect_true(all(path[which(unmet > 0) + 1] < 3 * 20 / 100))

  # A shorter peak (2 kWh short against 0.6 kWh above an 80 % floor) cools
  # the tank below its floor without emptying it: 1.4 kWh unmet
  d2 <- d
  d2$heat_demand[24 + 10:11] <- 1
  P2 <- suppressMessages(add_tank_optimization(
    d2, "cost", Tcap = 3, Pc = 1, SOCmin = 80, SOCini = 100
  ))
  expect_equal(sum(attr(P2, "unmet_heat_kw")), 1.4, tolerance = 0.02)
  path2 <- tank_path(P2, d2, init = 3)
  expect_lt(min(path2), 3 * 80 / 100 - 1)
  expect_gt(min(path2), 0)
})

test_that("a grid obligation the heat pump cannot meet is approached, not abandoned", {
  # An export capacity of -5 kW obliges the site to import 5 kW, and so the
  # heat pump to draw them, but the compressor draws at most 3 and the
  # backup heater 1, and the tank must hold the heat.
  d <- tank_data(days = 2, flexible = 5)
  d$export_capacity <- 1000
  d$export_capacity[25:48] <- -5
  expect_message(
    P <- add_tank_optimization(d, "cost", Tcap = 1000, Pc = 3, SOCini = 0, Pb = 1),
    "grid capacity not reachable"
  )
  expect_null(attr(P, "infeasible_windows"))
  # Compressor and backup heater run flat out, missing the obligation by 1 kW
  expect_equal(as.numeric(P[25:48]), rep(3, 24))
  expect_equal(attr(P, "backup_kw")[25:48], rep(1, 24))
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, 48))

  # With a small tank the heat has nowhere to go: the heat pump draws what
  # the tank can still hold, and the level stays in the band
  P_small <- suppressMessages(
    add_tank_optimization(d, "cost", Tcap = 30, Pc = 3, SOCini = 0, Pb = 1)
  )
  B <- attr(P_small, "backup_kw")
  path <- tank_path(P_small, d, init = 0, backup = B)
  expect_lte(max(path), 30 + rounding_tol)
  expect_equal(tank_balance_gap(P_small, d, init = 0, backup = B), 0, tolerance = 1e-9)
})

test_that("an import capacity is missed before heat is left unmet", {
  # A 1 kW import capacity on a 0.5 kW static load leaves the heat pump 0.5 kW,
  # 1.5 kW of heat against a 3 kW demand. The static schedule draws 1 kW, so
  # the capacity may be missed by 0.5 kW, which covers the demand exactly.
  d <- tank_data(heat_demand = 3, static = 0.5, flexible = 1)
  d$import_capacity <- 1
  P <- suppressMessages(
    add_tank_optimization(d, "cost", Tcap = 3, Pc = 3, SOCini = 0)
  )
  expect_lte(max(d$static + P), 1.5 + 0.01)
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))

  # With the static schedule within the capacity, there is nothing to miss
  d$flexible <- 0.5
  P2 <- suppressMessages(
    add_tank_optimization(d, "cost", Tcap = 3, Pc = 3, SOCini = 0)
  )
  expect_lte(max(d$static + P2), 1 + 0.01)
  expect_equal(sum(attr(P2, "unmet_heat_kw")), 24 * 1.5, tolerance = 0.05)
})

test_that("an evening draw is served from storage, not reheated in the dear hours", {
  # Two days of a hot-water tank: 6 kWh drawn at 20:00 and 21:00, cheap power
  # from 12:00 to 18:00 and dear from 20:00. The 8 kWh tank starts full. Up to
  # flextools 1.26.0 every window had to end full, so the compressor made the
  # draw back after it, at 0.5 EUR/kWh (2 EUR over the two days).
  h <- rep(0:23, 2)
  d <- tank_data(
    days = 2,
    heat_demand = ifelse(h %in% 20:21, 3, 0),
    flexible = 0,
    cheap_hours = integer(0)
  )
  d$price_imported <- ifelse(h %in% 12:17, 0.05, ifelse(h >= 20, 0.5, 0.25))
  P <- add_tank_optimization(d, "cost", Tcap = 8, Pc = 2, SOCini = 100)
  level <- tank_path(P, d, init = 8)
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, 48))
  # The compressor stays off in the dear hours
  expect_equal(as.numeric(P[h >= 20]), rep(0, sum(h >= 20)))
  # The first day's draw comes from the full tank, which ends the window
  # below `SOCini`; the second day makes up what it lacks in the cheap hours
  expect_equal(sum(P[1:24]), 0)
  expect_equal(level[25], 2, tolerance = rounding_tol)
  expect_equal(sum(P[25:48]), 4 / 3, tolerance = 0.01)
  expect_equal(sum(P[h %in% 12:17 & seq_along(h) > 24]), 4 / 3, tolerance = 0.01)
  expect_lt(level[49], 8)
  expect_lt(sum(d$price_imported * P), 0.1)
  expect_equal(tank_balance_gap(P, d, init = 8), 0, tolerance = 1e-9)
})

test_that("each window starts where the last one ended, and the heat balance closes", {
  # Three days of windows from 06:00 that optimise 18 hours each, with
  # uneven demand and prices that reward ending every window low
  h <- rep(0:23, 3)
  d <- tank_data(days = 3, heat_demand = 1 + sin(pi * h / 12)^2, flexible = 0.7)
  d$price_imported <- 0.2 + 0.2 * (h >= 17)
  real_window <- tank_solve_window
  starts <- numeric(0)
  local_mocked_bindings(tank_solve_window = function(...) {
    starts[length(starts) + 1] <<- list(...)$S0
    real_window(...)
  })
  P <- suppressMessages(add_tank_optimization(
    d, "cost", Tcap = 6, Pc = 3, SOCini = 100,
    window_start_hour = 6, flex_window_hours = 18
  ))
  level <- tank_path(P, d, init = 6)
  # One window every day from 06:00 (the leading one optimises nothing in
  # the run: its 18 hours end before it starts), each optimising up to 24:00
  window_start <- which(h == 6)
  expect_equal(starts, pmin(pmax(level[window_start], 0), 6), tolerance = 1e-9)
  # Heat in is the demand plus the level's change, over the whole run
  expect_equal(tank_balance_gap(P, d, init = 6), 0, tolerance = 1e-9)
  expect_equal(sum(d$cop * P) - sum(d$heat_demand), level[73] - 6, tolerance = 1e-9)
  # The optimised part of every window ends empty, below where it started
  window_end <- which(h == 23) + 1
  expect_true(all(level[window_end] <= rounding_tol))
  expect_true(all(level[window_end] < level[window_start] - 1))
})

test_that("a tank left empty at a window's end leaves a draw beyond the compressor unmet", {
  # The accepted side effect of the band alone: with its floor at the inlet
  # temperature, the first day's window ends empty, and the next window's
  # first hour draws 9 kWh against the 6 kWh the compressor makes in it. Up
  # to flextools 1.26.0 the tank ended the first day full and served it.
  d <- tank_data(days = 2, heat_demand = c(rep(1, 24), 9, rep(1, 23)), flexible = 0)
  P <- suppressMessages(
    add_tank_optimization(d, "cost", Tcap = 6, Pc = 2, SOCmin = 0, SOCini = 100)
  )
  level <- tank_path(P, d, init = 6)
  expect_lte(level[25], rounding_tol)
  U <- attr(P, "unmet_heat_kw")
  expect_equal(U[25], 3, tolerance = 0.02)
  expect_equal(sum(U), 3, tolerance = 0.02)
})

test_that("`SOCini = NULL` is `SOCmax`, and inputs out of range stop", {
  d <- tank_data()
  expect_equal(
    add_tank_optimization(d, "cost", Tcap = 3, Pc = 3),
    add_tank_optimization(d, "cost", Tcap = 3, Pc = 3, SOCini = 100)
  )
  expect_error(
    add_tank_optimization(d, Tcap = 3, Pc = 3, SOCmin = 50, SOCini = 20),
    "SOCini"
  )
  expect_error(add_tank_optimization(d, Tcap = -1, Pc = 3), "Tcap")
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = -1), "Pc")
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, SOCmax = 120), "SOCmax")
  expect_error(
    add_tank_optimization(d, Tcap = 3, Pc = 3, SOCmin = 60, SOCmax = 60),
    "SOCmin"
  )
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, loss = -1), "loss")
  expect_error(add_tank_optimization(d, "capacity", Tcap = 3, Pc = 3), "capacity")
  expect_error(add_tank_optimization(d, 1.5, Tcap = 3, Pc = 3), "opt_objective")
  expect_error(
    add_tank_optimization(select(d, -cop), Tcap = 3, Pc = 3),
    "cop"
  )
  expect_error(
    add_tank_optimization(mutate(d, heat_demand = -1), Tcap = 3, Pc = 3),
    "heat_demand"
  )
  expect_error(
    add_tank_optimization(mutate(d, flexible = NA_real_), Tcap = 3, Pc = 3),
    "flexible"
  )
})

test_that("15 minutes and hourly give the same daily totals", {
  hourly <- tank_data()
  quarter <- tank_data(resolution = 15)

  for (objective in list("grid", "cost", 0.5)) {
    for (loss in c(0, 1)) {
      P_h <- add_tank_optimization(hourly, objective, Tcap = 3, Pc = 3, loss = loss)
      P_q <- add_tank_optimization(quarter, objective, Tcap = 3, Pc = 3, loss = loss)

      # The loss is charged on the level at the start of each slot, so where
      # the level moves within an hour four quarters lose a little less than
      # one hour does: up to 0.03 kWh a day on this fixture with a loss, when
      # the tank drains through whole hours.
      tol <- if (loss > 0) 0.03 else 0.01
      expect_equal(sum(P_q * 0.25), sum(P_h), tolerance = tol / 3)
      expect_equal(
        sum(quarter$cop * P_q * 0.25),
        sum(hourly$cop * P_h),
        tolerance = tol
      )
    }
  }
})

test_that("`grid` and `cost` each win on their own objective", {
  static <- rep(0.5, 24)
  static[18:21] <- 3
  for (args in list(
    list(Tcap = 3, Pc = 3, SOCini = 100),
    list(Tcap = 30, Pc = 1, SOCini = 0)
  )) {
    d <- tank_data(static = static)
    P_grid <- do.call(add_tank_optimization, c(list(d, "grid"), args))
    P_cost <- do.call(add_tank_optimization, c(list(d, "cost"), args))
    P_mix <- do.call(add_tank_optimization, c(list(d, 0.5), args))

    expect_lte(sum((d$static + P_grid)^2), sum((d$static + P_cost)^2) + 0.05)
    expect_lte(net_cost(P_cost, d), net_cost(P_grid, d) + 0.005)
    expect_length(P_mix, 24)
    expect_gte(min(P_mix), 0)
  }
})

test_that("`get_tank_level()` closes the heat balance", {
  d <- tank_data()
  P <- add_tank_optimization(d, "cost", Tcap = 3, Pc = 3, loss = 1)
  expect_equal(tank_balance_gap(P, d, init = 3, loss = 1), 0, tolerance = 1e-9)

  level <- get_tank_level(P, d$heat_demand, d$cop, init = 3, loss = 1)
  expect_equal(level, round(tank_path(P, d, 3, loss = 1)[1:24], 2))
  expect_gte(min(level), 0 - 0.01 - rounding_tol)
  expect_lte(max(level), 3 + 0.01 + rounding_tol)

  # The solver's level: the rounded power stays within rounding of it
  P_window <- tank_solve_window(
    G = d$production,
    L = d$static,
    Q = d$heat_demand,
    cop = d$cop,
    PI = d$price_imported,
    PE = d$price_exported,
    import_capacity = Inf,
    export_capacity = Inf,
    S0 = 3,
    Smin = 0,
    Smax = 3,
    Pc = 3,
    k = 0.99,
    dt = 1,
    objective = "cost"
  )
  solver_level <- tank_path(P_window$power, d, 3, loss = 1)
  expect_lte(max(abs(tank_path(P, d, 3, loss = 1) - solver_level)), rounding_tol)

  # Fixture 3: the unmet heat closes the balance where the band cannot hold
  heat_demand <- rep(1, 72)
  heat_demand[24 + 9:11] <- 5
  d3 <- tank_data(days = 3, heat_demand = heat_demand)
  P3 <- suppressMessages(
    add_tank_optimization(d3, "cost", Tcap = 3, Pc = 1, SOCmin = 20, loss = 1)
  )
  unmet <- attr(P3, "unmet_heat_kw")
  expect_equal(
    tank_balance_gap(P3, d3, init = 3, loss = 1),
    0,
    tolerance = 1e-9
  )
  level3 <- get_tank_level(
    P3,
    d3$heat_demand,
    d3$cop,
    init = 3,
    loss = 1
  )
  expect_gte(min(level3), 0 - 0.01 - rounding_tol)
})

test_that("slots that run `flexible` leave heat unmet at the inlet temperature", {
  # Two windows 06:00-18:00; the slots from 18:00 to 06:00 run `flexible`,
  # which draws nothing, against a demand that empties the tank.
  d <- tank_data(days = 3, flexible = 0)[1:54, ]
  P <- suppressMessages(add_tank_optimization(
    d,
    "grid",
    Tcap = 10,
    Pc = 3,
    SOCmin = 20,
    window_start_hour = 6,
    flex_window_hours = 12
  ))

  expect_equal(as.numeric(P[43:54]), rep(0, 12))

  # The tank empties overnight, and once it reaches the inlet temperature the
  # demand the `flexible` schedule leaves uncovered is unmet
  U <- attr(P, "unmet_heat_kw")
  expect_gt(sum(U[19:30]), 0)
  expect_equal(U[31:42], rep(0, 12))

  level <- get_tank_level(P, d$heat_demand, d$cop, init = 10)
  expect_lt(min(level), 10 * 20 / 100)
  expect_gte(min(level), 0 - rounding_tol)
  expect_equal(
    tank_balance_gap(P, d, init = 10),
    0,
    tolerance = 1e-9
  )
})

test_that("slots that run `flexible` stop the compressor at the top of the band", {
  # The `flexible` schedule before 06:00 and overnight heats 9 kW into a 1 kW
  # demand
  d <- tank_data(days = 3, flexible = 3)[1:54, ]
  P <- add_tank_optimization(
    d,
    "grid",
    Tcap = 10,
    Pc = 3,
    window_start_hour = 6,
    flex_window_hours = 12
  )

  # The tank starts full: the thermostat holds it there with just the demand
  # (1/3 kW, in steps of 0.01 kW). The window leaves it low, so the evening's
  # `flexible` slots run at 3 kW until the tank is full, and then stop there
  expect_true(all(P[1:6] %in% c(0.33, 0.34)))
  expect_equal(P[[19]], 3)
  expect_true(any(P[19:30] < 3))
  expect_null(attr(P, "tank_clamp_kwh"))
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, 54))

  path <- tank_path(P, d, init = 10)
  expect_lte(max(path), 10 + rounding_tol)
  expect_equal(tank_balance_gap(P, d, init = 10), 0, tolerance = 1e-9)
})

test_that("the compressor does not run where the COP is 0, even with PV surplus", {
  cop <- rep(3, 24)
  cop[11:15] <- 0
  production <- rep(0, 24)
  production[10:16] <- 5
  d <- tank_data(cop = cop, production = production)
  P <- add_tank_optimization(d, "grid", Tcap = 6, Pc = 3)

  expect_equal(as.numeric(P[11:15]), rep(0, 5))
  expect_gt(max(P[c(10, 16)]), 0.34)
})

test_that("`get_tank_level()` follows the balance and validates its inputs", {
  expect_equal(
    get_tank_level(c(1, 0, 0), heat_demand = 1, cop = 3, init = 2),
    c(2, 4, 3)
  )
  # 2 %/hour keeps 0.98^0.25 of the level per 15-minute slot
  expect_equal(
    get_tank_level(rep(0, 5), 0, 3, init = 10, loss = 2, time_resolution = 15)[5],
    round(10 * 0.98, 2)
  )
  expect_error(get_tank_level(1, 1, 3, init = NA), "init")
  expect_error(get_tank_level(1, 1, 3, init = 0, loss = -1), "loss")
  expect_error(get_tank_level(c(1, 1), c(1, 1, 1), 3, init = 0), "heat_demand")
  # The backup heater adds heat one to one, and the level stops at the inlet
  # temperature
  expect_equal(
    get_tank_level(c(0, 0, 0), 1, 3, init = 1, backup = c(1, 0, 0)),
    c(1, 1, 0)
  )
  expect_error(get_tank_level(1, 1, 3, init = 0, backup = NA_real_), "backup")
})


# Backup heater ----------------------------------------------------------------

test_that("the backup heater stays off while the compressor suffices", {
  production <- rep(0, 24)
  production[10:16] <- 5 # PV surplus the backup heater could soak up
  d <- tank_data(production = production)
  for (objective in list("grid", "cost", 0.5)) {
    P0 <- add_tank_optimization(d, objective, Tcap = 3, Pc = 3)
    P <- add_tank_optimization(d, objective, Tcap = 3, Pc = 3, Pb = 2)
    expect_equal(attr(P, "backup_kw"), rep(0, 24))
    expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))
    expect_equal(sum(P), sum(P0), tolerance = 0.02)
  }
  # No backup heater: `Pb = 0` and `Pb = NULL` are the function without one
  expect_identical(
    add_tank_optimization(d, "cost", Tcap = 3, Pc = 3, Pb = 0),
    add_tank_optimization(d, "cost", Tcap = 3, Pc = 3)
  )
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Pb = -1), "Pb")
})

test_that("the backup heater covers what the compressor and the tank cannot", {
  d <- peak_data()
  for (objective in list("grid", "cost", 0.5)) {
    P <- add_tank_optimization(d, objective, Tcap = 3, Pc = 1, Pb = 3)
    B <- attr(P, "backup_kw")
    U <- attr(P, "unmet_heat_kw")

    expect_equal(U, rep(0, 24))
    expect_lte(max(B), 3)
    # The compressor runs flat out through the peak, and the backup heater
    # delivers only the heat it lacks, during the peak
    expect_equal(as.numeric(P[18:20]), rep(1, 3))
    expect_equal(sum(B), 6, tolerance = 0.02)
    expect_equal(B[-(18:20)], rep(0, 21))

    path <- tank_path(P, d, init = 3, backup = B)
    expect_gte(min(path), 0 - rounding_tol)
    expect_lte(max(path), 3 + rounding_tol)
    expect_equal(tank_balance_gap(P, d, init = 3, backup = B), 0, tolerance = 1e-9)
  }
})

test_that("heat is left unmet only beyond the compressor, the backup and the tank", {
  d <- peak_data()
  for (objective in list("grid", "cost", 0.5)) {
    for (Pb in list(NULL, 1)) {
      P <- suppressMessages(
        add_tank_optimization(d, objective, Tcap = 3, Pc = 1, Pb = Pb)
      )
      B <- attr(P, "backup_kw")
      U <- attr(P, "unmet_heat_kw")
      backup_heat <- if (is.null(Pb)) 0 else 3 * Pb

      # Everything the heat pump has runs through the peak (the compressor
      # makes up the rounding of the unmet heat, by up to a rounding step)
      expect_gte(min(P[18:20]), 0.99)
      expect_equal(sum(B[18:20]), backup_heat, tolerance = 0.02)
      expect_equal(sum(U), 6 - backup_heat, tolerance = 0.02)
      expect_equal(U[-(18:20)], rep(0, 21))

      path <- tank_path(P, d, init = 3, backup = B)
      expect_gte(min(path), 0 - rounding_tol)
      # Heat is unmet only where the tank ends the slot empty (floor 0)
      expect_equal(path[which(U > 0) + 1], rep(0, sum(U > 0)), tolerance = 0.02)
      expect_equal(
        tank_balance_gap(P, d, init = 3, backup = B),
        0,
        tolerance = 1e-9
      )
    }
  }
})

test_that("the backup heater makes up the rounding where the compressor is at its cap", {
  # The tank holds at the rounding room below its top (2.985 kWh), so the
  # peak (6 kW of heat against a 1 kW compressor at COP 3) needs exactly
  # 2.005 kW from the backup heater in each of its three slots, with the
  # compressor at its cap. Rounded on its own, each 2.005 goes to 2.00 or 2.01
  # on the last bits of the solution; all three down left the tank a whole
  # rounding step (0.015 kWh) short, reported as unmet heat.
  d <- peak_data()
  P <- c(rep(1 / 3, 17), rep(1, 3), rep(0.58208333333333, 4))
  for (noise in list(c(-1, -1, -1), c(1, 1, 1), c(-1, 1, -1), c(1, -1, 1))) {
    B <- c(rep(0, 17), 2.005 + noise * 1e-12, rep(0, 4))
    target <- tank_level_path(P, d$heat_demand, d$cop, 3, 1, 1, backup = B)[-1]
    rounded <- tank_round_power(
      target, d$heat_demand, d$cop, 3, 1, 1, Pc = 1,
      backup = B, Pb = 3, power = P, Smax = 3
    )
    expect_equal(rounded$power[18:20], rep(1, 3))
    path <- tank_level_path(
      rounded$power, d$heat_demand, d$cop, 3, 1, 1, backup = rounded$backup
    )[-1]
    # Within half a rounding step of heat: the compressor's at COP 3, 0.015
    # kWh, which the level brings into the peak (it was 0.03 kWh)
    expect_lte(max(abs(path[18:20] - target[18:20])), 0.005 * 3 + 1e-9)
    expect_equal(
      get_tank_unmet_heat(
        rounded$power, d$heat_demand, d$cop, init = 3, Tcap = 3, SOCmin = 0,
        backup = rounded$backup
      ),
      rep(0, 24)
    )
  }
})

test_that("the backup heater runs where the COP is 0, the compressor does not", {
  cop <- rep(3, 24)
  cop[11:15] <- 0
  heat_demand <- rep(1, 24)
  heat_demand[11:15] <- 3 # 15 kWh while the compressor is off, 3 kWh tank
  d <- tank_data(cop = cop, heat_demand = heat_demand)
  for (objective in list("grid", "cost")) {
    P <- add_tank_optimization(d, objective, Tcap = 3, Pc = 3, Pb = 3)
    B <- attr(P, "backup_kw")
    expect_equal(as.numeric(P[11:15]), rep(0, 5))
    expect_equal(sum(B[11:15]), 12, tolerance = 0.02)
    expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))
    expect_equal(tank_balance_gap(P, d, init = 3, backup = B), 0, tolerance = 1e-9)
  }
})


# Gas backup -------------------------------------------------------------------

test_that("the gas backup stays off while the compressor suffices", {
  production <- rep(0, 24)
  production[10:16] <- 5 # PV surplus, which gas heat could never absorb
  d <- tank_data(production = production)
  for (objective in list("grid", "cost", 0.5)) {
    P0 <- add_tank_optimization(d, objective, Tcap = 3, Pc = 3)
    P <- add_tank_optimization(d, objective, Tcap = 3, Pc = 3, Pg = 3)
    expect_equal(attr(P, "gas_backup_kw"), rep(0, 24))
    expect_equal(attr(P, "backup_kw"), rep(0, 24))
    expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))
    # The same schedule as without it, so the same net flow in every slot, up
    # to the rounding: the extra column moves the solution by 1e-15 kW, and
    # 1/3 kW of compressor lands on a rounding tie in every slot
    expect_lte(max(abs(as.numeric(P) - as.numeric(P0))), 0.01 + 1e-9)
    expect_equal(sum(P), sum(P0), tolerance = 0.02)
  }
})

test_that("the gas backup covers what the compressor and the tank cannot", {
  d <- peak_data()
  for (objective in list("grid", "cost", 0.5)) {
    P <- add_tank_optimization(d, objective, Tcap = 3, Pc = 1, Pg = 3)
    H <- attr(P, "gas_backup_kw")

    expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))
    # `backup_kw` stays the resistive heater's
    expect_equal(attr(P, "backup_kw"), rep(0, 24))
    expect_lte(max(H), 3)
    # The compressor runs flat out through the peak, and the gas backup
    # delivers only the heat it lacks, during the peak
    expect_equal(as.numeric(P[18:20]), rep(1, 3))
    expect_equal(sum(H), 6, tolerance = 0.02)
    expect_equal(H[-(18:20)], rep(0, 21))

    path <- tank_path(P, d, init = 3, backup = H)
    expect_gte(min(path), 0 - rounding_tol)
    expect_lte(max(path), 3 + rounding_tol)
    expect_equal(tank_balance_gap(P, d, init = 3, backup = H), 0, tolerance = 1e-9)
    expect_equal(
      get_tank_unmet_heat(P, d$heat_demand, d$cop, init = 3, Tcap = 3, SOCmin = 0, backup = H),
      rep(0, 24)
    )
  }
})

test_that("the gas backup runs where the COP is 0, the compressor does not", {
  # 15 kWh of heat while the compressor is off, a 3 kWh tank with its floor
  # at 1 kWh: the gas backup gives exactly the 13 kWh the tank cannot
  cop <- rep(3, 24)
  cop[11:15] <- 0
  heat_demand <- rep(1, 24)
  heat_demand[11:15] <- 3
  d <- tank_data(cop = cop, heat_demand = heat_demand)
  for (objective in list("grid", "cost", 0.5)) {
    P <- add_tank_optimization(
      d, objective, Tcap = 3, Pc = 3, SOCmin = 100 / 3, Pg = 3
    )
    H <- attr(P, "gas_backup_kw")
    expect_equal(as.numeric(P[11:15]), rep(0, 5))
    expect_equal(sum(H[11:15]), 13, tolerance = 0.02)
    expect_equal(H[-(11:15)], rep(0, 19))
    expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))
    path <- tank_path(P, d, init = 3, backup = H)
    expect_gte(min(path), 1 - rounding_tol)
    expect_equal(tank_balance_gap(P, d, init = 3, backup = H), 0, tolerance = 1e-9)
  }

  # A smaller gas backup holds the floor as long as it can, and the heat
  # unmet is exactly what it lacks: 13 - 5 * 2 = 3 kWh
  P <- suppressMessages(
    add_tank_optimization(d, "cost", Tcap = 3, Pc = 3, SOCmin = 100 / 3, Pg = 2)
  )
  H <- attr(P, "gas_backup_kw")
  expect_equal(as.numeric(P[11:15]), rep(0, 5))
  expect_lte(max(abs(H[11:15] - 2)), 0.01 + 1e-9) # flat out, up to rounding
  expect_equal(sum(attr(P, "unmet_heat_kw")), 3, tolerance = 0.02)
})

test_that("the gas backup is not bound by the import capacity", {
  # 0.5 kW of import capacity through the peak: the compressor gets 1.5 kW of
  # heat out of it against 6 kW of demand, and the tank holds 3 kWh, so the
  # peak lacks 18 - 4.5 - 3 = 10.5 kWh
  d <- peak_data()
  d$import_capacity <- 1000
  d$import_capacity[18:20] <- 0.5
  for (objective in list("grid", "cost", 0.5)) {
    # The backup heater shares the capacity with the compressor: the heat it
    # cannot give is unmet
    P_b <- suppressMessages(
      add_tank_optimization(d, objective, Tcap = 3, Pc = 1, Pb = 5)
    )
    net_b <- d$static + P_b + attr(P_b, "backup_kw") - d$production
    expect_lte(max(net_b[18:20]), 0.5 + 0.01)
    expect_equal(sum(attr(P_b, "unmet_heat_kw")), 10.5, tolerance = 0.05)

    # The gas backup gives it all, and the capacity holds
    P <- suppressMessages(
      add_tank_optimization(d, objective, Tcap = 3, Pc = 1, Pg = 5)
    )
    H <- attr(P, "gas_backup_kw")
    net <- d$static + P - d$production
    expect_lte(max(net[18:20]), 0.5 + 0.01)
    expect_equal(as.numeric(P[18:20]), rep(0.5, 3), tolerance = 0.01)
    expect_equal(sum(H), 10.5, tolerance = 0.02)
    expect_gt(min(H[18:20]), 0.5) # each slot's gas heat is above the capacity
    expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))
    expect_equal(tank_balance_gap(P, d, init = 3, backup = H), 0, tolerance = 1e-9)
  }

  # Where the static schedule misses the capacity too (soft capacities), the
  # gas backup runs before the capacity is missed
  d$flexible <- 1
  P <- suppressMessages(
    add_tank_optimization(d, "cost", Tcap = 3, Pc = 1, Pg = 5)
  )
  expect_lte(max((d$static + P - d$production)[18:20]), 0.5 + 0.01)
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))
})

test_that("the gas backup's heat is not in the net flow the objective sees", {
  # With the gas heat taken off the demand instead, the compressor has the
  # same schedule: the objective did not see the gas backup as load. With a
  # PV surplus and an evening import peak, the net flow is not flat.
  production <- rep(0, 24)
  production[10:16] <- 2
  static <- c(rep(0.5, 17), rep(3, 4), rep(0.5, 3))
  heat_demand <- rep(1, 24)
  heat_demand[18:20] <- 6
  d <- tank_data(production = production, static = static, heat_demand = heat_demand)
  for (objective in list("grid", "cost", 0.5)) {
    P <- add_tank_optimization(d, objective, Tcap = 3, Pc = 1, Pg = 3)
    H <- attr(P, "gas_backup_kw")
    expect_gt(sum(H), 0)
    d_net <- d
    d_net$heat_demand <- d$heat_demand - H
    P_net <- add_tank_optimization(d_net, objective, Tcap = 3, Pc = 1)
    net <- d$static + P - d$production
    net_without <- d$static + P_net - d$production
    expect_lte(max(abs(net - net_without)), 0.01 + 1e-9)
  }
})

test_that("a tank has one backup, and `Pg` is checked like `Pb`", {
  d <- tank_data()
  expect_error(
    add_tank_optimization(d, Tcap = 3, Pc = 3, Pb = 1, Pg = 1),
    "`Pb`.*`Pg`"
  )
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Pg = -1), "Pg")
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Pg = c(1, 2)), "Pg")
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Pg = NA_real_), "Pg")
  # One of them at 0 is a tank with the other
  expect_identical(
    add_tank_optimization(peak_data(), Tcap = 3, Pc = 1, Pb = 0, Pg = 3),
    add_tank_optimization(peak_data(), Tcap = 3, Pc = 1, Pg = 3)
  )
  expect_identical(
    add_tank_optimization(peak_data(), Tcap = 3, Pc = 1, Pb = 3, Pg = 0),
    add_tank_optimization(peak_data(), Tcap = 3, Pc = 1, Pb = 3)
  )
})


# Gas price --------------------------------------------------------------------

test_that("`gas_price`: each slot takes the cheaper of gas and the compressor", {
  # No tank, 3 kW of heat in two slots at a COP of 3: the compressor's heat
  # costs 0.15 / 3 = 0.05 EUR/kWh in the first and 0.45 / 3 = 0.15 in the
  # second, against gas at 0.1
  d <- tibble(
    datetime = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:1,
    production = 0,
    static = 0,
    heat_demand = 3,
    cop = 3,
    flexible = 1,
    price_imported = c(0.15, 0.45),
    price_exported = 0
  )
  P <- add_tank_optimization(
    d, "cost", Tcap = 0, Pc = 2, Pg = 5, gas_price = 0.1, flex_window_hours = 2
  )
  expect_equal(as.numeric(P), c(1, 0))
  expect_equal(attr(P, "gas_backup_kw"), c(0, 3))
  expect_equal(attr(P, "unmet_heat_kw"), c(0, 0))
  expect_equal(attr(P, "backup_kw"), c(0, 0))

  # Without the price, gas is the last resort: the compressor gives both
  P0 <- add_tank_optimization(d, "cost", Tcap = 0, Pc = 2, Pg = 5, flex_window_hours = 2)
  expect_equal(as.numeric(P0), c(1, 1))
  expect_equal(attr(P0, "gas_backup_kw"), c(0, 0))

  # The same with the gas backup on one of two stores: only that store
  # burns gas in the dear slot
  d2 <- d
  for (s in c("dhw", "space")) {
    d2[[paste0("heat_demand_", s)]] <- d$heat_demand / 2
    d2[[paste0("cop_", s)]] <- d$cop
    d2[[paste0("flexible_", s)]] <- d$flexible / 2
  }
  d2 <- select(d2, -heat_demand, -cop, -flexible)
  P2 <- add_tank_optimization(
    d2, "cost", Tcap = 0, Pc = 2, Pg = c(5, NA), gas_price = 0.1,
    stores = c("dhw", "space"), flex_window_hours = 2
  )
  expect_equal(attr(P2, "gas_backup_kw")$dhw, c(0, 1.5))
  expect_equal(attr(P2, "power_kw")$dhw, c(0.5, 0))
  expect_equal(attr(P2, "power_kw")$space, c(0.5, 0.5))
  expect_null(attr(P2, "gas_backup_kw")$space)
})

test_that("`gas_price`: the tank heats ahead on cheap electricity, not on gas later", {
  # 9 kWh of heat from 17:00 to 20:00 into an empty 9 kWh tank. Before 06:00
  # the compressor's heat costs 0.15 / 3 = 0.05 EUR/kWh, after it 0.6 / 3 =
  # 0.2.
  d <- tank_data(heat_demand = replace(rep(0, 24), 18:20, 3))
  d$price_imported <- ifelse(0:23 < 6, 0.15, 0.6)
  heat_cost <- function(P) {
    sum(d$price_imported * P) + g * sum(attr(P, "gas_backup_kw"))
  }

  # Gas at 0.1 is dearer than the cheap hours: the tank is filled before
  # 06:00 and no gas is burnt, up to the rounding room below the top
  g <- 0.1
  P <- add_tank_optimization(d, "cost", Tcap = 9, Pc = 3, Pg = 5, SOCini = 0, gas_price = g)
  H <- attr(P, "gas_backup_kw")
  expect_equal(sum(3 * P[1:6]), 9, tolerance = 0.03)
  expect_lte(sum(H), 0.02 + 1e-9)
  expect_lte(sum(P[7:24]), 0.01 + 1e-9)
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))
  expect_lt(heat_cost(P), g * 9)

  # Gas at 0.03 is cheaper than any compressor heat: the compressor stays
  # off, and the gas backup serves the demand when it comes
  g <- 0.03
  P <- add_tank_optimization(d, "cost", Tcap = 9, Pc = 3, Pg = 5, SOCini = 0, gas_price = g)
  expect_equal(as.numeric(P), rep(0, 24))
  expect_equal(attr(P, "gas_backup_kw"), d$heat_demand)
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))
})

test_that("`gas_price` under a weight costs `(1 - w) * gas_price`, and `w = 1` ignores it", {
  # No tank, 10 kW of heat at a COP of 3 and 0.3 EUR/kWh, w = 0.5. The
  # objective per slot is w * scale * P^2 + (1 - w) * (0.3 * P + g * H), with
  # scale = 0.3^2 and H = 10 - 3 * P, which is least at
  # P = (1 - w) * (3 * g - 0.3) / (2 * w * scale) = 1.67 kW for g = 0.2.
  # Without the weight on the gas (g alone) it would be 5 kW.
  d <- tibble(
    datetime = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:1,
    production = 0,
    static = 0,
    heat_demand = 10,
    cop = 3,
    flexible = 0,
    price_imported = 0.3,
    price_exported = 0
  )
  P <- add_tank_optimization(
    d, 0.5, Tcap = 0, Pc = 10, Pg = 10, gas_price = 0.2, flex_window_hours = 2
  )
  expect_equal(as.numeric(P), rep(0.5 * (3 * 0.2 - 0.3) / (2 * 0.5 * 0.09), 2), tolerance = 0.01)
  expect_equal(attr(P, "gas_backup_kw"), 10 - 3 * as.numeric(P), tolerance = 0.03)
  # Without the price, the compressor gives it all
  P0 <- add_tank_optimization(d, 0.5, Tcap = 0, Pc = 10, Pg = 10, flex_window_hours = 2)
  expect_equal(as.numeric(P0), rep(10 / 3, 2), tolerance = 0.01)

  # A weight of 1 is pure grid: `gas_price` is accepted and changes nothing
  for (case in tank_gas_cases()[c("peak_w1", "cop0_grid", "capped_w05")]) {
    args <- case[[2]]
    args[[1]] <- 1
    expect_identical(
      run_tank_case(list(case[[1]], c(args, gas_price = 0.05))),
      run_tank_case(list(case[[1]], args))
    )
  }
})

test_that("`gas_price` needs `Pg` and an objective with a cost part", {
  d <- peak_data()
  expect_error(
    add_tank_optimization(d, "grid", Tcap = 3, Pc = 1, Pg = 3, gas_price = 0.1),
    "`gas_price`.*cost"
  )
  # "grid" is the default objective
  expect_error(
    add_tank_optimization(d, Tcap = 3, Pc = 1, Pg = 3, gas_price = 0.1),
    "`gas_price`.*cost"
  )
  for (Pg in list(NULL, 0)) {
    expect_error(
      add_tank_optimization(d, "cost", Tcap = 3, Pc = 1, Pg = Pg, gas_price = 0.1),
      "`gas_price`.*`Pg`"
    )
  }
  expect_error(
    add_tank_optimization(d, "cost", Tcap = 3, Pc = 1, Pb = 3, gas_price = 0.1),
    "`gas_price`.*`Pg`"
  )
  d2 <- tank_gas_cases()$stores_cost[[1]]
  expect_error(
    add_tank_optimization(
      d2, "cost", Tcap = 3, Pc = 1, Pg = NA, gas_price = 0.1, stores = c("dhw", "space")
    ),
    "`gas_price`.*`Pg`"
  )
  for (gas_price in list(-0.1, NA_real_, c(0.1, 0.2), "0.1", Inf)) {
    expect_error(
      add_tank_optimization(d, "cost", Tcap = 3, Pc = 1, Pg = 3, gas_price = gas_price),
      "`gas_price` must be a number at least 0"
    )
  }
  # 0 is a price: free gas, which the cost LP burns before any electricity
  # (with the 3 kWh the tank starts with used or not: heat left at the end
  # is worth nothing, and gas costs nothing)
  P <- add_tank_optimization(d, "cost", Tcap = 3, Pc = 1, Pg = 6, gas_price = 0)
  expect_equal(as.numeric(P), rep(0, 24))
  expect_gte(sum(attr(P, "gas_backup_kw")), sum(d$heat_demand) - 3 - 0.02)
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))
})

test_that("a very high `gas_price` misses no capacity and cools below no floor that gas can hold", {
  # No COP from 10:00 to 15:00, 3 kW of heat: a gas backup of 2 kW holds the
  # floor of a 3 kWh tank for 2 kWh, and leaves 3 kWh unmet, however dear
  # its gas
  cop0 <- tank_gas_cases()$cop0_soft
  P0 <- run_tank_case(cop0)
  for (gas_price in c(0.1, 10, 1e4)) {
    P <- run_tank_case(list(cop0[[1]], c(cop0[[2]], gas_price = gas_price)))
    H <- attr(P, "gas_backup_kw")
    expect_lte(max(abs(H[11:15] - 2)), 0.01 + 1e-9)
    expect_equal(sum(attr(P, "unmet_heat_kw")), 3, tolerance = 0.02)
    expect_equal(attr(P, "unmet_heat_kw"), attr(P0, "unmet_heat_kw"), tolerance = 0.02)
  }

  # A window solved with soft grid capacities: 6 kW of heat at a COP of 3
  # against 0.5 kW of import capacity, which the compressor may miss by up
  # to 0.5 kW. Gas holds the capacity, however dear: the slack's price, 10 *
  # h, keeps above the gas the compressor would save by missing it.
  n <- 3
  solve <- function(Pg, gas_price) {
    tank_solve_window(
      G = rep(0, n), L = rep(0, n), Q = rep(6, n), cop = rep(3, n),
      PI = rep(0.3, n), PE = rep(0, n),
      import_capacity = rep(0.5, n), export_capacity = rep(10, n),
      S0 = 0, Smin = 0, Smax = 0, Pc = 1, k = 1, dt = 1, objective = "cost",
      Pg = Pg, gas_price = gas_price, soft = TRUE,
      slack_import_max = rep(0.5, n), slack_export_max = rep(0, n)
    )
  }
  for (gas_price in c(0.5, 10, 1e4)) {
    sol <- solve(Pg = 5, gas_price = gas_price)
    expect_equal(sol$status, "optimal")
    expect_equal(sol$power, rep(0.5, n), tolerance = 1e-6)
    expect_equal(sol$gas, rep(4.5, n), tolerance = 1e-6)
    expect_lte(sol$unmet, 1e-5)
    # Where gas cannot give it all, the capacity is missed for the rest
    sol <- solve(Pg = 3, gas_price = gas_price)
    expect_equal(sol$power, rep(1, n), tolerance = 1e-6)
    expect_equal(sol$gas, rep(3, n), tolerance = 1e-6)
  }
  # A soft floor: 4 kWh of heat with the COP at 0 from a 3 kWh tank whose
  # floor is at 1 kWh. Gas holds the floor (2 kWh of it), however dear:
  # each kWh below the floor costs 20 * h per slot, and h counts the gas.
  # The unmet heat's cap alone (none, with gas) would only ask for 1 kWh.
  for (gas_price in c(0.5, 10, 1e4)) {
    sol <- tank_solve_window(
      G = rep(0, 4), L = rep(0, 4), Q = rep(1, 4), cop = rep(0, 4),
      PI = rep(0.3, 4), PE = rep(0, 4),
      import_capacity = rep(10, 4), export_capacity = rep(10, 4),
      S0 = 3, Smin = 1, Smax = 3, Pc = 1, k = 1, dt = 1, objective = "cost",
      Pg = 1, gas_price = gas_price, soft = TRUE
    )
    expect_equal(sum(sol$gas), 2, tolerance = 1e-6)
    level <- tank_level_path(sol$power, rep(1, 4), rep(0, 4), 3, 1, 1, backup = sol$gas)
    expect_gte(min(level), 1 - 1e-6)
  }

  # Below the compressor's heat at 0.3 / 3 = 0.1 EUR/kWh, gas runs first,
  # and the compressor gives the rest within the capacity
  sol <- solve(Pg = 5, gas_price = 0.05)
  expect_equal(sol$power, rep(1 / 3, n), tolerance = 1e-6)
  expect_equal(sol$gas, rep(5, n), tolerance = 1e-6)
})

test_that("with `gas_price` the rounded level holds where gas runs beside a compressor with room", {
  # 15 minutes, a COP between 3 and 6 and an import price that crosses the
  # gas price over the day. The 1.234 kW gas backup cannot carry the demand
  # alone, so where gas is the cheaper it runs flat out next to a compressor
  # below its cap, and both are rounded.
  d <- small_tank_day()
  h <- (seq_len(96) - 1) / 4
  d$heat_demand <- 2 + 1.5 * sin(2 * pi * h / 7)
  d$price_imported <- 0.25 + 0.2 * sin(2 * pi * h / 11)
  d$import_capacity <- 100
  for (Tcap in c(0, 0.58, 3)) {
    P <- add_tank_optimization(
      d, "cost", Tcap = Tcap, Pc = 2, Pg = 1.234, SOCmin = if (Tcap > 0) 20 else 0,
      SOCini = 100, loss = 0.5, gas_price = 0.06, on_failure = "error"
    )
    H <- attr(P, "gas_backup_kw")
    expect_true(any(H > 0 & P > 0 & P < 2), label = paste("Tcap", Tcap))
    expect_true(any(H == 0 & P > 0), label = paste("Tcap", Tcap))
    expect_lte(max(H), 1.23 + 1e-9)
    expect_equal(attr(P, "unmet_heat_kw"), rep(0, 96))
    # The exact level, against half a rounding step of heat in each slot
    level <- tank_level_path(
      as.numeric(P), d$heat_demand, d$cop, Tcap, (1 - 0.005)^0.25, 0.25,
      backup = H
    )[-1]
    tol <- 0.005 * d$cop * 0.25 + 1e-9
    expect_true(all(level >= Tcap * 0.2 * (Tcap > 0) - tol), label = paste("Tcap", Tcap))
    expect_true(all(level <= Tcap + tol), label = paste("Tcap", Tcap))
  }
})

test_that("without `gas_price` the gas backup's runs of 1.28.1 are unchanged", {
  # Pinned from flextools 1.28.1, before `gas_price`: left out or `NULL`,
  # and under `opt_objective = 1` given, it gives exactly those results. As
  # in the golden tests above, a slot on a rounding tie (1/3 kW of
  # compressor on OSQP) may move by one step on another platform.
  golden <- readRDS(test_path("golden-tank-gas-1.28.1.rds"))
  cases <- tank_gas_cases()
  expect_setequal(names(golden), names(cases))
  ties <- "peak_w05"
  parts <- list(NULL, "backup_kw", "gas_backup_kw", "unmet_heat_kw")
  for (key in names(cases)) {
    args <- cases[[key]][[2]]
    args["gas_price"] <- list(NULL)
    for (P in list(run_tank_case(cases[[key]]), run_tank_case(list(cases[[key]][[1]], args)))) {
      if (key %in% ties) {
        expect_identical(names(attributes(P)), names(attributes(golden[[key]])))
        for (part in parts) {
          x <- if (is.null(part)) as.numeric(P) else attr(P, part)
          y <- if (is.null(part)) as.numeric(golden[[key]]) else attr(golden[[key]], part)
          expect_lte(max(abs(x - y)), 0.01 + 1e-9, label = paste(key, part))
        }
      } else {
        expect_identical(P, golden[[key]], label = key)
      }
    }
  }
  expect_identical(
    run_tank_case(list(peak_data(), list(1, Tcap = 3, Pc = 1, Pg = 3, gas_price = 0.1))),
    golden$peak_w1
  )
  expect_identical(golden$peak_w1, golden$peak_grid)
})


# House behind the tank ---------------------------------------------------------

# The tank's view of a run with a house: its demand is the heat it passes to
# the house
tank_side <- function(P, d) {
  d$heat_demand <- attr(P, "house_heat_kw")
  d
}

# The house's level path from the run's heat into it, from the setpoint
house_path <- function(P, d, Hloss = 0, resolution = 60) {
  dt <- resolution / 60
  tank_house_path(
    attr(P, "house_heat_kw"),
    d$heat_demand,
    0,
    (1 - Hloss / 100)^dt,
    dt
  )
}

test_that("a lossless house is more tank", {
  # Heat moves from the tank to the house whenever it is needed, so with no
  # loss on either a 3 kWh tank with a 9 kWh house behind it is a 12 kWh tank
  # that starts at the 3 kWh the house leaves it. The peak lacks 6 kWh, which
  # they hold between them.
  d <- peak_data()
  for (objective in list("grid", "cost", 0.5)) {
    P <- add_tank_optimization(d, objective, Tcap = 3, Pc = 1, Hcap = 9, Hloss = 0)
    P_big <- add_tank_optimization(d, objective, Tcap = 12, Pc = 1, SOCini = 25)
    # The same heat, and the same value of the objective (the schedules may
    # differ where the objective is indifferent), up to the rounding room the
    # tank keeps below its top and the house does not
    expect_equal(sum(P), sum(P_big), tolerance = 0.01)
    value <- function(P) {
      flow <- sum((d$static + P)^2)
      cost <- sum(d$price_imported * P)
      w <- if (identical(objective, "grid")) 1 else if (identical(objective, "cost")) 0 else objective
      w * mean(d$price_imported)^2 * flow + (1 - w) * cost
    }
    expect_equal(value(P), value(P_big), tolerance = 5e-3)
    expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))
    expect_equal(attr(P, "backup_kw"), rep(0, 24))
    expect_null(attr(P, "gas_backup_kw"))

    # The house is heated before the peak, and stays within its band
    R <- house_path(P, d)
    expect_gte(min(R), -1e-9)
    expect_lte(max(R), 9 + 1e-9)
    expect_gt(R[18], 0)
    expect_equal(attr(P, "house_level_kwh"), round(R[1:24], 2))
    # Without a loss, the heat into the house is the demand plus its level
    expect_equal(sum(attr(P, "house_heat_kw")), sum(d$heat_demand) + R[25], tolerance = 1e-9)

    # The tank closes its balance with the heat into the house as its demand.
    # Neither store has an end target, so they end the day empty, as the
    # 12 kWh tank does.
    S <- tank_path(P, tank_side(P, d), init = 3)
    expect_gte(min(S), 0 - rounding_tol)
    expect_lte(max(S), 3 + rounding_tol)
    expect_equal(tank_balance_gap(P, tank_side(P, d), init = 3), 0, tolerance = 1e-9)
    expect_lte(S[25] + R[25], 2 * rounding_tol)
    expect_equal(
      get_tank_level(P, attr(P, "house_heat_kw"), d$cop, init = 3),
      round(S[1:24], 2)
    )
  }
})

test_that("a lossy house is heated ahead of a price peak, and only then", {
  # 2 kW of heat all day, 1 EUR/kWh from 17:00 to 21:00 and 0.2 otherwise. The
  # 2 kWh tank holds one hour of the demand; the 30 kWh house, losing 3 % of
  # its heat above the setpoint per hour, can hold the whole peak.
  d <- tank_data(heat_demand = 2, cheap_hours = 0:23)
  d$price_imported <- 0.2
  d$price_imported[18:21] <- 1
  for (objective in list("cost", 0.5)) {
    P0 <- add_tank_optimization(d, objective, Tcap = 2, Pc = 2)
    P <- add_tank_optimization(d, objective, Tcap = 2, Pc = 2, Hcap = 30, Hloss = 3)
    expect_null(attr(P0, "house_heat_kw"))
    expect_null(attr(P0, "house_level_kwh"))
    expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))

    # The house is full of the peak's heat when it starts, and the compressor
    # stays off through it
    R <- house_path(P, d, Hloss = 3)
    expect_equal(attr(P, "house_level_kwh"), round(R[1:24], 2))
    expect_gt(R[18], 6)
    expect_equal(as.numeric(P[18:20]), rep(0, 3))
    expect_gte(min(R), -1e-9)
    expect_lte(max(R), 30 + 1e-9)

    # It costs some heat, and saves more on the price
    expect_gt(sum(P), sum(P0))
    expect_lt(sum(d$price_imported * P), sum(d$price_imported * P0) - 1)

    # The house's loss is what its level loses, and closes its balance
    kh <- 0.97
    losses <- sum((1 - kh) * R[1:24])
    expect_gt(losses, 0)
    expect_equal(
      sum(attr(P, "house_heat_kw")),
      sum(d$heat_demand) + losses + R[25],
      tolerance = 1e-9
    )
    expect_equal(tank_balance_gap(P, tank_side(P, d), init = 2), 0, tolerance = 1e-9)
  }

  # At a flat price, heat put in the house is heat lost: it stays at its
  # setpoint, the tank passes it the demand, and the compressor runs as it
  # does without a house
  d$price_imported <- 0.2
  P0 <- add_tank_optimization(d, "cost", Tcap = 2, Pc = 2)
  P <- add_tank_optimization(d, "cost", Tcap = 2, Pc = 2, Hcap = 30, Hloss = 3)
  expect_equal(attr(P, "house_level_kwh"), rep(0, 24))
  expect_equal(attr(P, "house_heat_kw"), d$heat_demand)
  expect_equal(sum(P), sum(P0), tolerance = 0.01)
})

test_that("demand neither store can serve is unmet heat, the house's floor holds", {
  # The peak lacks 6 kWh with the tank alone; a 2 kWh house filled before it
  # carries 2 of them, and 4 are left unmet. A backup heater too, behind a
  # lossy house: 3 kWh more of heat over the peak, a little less in the house.
  d <- peak_data()
  for (objective in list("grid", "cost", 0.5)) {
    P <- suppressMessages(
      add_tank_optimization(d, objective, Tcap = 3, Pc = 1, Hcap = 2, Hloss = 0)
    )
    R <- house_path(P, d)
    expect_gte(min(R), -1e-9)
    expect_equal(sum(attr(P, "unmet_heat_kw")), 4, tolerance = 0.02)
    expect_equal(
      attr(P, "unmet_heat_kw"),
      get_tank_unmet_heat(
        P, attr(P, "house_heat_kw"), d$cop, init = 3, Tcap = 3, SOCmin = 0
      )
    )

    P <- suppressMessages(
      add_tank_optimization(d, objective, Tcap = 3, Pc = 1, Pb = 1, Hcap = 2, Hloss = 2)
    )
    B <- attr(P, "backup_kw")
    expect_gte(min(house_path(P, d, Hloss = 2)), -1e-9)
    unmet <- sum(attr(P, "unmet_heat_kw"))
    expect_gt(unmet, 1)
    expect_lt(unmet, 1.2)
    expect_equal(sum(B[18:20]), 3, tolerance = 0.02)
    expect_equal(
      tank_balance_gap(P, tank_side(P, d), init = 3, backup = B),
      0,
      tolerance = 1e-9
    )
  }
})

test_that("the house carries from one window to the next, and `flexible` never heats it", {
  # Three days of windows from 06:00 that optimise 18 hours each: the six
  # hours after run `flexible`, and the house the evening peak left warm
  # cools there, serving the demand
  d <- tank_data(days = 3, heat_demand = 2, cheap_hours = 0:23, flexible = 0.7)
  d$price_imported <- ifelse(lubridate::hour(d$datetime) %in% 21:23, 1, 0.2)
  P <- suppressMessages(add_tank_optimization(
    d, "cost", Tcap = 2, Pc = 2, Hcap = 20, Hloss = 3,
    window_start_hour = 6, flex_window_hours = 18
  ))
  R <- house_path(P, d, Hloss = 3)
  expect_equal(attr(P, "house_level_kwh"), round(R[1:72], 2))
  expect_gte(min(R), -1e-9)
  F <- attr(P, "house_heat_kw")
  flexible_slots <- which(lubridate::hour(d$datetime) %in% 0:5)
  expect_true(all(F[flexible_slots] <= d$heat_demand[flexible_slots] + 0.01))
  expect_true(all(diff(R)[flexible_slots] <= 1e-9))
  expect_gt(max(R[flexible_slots]), 0)
  expect_equal(
    tank_balance_gap(P, tank_side(P, d), init = 2),
    0,
    tolerance = 1e-9
  )
})

test_that("the house has no end target: a full house is left to cool", {
  # Four days, with 2 kW of heat on the last one only, and the house allowed
  # to hold heat for all of it (`house_horizon_hours = 96`). The first six
  # hours are paid to consume, so the first window fills the 30 kWh house,
  # and the price is positive after. Up to flextools 1.25.0 every later
  # window had to end with the heat it started with in the tank and the house
  # together, so it refilled what the house had lost, about 9.7 kWh of heat
  # a day.
  d <- tank_data(
    days = 4,
    heat_demand = rep(c(0, 2), c(72, 24)),
    flexible = 0,
    cheap_hours = integer(0)
  )
  d$price_imported[1:6] <- -0.05
  P <- suppressMessages(add_tank_optimization(
    d, "cost", Tcap = 2, Pc = 2, Hcap = 30, Hloss = 3, house_horizon_hours = 96
  ))
  R <- house_path(P, d, Hloss = 3)
  expect_equal(attr(P, "house_level_kwh"), round(R[1:96], 2))
  expect_gt(max(R[1:24]), 29)

  # On the second and third days nothing heats the house, the compressor
  # stays off, and the house cools at its loss towards its setpoint
  later <- 25:72
  expect_equal(attr(P, "house_heat_kw")[later], rep(0, length(later)))
  expect_equal(as.numeric(P[later]), rep(0, length(later)))
  expect_equal(R[73], R[25] * 0.97^48, tolerance = 1e-9)
  expect_lt(R[73], 0.25 * R[25])
  expect_gte(min(R), -1e-9)
  expect_equal(tank_balance_gap(P, tank_side(P, d), init = 2), 0, tolerance = 1e-9)
})

# The house's top at the end of each slot: the heat demand of the next
# `horizon` hours, at most `Hcap`
house_top <- function(d, Hcap, horizon = 24, resolution = 60) {
  dt <- resolution / 60
  n <- nrow(d)
  steps <- horizon / dt
  vapply(seq_len(n), function(t) {
    ahead <- seq_len(steps) + t
    min(Hcap, sum(d$heat_demand[ahead[ahead <= n]]) * dt)
  }, numeric(1))
}

test_that("without heat demand ahead the house holds no heat, whatever the price", {
  # Summer: three days without heat demand, and a negative price in the first
  # six hours of each. The tank starts full; the house is not heated at all
  d <- tank_data(days = 3, heat_demand = 0, flexible = 0, cheap_hours = integer(0))
  d$price_imported[lubridate::hour(d$datetime) %in% 0:5] <- -0.05
  for (objective in list("cost", 0.5, "grid")) {
    P <- suppressMessages(
      add_tank_optimization(d, objective, Tcap = 2, Pc = 2, Hcap = 30, Hloss = 3)
    )
    expect_equal(attr(P, "house_heat_kw"), rep(0, 72))
    expect_equal(attr(P, "house_level_kwh"), rep(0, 72))
    expect_equal(as.numeric(P), rep(0, 72))
  }
})

test_that("a negative price fills the house up to the demand ahead, not to `Hcap`", {
  # Winter: 0.5 kW of heat from 12:00 to 18:00 on each of two days, 3 kWh a
  # day, and a negative price before 06:00. The house would take 30 kWh; it
  # takes the next day's 3 kWh at most, and holds no more than the demand of
  # the next 24 hours in any slot.
  h <- rep(0:23, 2)
  d <- tank_data(
    days = 2,
    heat_demand = ifelse(h %in% 12:17, 0.5, 0),
    flexible = 0,
    cheap_hours = integer(0)
  )
  d$price_imported[h %in% 0:5] <- -0.05
  for (objective in list("cost", 0.5)) {
    P <- suppressMessages(
      add_tank_optimization(d, objective, Tcap = 2, Pc = 2, Hcap = 30, Hloss = 3)
    )
    R <- house_path(P, d, Hloss = 3)
    top <- house_top(d, 30)
    expect_equal(attr(P, "house_level_kwh"), round(R[1:48], 2))
    expect_true(all(R[-1] <= top + 0.01))
    expect_gt(R[7], 2.5)
    expect_lte(max(R), 3 + 0.01)
    expect_gte(min(R), -1e-9)
    expect_equal(attr(P, "unmet_heat_kw"), rep(0, 48))
    expect_equal(tank_balance_gap(P, tank_side(P, d), init = 2), 0, tolerance = 1e-9)
  }

  # A shorter horizon lowers the top: 6 hours ahead of 06:00 is the demand
  # up to 12:00, none
  P <- suppressMessages(add_tank_optimization(
    d, "cost", Tcap = 2, Pc = 2, Hcap = 30, Hloss = 3, house_horizon_hours = 6
  ))
  R <- house_path(P, d, Hloss = 3)
  expect_true(all(R[-1] <= house_top(d, 30, horizon = 6) + 0.01))
  expect_lte(max(R[1:7]), 0.01)
})

test_that("a house within its top keeps a schedule in every window", {
  # The top falls no faster than the demand draws the house down, so a level
  # within it can always stay within it: a run over a week of uneven demand,
  # cheap and negative hours and `flexible` slots solves every window with no
  # soft pass and no failure, and the house never passes its top by more
  # than a rounding step
  h <- rep(0:23, 7)
  day <- rep(1:7, each = 24)
  demand <- pmax(0, 2 * sin(pi * (h - 4) / 16)) * (day %% 3 != 0)
  d <- tank_data(days = 7, heat_demand = demand, flexible = 0.7, cheap_hours = 0:23)
  d$price_imported <- 0.25 + 0.15 * sin(2 * pi * h / 24) - 0.4 * (h %in% 8:10)
  real_window <- tank_solve_window
  soft <- 0
  local_mocked_bindings(tank_solve_window = function(...) {
    if (isTRUE(list(...)$soft)) soft <<- soft + 1
    real_window(...)
  })
  for (horizon in c(24, 6)) {
    P <- add_tank_optimization(
      d, "cost", Tcap = 2, Pc = 2, Hcap = 20, Hloss = 3,
      window_start_hour = 6, flex_window_hours = 18,
      house_horizon_hours = horizon, on_failure = "error"
    )
    R <- house_path(P, d, Hloss = 3)
    top <- house_top(d, 20, horizon)
    expect_true(all(R[-1] <= top + 0.01))
    expect_gte(min(R), -1e-9)
    # The negative hours fill the house up to its top
    expect_true(any(top > 1 & R[-1] > top - 0.02))
  }
  expect_equal(soft, 0)

  # A house the rounding left above its top cools down into it: a window
  # starting 0.5 kWh above a top of 0, without demand, is solved with the
  # house left to its loss
  n <- 6
  sol <- tank_solve_window(
    G = rep(0, n), L = rep(0, n), Q = rep(0, n), cop = rep(3, n),
    PI = rep(0.2, n), PE = rep(0, n),
    import_capacity = rep(10, n), export_capacity = rep(10, n),
    S0 = 2, Smin = 0, Smax = 2, Pc = 2, k = 1, dt = 1, objective = "cost",
    Hcap = 20, kh = 0.97, R0 = 0.5, house_top = rep(0, n)
  )
  expect_equal(sol$status, "optimal")
  expect_equal(sol$house, rep(0, n), tolerance = 1e-9)
})

test_that("a house is pre-heated in a cheap block for demand later in the window", {
  # Two days with 3 kW of heat from 17:00 to 21:00 at 0.5 EUR/kWh, 0.1 from
  # 10:00 to 16:00 and 0.3 otherwise. The 2 kWh tank cannot hold the peak's
  # 12 kWh; the 20 kWh house, losing 2 % per hour, can.
  h <- rep(0:23, 2)
  d <- tank_data(
    days = 2,
    heat_demand = ifelse(h %in% 17:20, 3, 0),
    flexible = 0,
    cheap_hours = integer(0)
  )
  d$price_imported <- ifelse(h %in% 10:15, 0.1, ifelse(h %in% 17:20, 0.5, 0.3))
  peak <- which(h %in% 17:20)
  for (objective in list("cost", 0.5)) {
    P0 <- add_tank_optimization(d, objective, Tcap = 2, Pc = 2)
    P <- add_tank_optimization(d, objective, Tcap = 2, Pc = 2, Hcap = 20, Hloss = 2)
    expect_equal(attr(P, "unmet_heat_kw"), rep(0, 48))

    # Every day the house is filled in the cheap block and carries the peak,
    # with the compressor off through it but for a rounding step
    R <- house_path(P, d, Hloss = 2)
    expect_equal(attr(P, "house_level_kwh"), round(R[1:48], 2))
    expect_gt(R[18], 9)
    expect_gt(R[42], 9)
    expect_lte(max(P[peak]), 0.01 + 1e-9)
    expect_gt(sum(P[h %in% 10:15]), sum(P0[h %in% 10:15]))
    expect_lt(sum(d$price_imported * P), sum(d$price_imported * P0) - 1)
    expect_gte(min(R), -1e-9)
    expect_lte(max(R), 20 + 1e-9)
  }
})

test_that("read as cold, a house is pre-cooled ahead of a price peak", {
  # Cooling: the demand is the heat the house gains, the COP is the chiller's
  # EER, the tank holds cold below its return temperature and the house holds
  # cold below its setpoint. 4 kW of cooling at 15:00, an EER that falls from
  # 4 to 2.5 in the afternoon, cheap PV power from 10:00 to 16:00 and a peak
  # from 17:00 to 21:00. The house can be pre-cooled by 8 kWh and loses 10 %
  # of it per hour. A 1.5 kWh chilled-water buffer, and a chiller without one
  # (a 0.05 kWh tank).
  h <- 0:23
  cooling <- 4 * pmax(0, sin(pi * (h - 9) / 13))
  d <- tank_data(heat_demand = cooling, cop = 4 - 1.5 * cooling / 4, cheap_hours = 0:23)
  d$flexible <- d$heat_demand / d$cop
  d$price_imported <- 0.25
  d$price_imported[11:16] <- 0.05
  d$price_imported[18:21] <- 0.6
  for (Tcap in c(1.5, 0.05)) {
    P0 <- add_tank_optimization(d, "cost", Tcap = Tcap, Pc = 2)
    P <- add_tank_optimization(d, "cost", Tcap = Tcap, Pc = 2, Hcap = 8, Hloss = 10)
    expect_equal(attr(P, "unmet_heat_kw"), rep(0, 24))

    # The house is pre-cooled on the PV power and never gets warmer than its
    # setpoint, and the chiller runs less through the peak
    R <- house_path(P, d, Hloss = 10)
    expect_equal(attr(P, "house_level_kwh"), round(R[1:24], 2))
    expect_gt(R[18], 6)
    expect_gte(min(R), -1e-9)
    expect_lte(max(R), 8 + 1e-9)
    expect_lt(sum(P[18:21]), sum(P0[18:21]) - 1)
    expect_lt(sum(d$price_imported * P), sum(d$price_imported * P0) - 1)

    expect_equal(
      sum(attr(P, "house_heat_kw")),
      sum(d$heat_demand) + sum(0.1 * R[1:24]) + R[25],
      tolerance = 1e-9
    )
    expect_equal(tank_balance_gap(P, tank_side(P, d), init = Tcap), 0, tolerance = 1e-9)
  }
})

test_that("a house takes `Hcap` and `Hloss` together, in range", {
  d <- tank_data()
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Hcap = 30), "`Hcap`.*`Hloss`")
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Hloss = 3), "`Hloss`.*`Hcap`")
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Hcap = 0, Hloss = 3), "Hcap")
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Hcap = -1, Hloss = 3), "Hcap")
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Hcap = NA_real_, Hloss = 3), "Hcap")
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Hcap = c(1, 2), Hloss = 3), "Hcap")
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Hcap = 30, Hloss = -1), "Hloss")
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Hcap = 30, Hloss = 100), "Hloss")
  expect_error(add_tank_optimization(d, Tcap = 3, Pc = 3, Hcap = 30, Hloss = "3"), "Hloss")
  for (horizon in list(0, -1, NA_real_, Inf, "24", c(12, 24), NULL)) {
    expect_error(
      add_tank_optimization(
        d, Tcap = 3, Pc = 3, Hcap = 30, Hloss = 3, house_horizon_hours = horizon
      ),
      "`house_horizon_hours` must be a number greater than 0"
    )
  }
})


# Partial windows --------------------------------------------------------------

test_that("the slots before the first window start form a leading window", {
  # A run from 00:00 with windows from 06:00: 00:00-05:45 is a leading window,
  # 06:00-05:45 the next day a full one, and 06:00-23:45 of the second day a
  # trailing one. The `flexible` schedule (5 kW) is outside the compressor's
  # range, so no optimised slot can equal it.
  d <- tank_data(days = 2, resolution = 15, flexible = 5)
  d$heat_demand <- ifelse(lubridate::hour(d$datetime) %in% 2:4, 6, 1)
  P <- suppressMessages(add_tank_optimization(
    d,
    "cost",
    Tcap = 6,
    Pc = 1,
    SOCmin = 20,
    SOCini = 50,
    window_start_hour = 6,
    flex_window_hours = 24,
    Pb = 2
  ))

  expect_false(any(P == d$flexible))

  B <- attr(P, "backup_kw")
  U <- attr(P, "unmet_heat_kw")
  path <- tank_path(P, d, init = 3, resolution = 15, backup = B)
  tol <- 0.005 * max(d$cop, 1) * 0.25 * 4 + 1e-9
  expect_gte(min(path), 6 * 20 / 100 - tol)
  expect_lte(max(path), 6 + tol)
  # Its peak (18 kWh in 3 hours against 3 kW of compressor heat and the
  # 4.8 kWh of the tank above its floor) needs the backup heater before 06:00
  expect_gt(sum(B[1:24]), 0)
  expect_equal(
    tank_balance_gap(P, d, init = 3, resolution = 15, backup = B),
    0,
    tolerance = 1e-9
  )
})


# Unmet heat of any schedule ---------------------------------------------------

test_that("`get_tank_unmet_heat()` is the attribute of an optimised run", {
  heat_demand <- rep(1, 72)
  heat_demand[24 + 9:11] <- 5
  d <- tank_data(days = 3, heat_demand = heat_demand)
  for (Pb in list(NULL, 0.5)) {
    for (loss in c(0, 1)) {
      P <- suppressMessages(add_tank_optimization(
        d, "cost", Tcap = 3, Pc = 1, SOCmin = 20, loss = loss, Pb = Pb
      ))
      unmet <- get_tank_unmet_heat(
        as.numeric(P),
        d$heat_demand,
        d$cop,
        init = 3,
        Tcap = 3,
        SOCmin = 20,
        loss = loss,
        backup = attr(P, "backup_kw")
      )
      expect_gt(sum(unmet), 0)
      expect_identical(unmet, attr(P, "unmet_heat_kw"))
    }
  }
})

test_that("`get_tank_unmet_heat()` counts the standing loss only up to the heat demand", {
  # A schedule that serves the demand exactly but ignores the loss: the level
  # drains from the top, through the floor, to the inlet temperature. The
  # heat the tank gives from below its floor is the floor itself, lost a few
  # thousandths of a kWh per slot, each below a rounding step of the power
  # and below the 0.125 kWh of demand of the slot, so all of it counts.
  n <- 96 * 14
  P <- rep(0.5 / 3, n)
  args <- list(
    power = P, heat_demand = 0.5, cop = 3, init = 2.33, loss = 1,
    time_resolution = 15
  )
  level <- do.call(get_tank_level, args)
  expect_gt(sum(level < 2.33 * 0.5), 0)
  unmet <- do.call(
    get_tank_unmet_heat,
    c(args, list(Tcap = 2.33, SOCmin = 50))
  )
  expect_gt(sum(unmet), 0)
  floor_kwh <- 2.33 * 0.5
  end_kwh <- tank_level_path(P, rep(0.5, n), rep(3, n), 2.33, 0.99^0.25, 0.25)[n + 1]
  expect_equal(sum(unmet) * 0.25, floor_kwh - end_kwh, tolerance = 0.01)
  # Only slots below the floor count, never above it
  expect_true(all(level[which(unmet > 0)] < floor_kwh + 0.01))

  # The loss alone, with no demand and the compressor off: the level falls
  # through the floor and no heat is unmet
  unmet <- get_tank_unmet_heat(
    rep(0, n), 0, 3, init = 2.33, Tcap = 2.33, SOCmin = 50, loss = 1,
    time_resolution = 15
  )
  expect_lt(2.33 * 0.99^(n / 4), floor_kwh - 1)
  expect_identical(unmet, rep(0, n))
  # A tank that never goes below its floor has no unmet heat
  expect_equal(
    get_tank_unmet_heat(
      rep(0.5 / 3, 96), 0.5, 3, init = 2.33, Tcap = 2.33, SOCmin = 50,
      loss = 1, time_resolution = 15
    ),
    rep(0, 96)
  )
})

# Random schedules around the comfort floor, from gaps below a rounding step to
# whole kWh, with slots without demand. `loss = 0` and `Tcap = 0` in some.
random_unmet_cases <- function(n_cases, loss = NULL, Tcap = NULL, cop = NULL) {
  set.seed(20261217)
  lapply(seq_len(n_cases), function(i) {
    n <- sample(3:60, 1)
    top <- if (is.null(Tcap)) round(runif(1, 0.1, 3), 1) else Tcap
    args <- list(
      power = ifelse(runif(n) < 0.8, 0, round(runif(n), 2)),
      heat_demand = ifelse(
        runif(n) < 0.5, 0,
        round(runif(n, 0, sample(c(0.03, 0.05, 0.3, 3), 1)), sample(2:3, 1))
      ),
      cop = if (is.null(cop)) sample(c(1, 2.5, 3, 4, 5), 1) else cop,
      init = min(top, 1),
      Tcap = top,
      SOCmin = 100,
      loss = if (is.null(loss)) runif(1, 0.01, sample(c(0.3, 3), 1)) else loss,
      time_resolution = sample(c(15, 60), 1)
    )
    dt <- args$time_resolution / 60
    tol <- 0.005 * args$cop * dt
    list(
      args = args,
      dt = dt,
      # The most a slot carries over, in kW
      carry = max(tol / dt, 0.01),
      unmet = do.call(get_tank_unmet_heat, args),
      before = tank_unmet_heat_1_30(
        args$power, args$heat_demand, rep(args$cop, n), args$init,
        (1 - args$loss / 100)^dt, dt, rep(0, n),
        Smin = top, tol = tol
      )
    )
  })
}

test_that("without standing loss the unmet heat is that of 1.30.0", {
  cases <- random_unmet_cases(1000, loss = 0)
  expect_true(all(vapply(cases, function(x) identical(x$unmet, x$before), NA)))
  expect_gt(sum(vapply(cases, function(x) sum(x$unmet), 0)), 0)
})

test_that("unmet heat never exceeds the heat demand, nor the total of 1.30.0", {
  cases <- random_unmet_cases(4000)
  worst <- function(f) max(vapply(cases, f, 0))
  # The inputs tell the two definitions apart
  expect_gt(worst(function(x) sum(x$before - x$unmet)), 0.1)
  # None in a slot without demand
  expect_equal(worst(function(x) max(x$unmet[x$args$heat_demand == 0], 0)), 0)
  # A slot exceeds its demand by at most the gap carried into it, and the sum
  # up to any slot never exceeds the demand up to it
  expect_lte(worst(function(x) max(x$unmet - x$args$heat_demand) - x$carry), 1e-9)
  expect_lte(worst(function(x) max(cumsum(x$unmet - x$args$heat_demand))), 1e-9)
  # The sum up to any slot never exceeds the one of 1.30.0. A single slot may,
  # as a carried gap that 1.30.0 counted in a slot without demand now counts
  # in the next one with demand: by less than twice the gap a slot carries
  expect_lte(worst(function(x) max(cumsum(x$unmet - x$before))), 1e-9)
  excess <- function(x) max(x$unmet - x$before)
  expect_lt(worst(function(x) excess(x) - 2 * x$carry), -1e-9)
  expect_gt(worst(excess), 0)
  # At a COP of 2 or less that is one step of 0.01 kW
  cases <- random_unmet_cases(2000, cop = 2)
  expect_equal(worst(excess), 0.01)
})

test_that("with standing loss a slot counts its drop up to its demand", {
  # 4 kWh below a 5 kWh floor, losing 10 % per hour (0.4 kWh)
  unmet <- function(power, heat_demand, loss = 10) {
    get_tank_unmet_heat(
      power, heat_demand, 1, init = 4, Tcap = 5, SOCmin = 100, loss = loss
    )
  }
  # The loss on top of an unserved demand: the demand caps it
  expect_equal(unmet(0, 1), 1)
  # A demand served in part, the drop of 0.7 kWh within the demand of 1
  expect_equal(unmet(0.7, 1), 0.7)
  # A demand served in full, with the loss alone lowering the level
  expect_equal(unmet(1, 1), 0.4)
  expect_equal(unmet(0.1, 0.1), 0.1)
  # No demand, and a level that rises
  expect_equal(unmet(0, 0), 0)
  expect_equal(unmet(2, 1), 0)
  # A day without demand between two with it
  demand <- rep(c(0.05, 0, 0.05), each = 24)
  expect_equal(unmet(rep(0, 72), demand, loss = 1), demand)
})

test_that("a tank that holds nothing leaves unmet what is not served", {
  for (x in random_unmet_cases(200, Tcap = 0)) {
    expect_identical(x$unmet, x$before)
  }
  expect_equal(
    get_tank_unmet_heat(
      c(0, 0.5, 1, 0), c(2, 2, 2, 0), 2, init = 0, Tcap = 0, SOCmin = 0, loss = 1
    ),
    c(2, 1, 0, 0)
  )
})

test_that("a gap carried into slots without demand counts in the next with demand", {
  # 12 Wh of demand every other hour, all from below the floor, and 4 Wh of
  # standing loss per hour. At a COP of 4 a gap of 20 Wh is carried: 1.30.0
  # passed it mostly in the hours without demand.
  demand <- c(0.019, rep(c(0.012, 0), 100))
  n <- length(demand)
  unmet <- get_tank_unmet_heat(
    rep(0, n), demand, 4, init = 200, Tcap = 200, SOCmin = 100, loss = 0.002
  )
  before <- tank_unmet_heat_1_30(
    rep(0, n), demand, rep(4, n), 200, 1 - 0.002 / 100, 1, rep(0, n),
    Smin = 200, tol = 0.02
  )
  expect_lt(sum(before[demand > 0]), 0.4)
  expect_gt(sum(before), 2)
  expect_identical(unmet[demand == 0], rep(0, 100))
  # All of the demand is there, but for the gap still carried
  expect_lte(sum(unmet), sum(demand))
  expect_gte(sum(unmet), sum(demand) - 0.02)
})

test_that("`get_tank_unmet_heat()` follows its definition and validates its inputs", {
  # A 3 kWh tank with its floor at 1 kWh, emptied by 2 kW for 2 hours: the
  # first hour ends at the floor, the second needs 2 kWh more to stay there
  expect_equal(
    get_tank_unmet_heat(
      c(0, 0, 0), c(2, 2, 0), 3, init = 3, Tcap = 3, SOCmin = 100 / 3
    ),
    c(0, 2, 0)
  )
  # Below the floor, at 15 minutes: 1 kW out of an empty tank is 1 kW unmet,
  # and the backup heater covers it
  expect_equal(
    get_tank_unmet_heat(
      c(0, 0), 1, 3, init = 0, Tcap = 3, SOCmin = 50, time_resolution = 15
    ),
    c(1, 1)
  )
  expect_equal(
    get_tank_unmet_heat(
      c(0, 0), 1, 3, init = 0, Tcap = 3, SOCmin = 50, time_resolution = 15,
      backup = 1
    ),
    c(0, 0)
  )
  expect_error(get_tank_unmet_heat(0, 1, 3, init = 0, Tcap = -1, SOCmin = 0), "Tcap")
  expect_error(get_tank_unmet_heat(0, 1, 3, init = 0, Tcap = 3, SOCmin = 120), "SOCmin")
  expect_error(
    get_tank_unmet_heat(c(0, 0), 1, 3, init = 0, Tcap = 3, SOCmin = 0, backup = c(1, 1, 1)),
    "backup"
  )
})


# Solver failures --------------------------------------------------------------

test_that("`on_failure` turns a solver failure into an error", {
  d <- tank_data(days = 2)
  local_mocked_bindings(
    tank_solve_window = function(...) tank_failure("OSQP: mocked failure")
  )

  expect_error(
    add_tank_optimization(d, "cost", Tcap = 3, Pc = 3, on_failure = "error"),
    "2024-01-01 00:00:00 UTC \\(OSQP: mocked failure\\)"
  )

  # The default runs `flexible` there, with a message
  expect_message(
    P <- add_tank_optimization(d, "cost", Tcap = 3, Pc = 3),
    "solver failed"
  )
  expect_equal(as.numeric(P), d$flexible)

  expect_error(
    add_tank_optimization(d, "cost", Tcap = 3, Pc = 3, on_failure = "stop"),
    "on_failure"
  )
})


# Small tanks ------------------------------------------------------------------

test_that("a small tank on a day without demand solves", {
  # With the level in kWh next to powers in kW, OSQP stalled at its iteration
  # limit on this 0.58 kWh tank, on the window and on its soft retry, though
  # the window has a solution (flextools 1.18.1: "the solver failed on the
  # window starting at 2025-05-28 00:00:00 CEST (OSQP: maximum iterations
  # reached)"). With the level scaled to the band, the first solve converges.
  # Since 1.29.0 `add_tank_optimization()` leaves a tank without demand out of
  # the window, so this is the window itself, as it was solved until then.
  d <- small_tank_day()
  real_solve <- solve_osqp
  solves <- 0
  local_mocked_bindings(solve_osqp = function(...) {
    solves <<- solves + 1
    real_solve(...)
  })
  window <- list(
    G = d$production, L = d$static, Q = d$heat_demand, cop = d$cop,
    PI = d$price_imported, PE = d$price_exported,
    import_capacity = d$import_capacity, export_capacity = d$export_capacity,
    S0 = 0.58, Smin = 0, Smax = 0.58, Pc = 4, k = (1 - 0.5 / 100)^0.25,
    dt = 0.25, objective = "grid"
  )
  sol <- do.call(tank_solve_window, window)
  expect_equal(solves, 1)
  expect_equal(sol$status, "optimal")

  P <- sol$power
  expect_length(P, 96)
  expect_gte(min(P), 0)
  expect_lte(max(P), 4)
  level <- tank_path(P, d, init = 0.58, loss = 0.5, resolution = 15)
  expect_lte(max(level), 0.58 + 1e-3)
  expect_gte(min(level), 0)
  # The heat pump makes up the standing loss, in the PV surplus
  expect_gt(sum(P), 0)
  surplus <- d$production > d$static
  expect_gt(sum(P[surplus]), sum(P[!surplus]))

  # The run does not solve it, and the tank cools
  solves <- 0
  P <- do.call(add_tank_optimization, c(list(d, "grid", Tcap = 0.58), small_tank_args))
  expect_equal(solves, 0)
  expect_equal(as.numeric(P), rep(0, 96))
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, 96))
})

test_that("a window OSQP stalls on is solved again with a fixed step size", {
  # Half a kWh of heat over the day: without any, the window is not solved
  d <- small_tank_day(heat_demand = 0.5)
  real_solve <- solve_osqp
  calls <- list()
  local_mocked_bindings(solve_osqp = function(P, q, A, lb, ub, adaptive_rho = TRUE) {
    calls[[length(calls) + 1]] <<- adaptive_rho
    if (adaptive_rho) {
      return(list(result = list(status_message = "maximum iterations reached"), x = NULL))
    }
    real_solve(P, q, A, lb, ub, adaptive_rho = adaptive_rho)
  })
  P <- do.call(add_tank_optimization, c(list(d, "grid", Tcap = 0.58), small_tank_args))
  expect_equal(calls, list(TRUE, FALSE))
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, 96))

  # Any other failure is not retried
  calls <- list()
  local_mocked_bindings(solve_osqp = function(P, q, A, lb, ub, adaptive_rho = TRUE) {
    calls[[length(calls) + 1]] <<- adaptive_rho
    list(result = list(status_message = "primal infeasible"), x = NULL)
  })
  expect_error(
    do.call(add_tank_optimization, c(list(d, "grid", Tcap = 0.58), small_tank_args)),
    "OSQP: primal infeasible"
  )
  # The window, then its soft retry, each solved once
  expect_equal(calls, list(TRUE, TRUE))
})

test_that("the band check on a large tank scales with the tank", {
  # Synthetic days at a FLEX+ hospital's size: a 1312 kWh tank, a 1000 kW
  # compressor and a 500 kW backup heater. OSQP stops at a relative
  # accuracy, so on the second window the exact level of its solution ends
  # 0.085 kWh above the top (the hospital's own run: 0.078 kWh), and the
  # band check, at 0.001 kWh, failed it. The soft retry then stalled, as on
  # the hospital's run (flextools 1.19.3: "the solver failed on the window
  # starting at 2025-01-05 06:00:00 CET (OSQP: maximum iterations
  # reached)"). The check allows 1e-4 of the top, 0.13 kWh here, and every
  # window solves on its hard band.
  d <- hospital_tank_days()
  real_window <- tank_solve_window
  soft <- logical(0)
  local_mocked_bindings(tank_solve_window = function(...) {
    soft <<- c(soft, isTRUE(list(...)$soft))
    real_window(...)
  })
  P <- do.call(add_tank_optimization, c(list(d), hospital_tank_args))
  expect_false(any(soft))

  Tcap <- hospital_tank_args$Tcap
  expect_length(P, nrow(d))
  expect_gte(min(P), 0)
  expect_lte(max(P), hospital_tank_args$Pc)
  level <- tank_path(
    P, d,
    init = Tcap,
    loss = 0.5,
    resolution = 15,
    backup = attr(P, "backup_kw")
  )
  expect_lte(max(level), Tcap + 1e-4 * Tcap)
})

test_that("a heat pump of several MW is the same problem as a smaller one", {
  # With the level scaled and the powers in kW, OSQP failed on the hospital
  # at twice its size, a 2 MW heat pump with a 2624 kWh tank (flextools
  # 1.19.4: "the solver failed on the window starting at 2025-01-05 06:00:00
  # CET (OSQP: maximum iterations reached)"), and at ten times its size on
  # the first window ("OSQP: primal infeasible"). With the powers in units
  # of the compressor cap, every size solves on its hard band to the same
  # schedule, up to the rounding of the power.
  real_window <- tank_solve_window
  soft <- logical(0)
  local_mocked_bindings(tank_solve_window = function(...) {
    soft <<- c(soft, isTRUE(list(...)$soft))
    real_window(...)
  })
  scaled_run <- function(s) {
    d <- hospital_tank_days()
    for (col in c("static", "heat_demand", "flexible", "import_capacity", "export_capacity")) {
      d[[col]] <- s * d[[col]]
    }
    args <- hospital_tank_args
    for (arg in c("Tcap", "Pc", "Pb")) {
      args[[arg]] <- s * args[[arg]]
    }
    P <- do.call(add_tank_optimization, c(list(d), args))
    level <- tank_path(
      P, d,
      init = args$Tcap,
      loss = 0.5,
      resolution = 15,
      backup = attr(P, "backup_kw")
    )
    expect_lte(max(level), args$Tcap * (1 + 1e-4))
    expect_lte(max(P), args$Pc)
    P
  }
  P1 <- scaled_run(1)
  for (s in c(2, 10)) {
    P <- scaled_run(s)
    expect_lte(max(abs(as.numeric(P) / s - as.numeric(P1))), 0.01 + 1e-9, label = paste("x", s))
  }
  expect_false(any(soft))
})

test_that("the scaled level gives the schedule the level in kWh gave", {
  # Every window of the pinned runs, solved with the level scaled to the band
  # and in kWh, with the power in kW, as up to flextools 1.18.1 (`level_unit =
  # 1`, `power_unit = 1`), unrounded
  real_window <- tank_solve_window
  windows <- list()
  local_mocked_bindings(tank_solve_window = function(...) {
    windows[[length(windows) + 1]] <<- list(...)
    real_window(...)
  })
  cases <- tank_golden_cases()
  # The 3 kWh tank on the day without demand is not solved since 1.29.0: the
  # same day with a little demand takes its place here
  cases$small_day_3kwh <- list(
    small_tank_day(heat_demand = 0.5),
    cases$small_day_3kwh[[2]]
  )
  for (key in names(cases)) {
    n_before <- length(windows)
    run_tank_case(cases[[key]])
    names(windows)[seq(n_before + 1, length(windows))] <-
      paste(key, seq_len(length(windows) - n_before))
  }

  compared <- 0
  for (key in names(windows)) {
    args <- windows[[key]]
    old <- do.call(real_window, c(args, list(level_unit = 1, power_unit = 1)))
    new <- do.call(real_window, args)
    if (is.null(old$power)) {
      # A window with no schedule in the band, solved again with the soft floor
      expect_null(new$power, label = key)
      next
    }
    # OSQP stops within 1e-6 of the optimum, but not every solve gets there:
    # with the level in kWh, the combined objective on the 30 kWh tank stopped
    # 1.7e-5 kW off it (the scaled level, 1e-7), and on the soft floor, whose
    # price dwarfs the grid term, both stop up to 1e-4 kW off it. With the
    # end shortfall priced apart from the floor (flextools 1.23.0), the two
    # formulations of the combined soft window `peak_soft_w05 2` stop 1.6e-5
    # kW apart. Without the end condition (flextools 1.27.0), the two
    # formulations of the small tank's first window stop 4e-6 kW apart.
    tol <- if (isTRUE(args$soft)) {
      2e-5
    } else if (startsWith(key, "evening_w05_30") || startsWith(key, "small_day_3kwh")) {
      2e-5
    } else {
      1e-6
    }
    diff <- max(abs(c(new$power - old$power, new$backup - old$backup)))
    expect_lt(diff, tol, label = paste(key, "power difference"))
    compared <- compared + 1
  }
  expect_gte(compared, length(cases))
})

test_that("runs that solved before the level was scaled are unchanged", {
  # Pinned from flextools 1.18.1, and pinned again from 1.27.0, which dropped
  # the tank's end-of-window target (every case but the two that start at
  # `SOCini = 0` changed). `small_day_3kwh`, the one case without heat demand,
  # is pinned again from 1.29.0, which leaves its tank idle (0 kW all day,
  # where it made up its standing loss in the PV surplus). Rounding to 2 decimals tracks the
  # unrounded level, and on these fixtures with round numbers some slots land
  # exactly half a step from both neighbours: there a difference of 1e-15 kW
  # in the solution (see above) moves the slot by one step.
  golden <- readRDS(test_path("golden-tank-schedules.rds"))
  cases <- tank_golden_cases()
  expect_setequal(names(golden), names(cases))
  ties <- c("evening_w05_3", "evening_ramp", "peak_backup_grid", "peak_backup_w05")
  for (key in names(cases)) {
    P <- run_tank_case(cases[[key]])
    if (key %in% ties) {
      for (part in list(NULL, "backup_kw", "unmet_heat_kw")) {
        x <- if (is.null(part)) as.numeric(P) else attr(P, part)
        y <- if (is.null(part)) as.numeric(golden[[key]]) else attr(golden[[key]], part)
        expect_lte(max(abs(x - y)), 0.01 + 1e-9, label = paste(key, part))
      }
    } else {
      expect_equal(P, golden[[key]], tolerance = 1e-6, label = key)
    }
  }
})

test_that("without a gas backup the runs of 1.19.5 are unchanged", {
  # Pinned from flextools 1.19.5, before the gas backup, and again from 1.27.0
  # (see above, also for `small_day_3kwh`; the file keeps its name): `Pg = NULL` and
  # `Pg = 0` give exactly those results, with no `gas_backup_kw` attribute.
  # The slots on a rounding tie (see below) may move by one step elsewhere.
  golden <- readRDS(test_path("golden-tank-schedules-1.19.5.rds"))
  cases <- tank_golden_cases()
  expect_setequal(names(golden), names(cases))
  ties <- c("evening_w05_3", "evening_ramp", "peak_backup_grid", "peak_backup_w05")
  for (key in names(cases)) {
    for (Pg in list(NULL, 0)) {
      args <- cases[[key]][[2]]
      args["Pg"] <- list(Pg)
      P <- run_tank_case(list(cases[[key]][[1]], args))
      expect_null(attr(P, "gas_backup_kw"))
      expect_setequal(names(attributes(P)), names(attributes(golden[[key]])))
      if (key %in% ties) {
        for (part in list(NULL, "backup_kw", "unmet_heat_kw")) {
          x <- if (is.null(part)) as.numeric(P) else attr(P, part)
          y <- if (is.null(part)) as.numeric(golden[[key]]) else attr(golden[[key]], part)
          expect_lte(max(abs(x - y)), 0.01 + 1e-9, label = paste(key, part))
        }
      } else {
        expect_equal(P, golden[[key]], tolerance = 1e-9, label = key)
      }
    }
  }
})

test_that("without a house the runs of 1.20.0 are unchanged", {
  # Pinned from flextools 1.20.0, before the house, and again from 1.27.0
  # (see above, also for `small_day_3kwh`; the file keeps its name): `Hcap` and `Hloss` left
  # out or `NULL` give exactly those results, with no house attribute.
  golden <- readRDS(test_path("golden-tank-schedules-1.20.0.rds"))
  cases <- tank_golden_cases()
  cases$peak_gas_grid <- list(peak_data(), list("grid", Tcap = 3, Pc = 1, Pg = 3))
  cases$peak_gas_cost <- list(peak_data(), list("cost", Tcap = 3, Pc = 1, Pg = 3))
  expect_setequal(names(golden), names(cases))
  # As above, the slots on a rounding tie may move by one step on another
  # platform
  ties <- c("evening_w05_3", "evening_ramp", "peak_backup_grid", "peak_backup_w05")
  for (key in names(cases)) {
    args <- cases[[key]][[2]]
    args["Hcap"] <- list(NULL)
    args["Hloss"] <- list(NULL)
    for (P in list(run_tank_case(cases[[key]]), run_tank_case(list(cases[[key]][[1]], args)))) {
      expect_null(attr(P, "house_heat_kw"))
      expect_null(attr(P, "house_level_kwh"))
      if (key %in% ties) {
        expect_identical(names(attributes(P)), names(attributes(golden[[key]])))
        for (part in list(NULL, "backup_kw", "unmet_heat_kw")) {
          x <- if (is.null(part)) as.numeric(P) else attr(P, part)
          y <- if (is.null(part)) as.numeric(golden[[key]]) else attr(golden[[key]], part)
          expect_lte(max(abs(x - y)), 0.01 + 1e-9, label = paste(key, part))
        }
      } else {
        expect_identical(P, golden[[key]], label = key)
      }
    }
  }
})


# Grid capacity under "cost" ---------------------------------------------------

# Three days of 15 minutes: 2 kW of heat at a COP of 3 from a 20 kWh tank and
# a 4 kW compressor, next to 10 kW of static load against a 14 kW import
# capacity, and 15 kW on the first evening from 18:00 to midnight: 6 kWh over
# the capacity before the heat pump runs, 10 kWh with its 4 kWh for the
# evening's heat.
breach_tank_data <- function() {
  datetime <- seq(as.POSIXct("2024-01-01", tz = "UTC"), by = "15 min", length.out = 96 * 3)
  h <- (seq_along(datetime) - 1) / 4
  tibble(
    datetime = datetime,
    production = 0,
    static = ifelse(h >= 18 & h < 24, 15, 10),
    heat_demand = 2,
    cop = 3,
    flexible = 2 / 3,
    import_capacity = 14,
    export_capacity = Inf,
    price_imported = ifelse(h %% 24 < 6, 0.1, 0.3),
    price_exported = 0
  )
}
breach_tank_run <- function(d) {
  suppressMessages(add_tank_optimization(
    d, "cost",
    Tcap = 20, Pc = 4, SOCmin = 0, SOCmax = 100, SOCini = 100
  ))
}

test_that("a full tank is drawn during a breach, and no window refills it", {
  # Up to flextools 1.22.1 the end-of-window shortfall shared the comfort
  # floor's price, so the tank stayed full and the compressor ran through the
  # breach. Up to 1.26.0 every window had to end back at `SOCini`, so the next
  # day refilled the tank to 20 kWh. With the band alone, the tank serves the
  # breach and the windows after it run on what they need.
  d <- breach_tank_data()
  P <- as.numeric(breach_tank_run(d))
  breach <- seq(18 * 4 + 1, 24 * 4)
  level <- tank_path(P, d, init = 20, resolution = 15)
  expect_lte(sum(P[breach]) / 4, 0.01)
  expect_equal(sum(pmax(d$static + P - 14, 0)[1:96]) / 4, 6, tolerance = 1e-2)
  expect_lte(max((d$static + P)[-breach]), 14 + 1e-6)
  # The tank ends every window empty, and the heat balance closes
  expect_lte(max(abs(level[c(97, 193, 289)])), 0.01)
  expect_gte(min(level), -0.01)
  expect_equal(attr(breach_tank_run(d), "unmet_heat_kw"), rep(0, 288))
  expect_equal(tank_balance_gap(P, d, init = 20, resolution = 15), 0, tolerance = 1e-9)
})


# ramp ------------------------------------------------------------------------

# Two days of 15 minutes under hourly prices: within each hour every slot
# costs the same, so the LP is free to split the hour's heat between full
# power and off. A 10 kWh tank behind a 3 kW heat pump at COP 3.
ramp_data <- function() {
  n <- 96 * 2
  h <- (seq_len(n) - 1) %/% 4
  tibble(
    datetime = as.POSIXct("2025-01-16", tz = "UTC") + 900 * (seq_len(n) - 1),
    production = 0,
    static = 0,
    heat_demand = 2 + 1.5 * cos(2 * pi * (h %% 24) / 24),
    cop = 3,
    flexible = 1,
    price_imported = round(
      0.29 + 0.04 * sin(2 * pi * (h %% 24 - 7) / 24) + 0.01 * sin(2.7 * h),
      3
    ),
    price_exported = 0
  )
}
ramp_hours <- function() (seq_len(96 * 2) - 1) %/% 4
# Hours whose four slots are not at one power (beyond the rounding)
uneven_hours <- function(P) {
  sum(tapply(P, ramp_hours(), function(x) max(x) - min(x)) > 0.05)
}

test_that("ramp smooths the heat pump within flat-price hours", {
  d <- ramp_data()
  run <- function(...) {
    add_tank_optimization(d, "cost", Tcap = 10, Pc = 3, loss = 1, ...)
  }
  P0 <- run()
  P <- run(ramp = 0.002)
  # The LP splits hours between full power and off; the ramp evens them
  expect_gte(uneven_hours(P0), 8)
  expect_lte(uneven_hours(P), uneven_hours(P0) / 2)
  expect_lt(sum(abs(diff(P))), 0.75 * sum(abs(diff(P0))))
  # The same heat, nothing unmet, within the band, at almost the same cost
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, nrow(d)))
  level <- tank_path(as.numeric(P), d, init = 10, loss = 1, resolution = 15)
  expect_gte(min(level), -0.01)
  expect_lte(max(level), 10 + 0.01)
  cost <- function(P) sum(P * d$price_imported) / 4
  expect_lt(cost(P) / cost(P0) - 1, 0.002)
  expect_gte(cost(P), cost(P0) - 1e-9)
  # 0 is the LP as it was
  expect_identical(run(ramp = 0), P0)
})

test_that("ramp also smooths a cost run with lambda, on OSQP", {
  d <- ramp_data()
  run <- function(...) {
    add_tank_optimization(
      d, "cost", Tcap = 10, Pc = 3, loss = 1, lambda = 1e-4, ...
    )
  }
  P0 <- run()
  P <- run(ramp = 0.002)
  expect_lt(sum(abs(diff(P))), sum(abs(diff(P0))))
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, nrow(d)))
})

test_that("ramp is checked and applies to the cost objective only", {
  d <- ramp_data()
  expect_error(
    add_tank_optimization(d, "cost", Tcap = 10, Pc = 3, ramp = -1),
    "ramp"
  )
  expect_error(
    add_tank_optimization(d, "cost", Tcap = 10, Pc = 3, ramp = NA_real_),
    "ramp"
  )
  for (objective in list("grid", 0.5)) {
    expect_error(
      add_tank_optimization(d, objective, Tcap = 10, Pc = 3, ramp = 0.002),
      "applies to `opt_objective = \"cost\"` only"
    )
  }
})


# minimize_grid_congestion ---------------------------------------------------------------

test_that("minimize_grid_congestion = \"peak\" spreads the tank's import miss evenly", {
  # Hourly: 10 kW of static load from 16:00 to 20:00 against a 10.5 kW
  # capacity, with 6 kW of heat from 17:00 to 19:00 that a 3 kWh tank cannot
  # hold. The heat pump has to miss the capacity, by the same kWh either way.
  heat_demand <- rep(1, 24)
  heat_demand[18:20] <- 6
  d <- tank_data(heat_demand = heat_demand, flexible = 3)
  d$price_imported <- 0.2
  d$static[17:21] <- 10
  d$import_capacity <- 10.5
  run <- function(minimize_grid_congestion) {
    suppressMessages(add_tank_optimization(
      d, "cost", Tcap = 3, Pc = 3, minimize_grid_congestion = minimize_grid_congestion
    ))
  }
  over <- function(P) pmax(d$static + as.numeric(P) - d$import_capacity, 0)
  P_volume <- run("volume")
  P_peak <- run("peak")
  expect_equal(sum(over(P_peak)), sum(over(P_volume)), tolerance = 0.02)
  # The 3.5 kWh missed over the three hours of the peak: 1.17 kW in each
  expect_equal(max(over(P_peak)), 3.5 / 3, tolerance = 0.02)
  expect_lt(max(over(P_peak)), max(over(P_volume)))
  expect_equal(attr(P_peak, "unmet_heat_kw"), rep(0, 24))

  # Without a missed capacity, "peak" changes nothing
  d$import_capacity <- 20
  expect_identical(run("peak"), run("volume"))
  expect_error(
    add_tank_optimization(d, "cost", Tcap = 3, Pc = 3, minimize_grid_congestion = "short"),
    "minimize_grid_congestion"
  )
})


# The soft pass's unmet heat cap ----------------------------------------------

# Two stores behind a 2 kW compressor, one day of 15 minutes under a 3 kW
# import capacity that a 2.5 kW household load leaves 0.5 kW of. The static
# schedule (1 kW to each store) serves both demands but misses the capacity
# in every slot, so the hard solve fails and the window goes to the soft
# pass, with slack on the import capacity.
soft_two_store_data <- function() {
  n <- 96
  h <- (seq_len(n) - 1) %/% 4
  tibble(
    datetime = as.POSIXct("2025-01-16", tz = "UTC") + 900 * (seq_len(n) - 1),
    production = 0,
    static = 2.5,
    heat_demand_dhw = ifelse(h %in% 18:19, 2.4, 0.3),
    cop_dhw = 2.5,
    flexible_dhw = 1,
    heat_demand_sh = 3,
    cop_sh = 3.5,
    flexible_sh = 1,
    price_imported = ifelse(h < 6, 0.1, 0.3),
    price_exported = 0,
    import_capacity = 3,
    export_capacity = Inf
  )
}

soft_run <- function(d, ...) {
  messages <- character(0)
  P <- withCallingHandlers(
    add_tank_optimization(
      d, "cost",
      Tcap = c(2, 10), Pc = 2, loss = 1, stores = c("dhw", "sh"), ...
    ),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  soft <- grep("solved with the soft floor", messages, value = TRUE)
  list(
    P = P,
    unmet = sum(unlist(attr(P, "unmet_heat_kw"))) / 4,
    soft = soft,
    cap = as.numeric(sub(".*at most ([0-9.]+) kWh.*", "\\1", soft))
  )
}

test_that("the soft pass holds unmet heat to the least, with ramp and peak rows", {
  # Up to 1.28.0 the cap on the unmet heat went to the last row of the
  # problem, which the ramp and the peak term had become: the unmet heat was
  # free and uncapped, and the cost LP served the demand with it.
  d <- soft_two_store_data()
  # The static schedule serves both stores: no unmet heat to be had
  expect_true(all(d$cop_dhw * d$flexible_dhw >= d$heat_demand_dhw))
  expect_true(all(d$cop_sh * d$flexible_sh >= d$heat_demand_sh))
  base <- soft_run(d)
  for (args in list(
    list(ramp = 0.002),
    list(minimize_grid_congestion = "peak"),
    list(ramp = 0.002, minimize_grid_congestion = "peak")
  )) {
    run <- do.call(soft_run, c(list(d), args))
    label <- paste(names(args), collapse = " + ")
    # The window went to the soft pass, and says so once
    expect_length(run$soft, 1)
    expect_match(run$soft, "2025-01-16 00:00:00 UTC")
    # Its unmet heat is at most the least any schedule leaves, which is
    # (near) none here
    expect_lte(run$unmet, run$cap + 0.02, label = label)
    expect_lte(run$unmet, 0.05, label = label)
    expect_equal(run$unmet, base$unmet, tolerance = 0.05, label = label)
    # The heat pump runs: the demand is served with electricity
    expect_gt(sum(run$P) / 4, 0.9 * sum(base$P) / 4, label = label)
  }
})

test_that("the soft pass holds unmet heat to the least when some is unavoidable", {
  # The hot-water peak beyond what the compressor and the 2 kWh tank give
  d <- soft_two_store_data()
  d$static <- 0.5
  d$heat_demand_dhw[d$heat_demand_dhw > 1] <- 7
  d$cop_dhw <- 1.5
  base <- soft_run(d)
  run <- soft_run(d, ramp = 0.002)
  expect_length(run$soft, 1)
  expect_gt(run$cap, 1)
  expect_lte(run$unmet, run$cap + 0.02)
  expect_equal(run$unmet, base$unmet, tolerance = 0.02)
  expect_equal(sum(run$P), sum(base$P), tolerance = 0.01)
})


# Stores without heat demand in the window -------------------------------------

test_that("a tank without heat demand in the window is not charged", {
  # PV surplus from late morning to the evening, also above the export
  # capacity, and a negative import price before 06:00: none of it charges a
  # tank with no heat to deliver
  d <- small_tank_day()
  expect_true(any(d$production > d$static))
  d$export_capacity <- 3
  expect_true(any(d$production - d$static > d$export_capacity))
  d$price_imported[1:24] <- -0.1
  for (objective in list("grid", "cost", 0.5)) {
    for (loss in c(0, 0.5)) {
      P <- expect_silent(add_tank_optimization(
        d, objective,
        Tcap = 3, Pc = 4, Pb = 2, SOCini = 60, loss = loss, on_failure = "error"
      ))
      label <- paste(objective, loss)
      expect_identical(as.numeric(P), rep(0, 96), label = label)
      expect_identical(attr(P, "backup_kw"), rep(0, 96), label = label)
      expect_identical(attr(P, "unmet_heat_kw"), rep(0, 96), label = label)
      # The level only loses its standing loss, and stays put without one
      expect_equal(
        tank_path(P, d, init = 1.8, loss = loss, resolution = 15),
        1.8 * (1 - loss / 100)^((0:96) / 4),
        tolerance = 1e-12,
        label = label
      )
    }
  }
})

test_that("a partly full tank without demand or surplus does not stop the run", {
  # Up to flextools 1.28.1 OSQP stalled on this window and on its soft retry
  # with the tank between 25 % and 75 % full ("Error: the solver failed on the
  # window starting at 2025-07-01 00:00:00 UTC (OSQP: maximum iterations
  # reached)"), though its optimum is no power all day
  d <- idle_stall_day()
  for (SOCini in c(25, 40, 50, 60, 75, 90, 98)) {
    P <- expect_silent(add_tank_optimization(
      d, "grid",
      Tcap = 3.5, Pc = 20, SOCini = SOCini, loss = 0.1,
      minimize_grid_congestion = "peak", on_failure = "error"
    ))
    expect_identical(as.numeric(P), rep(0, 96), label = paste("from", SOCini, "%"))
  }
})

test_that("a run with no heat demand in any store never calls the solver", {
  local_mocked_bindings(tank_solve_window = function(...) stop("the solver was called"))
  d <- two_store_days(space = c(0, 0), dhw = c(0, 0))
  # An import capacity the static load is above all day: nothing to report,
  # the heat pump has no part in it
  d$import_capacity <- 1
  for (objective in list("grid", "cost", 0.5)) {
    P <- expect_silent(add_tank_optimization(
      d, objective,
      Tcap = c(8, 4), Pc = 3, stores = c("space", "dhw"), loss = c(0, 1),
      Pb = c(2, NA), on_failure = "error"
    ))
    expect_identical(as.numeric(P), rep(0, 48))
    expect_named(
      attributes(P), c("power_kw", "level_kwh", "backup_kw", "unmet_heat_kw"),
      ignore.order = TRUE
    )
    expect_identical(attr(P, "power_kw"), list(space = rep(0, 48), dhw = rep(0, 48)))
    expect_identical(attr(P, "backup_kw"), list(space = rep(0, 48), dhw = rep(0, 48)))
    expect_equal(attr(P, "level_kwh")$space, rep(8, 48))
    expect_equal(attr(P, "level_kwh")$dhw, round(4 * 0.99^(0:47), 2))
  }
  # With demand it is called
  d <- two_store_days(space = c(0, 1), dhw = c(0, 0))
  expect_error(
    add_tank_optimization(d, "grid", Tcap = c(8, 4), Pc = 3, stores = c("space", "dhw")),
    "the solver was called"
  )
})

test_that("with one store idle, the other is optimised as if it were alone", {
  # A day without space heating and with hot water, with surplus at noon. The
  # same with an import capacity that only the soft pass can take.
  day <- two_store_days(space = 0, dhw = 1)
  capped <- two_store_days(space = 0, dhw = 1)
  capped$import_capacity <- 2.2
  # The idle store's own static schedule widens no slack
  capped$flexible_space <- 1
  for (d in list(day, capped)) {
    for (objective in list("grid", "cost", 0.5)) {
      for (stores in list(c("space", "dhw"), c("dhw", "space"))) {
        Tcap <- c(space = 8, dhw = 4)[stores]
        Pb <- c(space = 2, dhw = 1)[stores]
        both <- suppressMessages(add_tank_optimization(
          d, objective,
          Tcap = unname(Tcap), Pc = 2.5, Pb = unname(Pb), SOCini = 50, loss = 0.5,
          stores = stores, on_failure = "error"
        ))
        alone <- suppressMessages(add_tank_optimization(
          d, objective,
          Tcap = 4, Pc = 2.5, Pb = 1, SOCini = 50, loss = 0.5,
          stores = "dhw", on_failure = "error"
        ))
        expect_gt(sum(alone), 0)
        expect_identical(as.numeric(both), as.numeric(alone))
        for (part in names(attributes(alone))) {
          expect_identical(attr(both, part)$dhw, attr(alone, part)$dhw, label = part)
          expect_named(attr(both, part), stores)
        }
        expect_identical(attr(both, "power_kw")$space, rep(0, 24))
        expect_identical(attr(both, "backup_kw")$space, rep(0, 24))
        expect_equal(attr(both, "level_kwh")$space, round(4 * 0.995^(0:23), 2))
      }
    }
  }
})

test_that("each window has its own idle stores, and the levels carry over", {
  # Hot water every day; space heating on the first and the third
  d <- two_store_days(space = c(1, 0, 1), dhw = c(1, 1, 1))
  real_window <- tank_solve_window
  solved <- integer(0)
  local_mocked_bindings(tank_solve_window = function(...) {
    solved <<- c(solved, NCOL(list(...)$Q))
    real_window(...)
  })
  P <- add_tank_optimization(
    d, "grid",
    Tcap = c(8, 4), Pc = 3, stores = c("space", "dhw"), loss = 0.5, on_failure = "error"
  )
  expect_equal(solved, c(2, 1, 2))
  space <- attr(P, "power_kw")$space
  expect_identical(space[25:48], rep(0, 24))
  expect_gt(sum(space[1:24]), 0)
  expect_gt(sum(space[49:72]), 0)
  for (store in c("space", "dhw")) {
    expect_equal(
      attr(P, "level_kwh")[[store]],
      get_tank_level(
        attr(P, "power_kw")[[store]],
        d[[paste0("heat_demand_", store)]],
        d[[paste0("cop_", store)]],
        init = c(space = 8, dhw = 4)[[store]],
        loss = 0.5
      )
    )
    expect_equal(attr(P, "unmet_heat_kw")[[store]], rep(0, 72))
  }
})

test_that("an idle store stays off where the solver fails, or only for its window", {
  d <- two_store_days(space = 0, dhw = 1)
  d$flexible_space <- 0.5
  local_mocked_bindings(tank_solve_window = function(...) tank_failure("made to fail"))
  P <- suppressMessages(add_tank_optimization(
    d, "grid", Tcap = c(8, 4), Pc = 3, stores = c("space", "dhw"), SOCini = 50
  ))
  expect_identical(attr(P, "power_kw")$space, rep(0, 24))
  expect_gt(sum(attr(P, "power_kw")$dhw), 0)

  # The slots past `flex_window_hours` are not optimised: they run `flexible`,
  # also after an idle window
  one <- tank_data(heat_demand = rep(c(0, 1), each = 12), flexible = 0.5)
  P <- expect_silent(add_tank_optimization(
    one, "grid", Tcap = 10, Pc = 3, SOCini = 20, flex_window_hours = 12
  ))
  expect_equal(as.numeric(P), rep(c(0, 0.5), each = 12))
})

test_that("an idle tank cools below its floor, and the next demand brings it back", {
  # A 10 kWh tank with its floor at 4 kWh and a standing loss of 0.5 %/h: five
  # days without demand from 4.1 kWh, then 3 kW of heat all day
  n_idle <- 5 * 96
  d <- tank_data(
    days = 6, resolution = 15, cop = 3.5, static = 3,
    heat_demand = rep(c(0, 3), c(n_idle, 96)),
    flexible = rep(c(0, 3 / 3.5), c(n_idle, 96))
  )
  idle <- seq_len(n_idle)
  start <- 4.1 * 0.995^(n_idle / 4)
  for (objective in list("grid", "cost", 0.5)) {
    run <- function(Pc) {
      messages <- character(0)
      P <- withCallingHandlers(
        add_tank_optimization(
          d, objective,
          Tcap = 10, Pc = Pc, SOCmin = 40, SOCini = 41, loss = 0.5, on_failure = "error"
        ),
        message = function(m) {
          messages <<- c(messages, conditionMessage(m))
          invokeRestart("muffleMessage")
        }
      )
      expect_identical(as.numeric(P[idle]), rep(0, n_idle))
      level <- tank_path(P, d, init = 4.1, loss = 0.5, resolution = 15)
      expect_equal(level[n_idle + 1], start, tolerance = 1e-12)
      # The tank loses 4 - start kWh from below its floor, but no demand goes
      # unserved: none of it is unmet heat, and no message says so
      expect_lt(start, 4 - 1.5)
      expect_identical(attr(P, "unmet_heat_kw"), rep(0, n_idle + 96))
      expect_false(any(grepl("unmet_heat_kw", messages)))
      list(P = P[-idle], level = level[-idle][-1], soft = sum(grepl("soft floor", messages)))
    }
    # A compressor that refills the floor in one slot does so in the first,
    # on the hard band
    wide <- run(20)
    expect_equal(wide$soft, 0)
    expect_gte(min(wide$level), 4 - 0.02)
    expect_gt(wide$P[1], 2)
    # One that cannot runs at its cap until it has: the window is solved with
    # the soft floor
    narrow <- run(2)
    expect_equal(narrow$soft, 1)
    expect_equal(narrow$P[1], 2)
    expect_lt(narrow$level[1], 4)
    expect_gte(min(narrow$level[-1]), 4 - 0.02)
  }
})

test_that("a tank with a house is idle only where the house may hold no heat", {
  # Demand on the third day only. On the first, no demand comes within the
  # house's horizon of 24 hours: the house may hold no heat and the tank has
  # none to deliver. On the second the house may be heated for the third.
  d <- tank_data(days = 3, heat_demand = rep(c(0, 2), c(48, 24)), flexible = rep(c(0, 2 / 3), c(48, 24)))
  real_window <- tank_solve_window
  starts <- numeric(0)
  local_mocked_bindings(tank_solve_window = function(...) {
    starts <<- c(starts, sum(list(...)$Q))
    real_window(...)
  })
  P <- add_tank_optimization(
    d, "cost",
    Tcap = 5, Pc = 2, Hcap = 10, Hloss = 1, SOCini = 60, loss = 1, on_failure = "error"
  )
  expect_equal(starts, c(0, 48))
  expect_identical(as.numeric(P[1:24]), rep(0, 24))
  expect_identical(attr(P, "house_heat_kw")[1:24], rep(0, 24))
  expect_identical(attr(P, "house_level_kwh")[1:24], rep(0, 24))
  expect_equal(
    tank_path(P, tank_side(P, d), init = 3, loss = 1)[1:25],
    3 * 0.99^(0:24)
  )
  expect_equal(attr(P, "unmet_heat_kw"), rep(0, 72))
})

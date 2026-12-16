# How each component spends its flexibility on a grid capacity the window
# cannot meet. The first part pins the default behaviour on one fixture (see
# helper-capacity-order.R): these results must not move.

quietly <- function(x) suppressWarnings(suppressMessages(x))

order_battery <- function(opt_data, objective, power = 20, ...) {
  quietly(add_battery_optimization(
    opt_data, objective,
    Bcap = 40, Bc = power, Bd = power, SOCini = 80,
    window_start_hour = 12, ...
  ))
}

# Default behaviour -------------------------------------------------------

test_that("default: battery grid meets the capacity in the first slots of a miss", {
  opt_data <- order_data()
  # 50 kW clears any step, so the 32 kWh run out in chronological order: the
  # first slots end at the capacity and the last ones keep their full height
  over0 <- order_over(opt_data)
  over <- order_over(opt_data, order_battery(opt_data, "grid", power = 50))
  expect_equal(order_summary(over), c(kwh = 70.03, peak = 39.81), tolerance = 1e-4)
  expect_equal(over[order_peak[1:6]], rep(0, 6), tolerance = 1e-3)
  expect_equal(over[order_peak[8:16]], over0[order_peak[8:16]], tolerance = 1e-4)
})

test_that("default: battery grid levels a miss beyond the battery's power", {
  # 20 kW cannot clear the 39.81 kW step, so the re-pack would leave the
  # battery's box and is dropped: the solver's levelled answer stands
  opt_data <- order_data()
  over <- order_over(opt_data, order_battery(opt_data, "grid"))
  expect_equal(order_summary(over), c(kwh = 70.03, peak = 21.134), tolerance = 1e-4)
})

test_that("default: battery grid idles in a window without room to recharge", {
  # Every window ends at `SOCini`, and the rest of day 2 is at the capacity
  opt_data <- order_data()
  B <- quietly(add_battery_optimization(
    opt_data, "grid", Bcap = 40, Bc = 20, Bd = 20, SOCini = 80
  ))
  expect_equal(
    order_summary(order_over(opt_data, B)),
    c(kwh = 102.03, peak = 39.81),
    tolerance = 1e-4
  )
})

test_that("default: battery capacity spends its energy in chronological order", {
  opt_data <- order_data()
  over0 <- order_over(opt_data)
  over <- order_over(opt_data, order_battery(opt_data, "capacity", power = 50))
  expect_equal(order_summary(over), c(kwh = 70.03, peak = 39.81), tolerance = 1e-4)
  expect_equal(over[order_peak[1:5]], rep(0, 5), tolerance = 1e-3)
  expect_equal(over[order_peak[8:15]], over0[order_peak[8:15]], tolerance = 1e-4)
})

test_that("default: battery weights idle in a window that misses the capacity", {
  # The import box stops at the capacity, so the QP has no solution
  opt_data <- order_data()
  for (w in c(0.1, 0.5, 0.9)) {
    for (power in c(20, 50)) {
      expect_equal(
        order_summary(order_over(opt_data, order_battery(opt_data, w, power))),
        c(kwh = 102.03, peak = 39.81),
        tolerance = 1e-4
      )
    }
  }
})

test_that("default: battery cost removes the kWh, and the highest step with \"peak\"", {
  opt_data <- order_data()
  volume <- order_over(opt_data, order_battery(opt_data, "cost"))
  peak <- order_over(
    opt_data,
    order_battery(opt_data, "cost", minimize_grid_congestion = "peak")
  )
  expect_equal(sum(volume) / 4, 70.03, tolerance = 1e-4)
  expect_equal(order_summary(peak), c(kwh = 70.03, peak = 21.134), tolerance = 1e-4)
})

test_that("default: demand grid and capacity take the load off the highest steps", {
  for (dip in c(FALSE, TRUE)) {
    opt_data <- order_demand_data(dip)
    for (objective in list("grid", "capacity", 1)) {
      over <- order_over(opt_data, quietly(optimize_demand(opt_data, objective)))
      expect_equal(
        order_summary(over),
        c(kwh = 127.03, peak = 41.12),
        tolerance = 1e-3
      )
    }
  }
})

test_that("default: demand cost leaves load above a capacity it could meet", {
  # The price alone decides, within the original profile's own excess
  opt_data <- order_demand_data()
  over <- order_over(opt_data, quietly(optimize_demand(opt_data, "cost")))
  expect_equal(order_summary(over), c(kwh = 135.78, peak = 49.81), tolerance = 1e-3)
})

test_that("default: demand weights let a low price hold the highest step", {
  opt_data <- order_demand_data(dip = TRUE)
  over <- order_over(opt_data, quietly(optimize_demand(opt_data, 0.1)))
  expect_equal(order_summary(over), c(kwh = 127.03, peak = 49.81), tolerance = 1e-3)
})

test_that("default: smart charging setpoints drop energy before the capacity", {
  # The breach is the rest of the site's. The cars have the night to charge,
  # yet the cost and the weights plan the whole window at `energy_min`.
  opt_data <- order_data()
  energy <- function(objective, energy_min) {
    setpoint <- quietly(smart_charging(
      order_sessions(), opt_data, objective, "none", 1, 12,
      energy_min = energy_min
    ))$setpoints$Fleet
    expect_equal(max(order_over(opt_data, setpoint)), 39.81, tolerance = 1e-4)
    sum(setpoint) / 4
  }
  for (objective in list("cost", 0.5)) {
    expect_equal(energy(objective, 1), 80, tolerance = 2e-3)
    expect_equal(energy(objective, 0.5), 40, tolerance = 2e-3)
  }
  expect_equal(energy("grid", 0.5), 80, tolerance = 2e-3)
})

test_that("default: smart charging cost charges above the capacity where it is cheap", {
  opt_data <- order_data()
  opt_data$price_imported[order_day == 2 & order_h >= 17 & order_h < 18] <- 0.05
  over <- function(objective) {
    order_over(opt_data, quietly(smart_charging(
      order_sessions(), opt_data, objective, "none", 1, 12
    ))$setpoints$Fleet)
  }
  expect_equal(order_summary(over("grid")), c(kwh = 102.03, peak = 39.81), tolerance = 1e-3)
  expect_equal(max(over("cost")), 44, tolerance = 1e-3)
  expect_gt(sum(over("cost")) / 4, 102.03 + 40)
})

test_that("default: V2G holds a miss at the lowest level the cars sustain", {
  opt_data <- order_data()
  sessions <- order_sessions()
  sessions$BatteryCapacity <- 60
  for (objective in list("grid", 0.5, "cost")) {
    over <- order_over(opt_data, quietly(smart_v2g(
      sessions, opt_data, objective, 1, 12,
      soc_final_min = 80, soc_max = 100
    ))$setpoints$Fleet)
    expect_equal(order_summary(over), c(kwh = 38.05, peak = 10.31), tolerance = 5e-3)
  }
  # Under "capacity" they discharge nothing: the plan that discharges also
  # keeps some of their own charge above the capacity at 17:00, so it is
  # dropped for the one that only adds nothing to the breach
  over <- order_over(opt_data, quietly(smart_v2g(
    sessions, opt_data, "capacity", 1, 12,
    soc_final_min = 80, soc_max = 100
  ))$setpoints$Fleet)
  expect_equal(order_summary(over), c(kwh = 102.03, peak = 39.81), tolerance = 1e-3)
})


# minimize_grid_congestion = "peak" ----------------------------------------

test_that("\"peak\": battery grid takes the same kWh off the highest steps", {
  opt_data <- order_data()
  over0 <- order_over(opt_data)
  # 32 kWh above the empty battery. 50 kW can clear any step, 20 kW cannot.
  level <- order_level(over0, 32)
  for (power in c(20, 50)) {
    for (lambda in c(0, 1)) {
      run <- function(value) {
        order_over(opt_data, order_battery(
          opt_data, "grid", power,
          lambda = lambda, minimize_grid_congestion = value
        ))
      }
      over <- run("peak")
      expect_equal(sum(over), sum(run("volume")), tolerance = 1e-5)
      expect_equal(sum(over) / 4, sum(over0) / 4 - 32, tolerance = 1e-5)
      expect_equal(max(over), level, tolerance = 1e-4)
      expect_true(all(over <= over0 + 1e-3))
    }
  }
})

test_that("\"peak\": a weighted battery works where it idles by default", {
  opt_data <- order_data()
  over0 <- order_over(opt_data)
  level <- order_level(over0, 32)
  for (objective in list(0.1, 0.5, 0.9)) {
    for (lambda in c(0, 0.01)) {
      B <- order_battery(
        opt_data, objective, 50,
        lambda = lambda, minimize_grid_congestion = "peak"
      )
      over <- order_over(opt_data, B)
      expect_equal(sum(over) / 4, sum(over0) / 4 - 32, tolerance = 1e-5)
      expect_equal(max(over), level, tolerance = 1e-4)
      expect_true(all(over <= over0 + 1e-3))
      expect_equal(sum(B), 0, tolerance = 1e-3)
    }
  }
  # The weight still decides the rest: less cost with more weight on it
  opt_data$price_imported[order_h >= 2 & order_h < 4] <- 0.02
  cost <- function(objective) {
    B <- order_battery(
      opt_data, objective, 50, minimize_grid_congestion = "peak"
    )
    sum((opt_data$static + B) * opt_data$price_imported) / 4
  }
  expect_lt(cost(0.01), cost("grid") - 0.5)
})

test_that("\"peak\": weights of 0 and 1 are the battery's pure objectives", {
  opt_data <- order_data()
  run <- function(objective) {
    order_battery(opt_data, objective, 50, minimize_grid_congestion = "peak")
  }
  expect_identical(run(0), run("cost"))
  expect_identical(run(1), run("grid"))
})

test_that("\"peak\": the battery levels an export miss", {
  opt_data <- order_data()
  over0 <- order_over(opt_data)
  opt_data$production <- over0 + 100
  opt_data$static <- 0
  opt_data$import_capacity <- Inf
  opt_data$export_capacity <- 100
  opt_data$production[order_day != 2] <- 50
  for (objective in list("grid", 0.5)) {
    B <- quietly(add_battery_optimization(
      opt_data, objective, Bcap = 40, Bc = 50, Bd = 50, SOCini = 20,
      window_start_hour = 12, minimize_grid_congestion = "peak"
    ))
    over <- pmax(opt_data$production - B - 100, 0)
    expect_equal(sum(over) / 4, sum(over0) / 4 - 32, tolerance = 1e-4)
    expect_equal(max(over), order_level(over0, 32), tolerance = 1e-4)
  }
})

test_that("\"peak\": a battery that cannot recharge in its window still works", {
  # Windows from midnight: day 2 is at its capacity until the end, with no room
  # to charge back. By default it must end where it started, so it idles.
  opt_data <- order_data()
  over0 <- order_over(opt_data)
  run <- function(objective, value, power = 50, lambda = 0) {
    quietly(add_battery_optimization(
      opt_data, objective,
      Bcap = 40, Bc = power, Bd = power, SOCini = 80, lambda = lambda,
      minimize_grid_congestion = value
    ))
  }
  for (objective in list("grid", 0.1, 0.5, 0.9)) {
    idle <- run(objective, "volume")
    expect_equal(
      order_summary(order_over(opt_data, idle)), order_summary(over0),
      tolerance = 1e-4
    )
    for (power in c(20, 50)) {
      for (lambda in c(0, 0.01)) {
        B <- run(objective, "peak", power, lambda)
        over <- order_over(opt_data, B)
        expect_equal(sum(over) / 4, sum(over0) / 4 - 32, tolerance = 1e-4)
        expect_equal(max(over), order_level(over0, 32), tolerance = 1e-4)
        # Day 1 returns, day 2 ends empty and day 3 charges it back
        stored <- 32 + cumsum(B) / 4
        expect_equal(stored[c(96, 192, 288)], c(32, 0, 32), tolerance = 1e-4)
        expect_true(all(stored >= -1e-3 & stored <= 40 + 1e-3))
        # It charges back under the capacity
        expect_true(all(over[order_day != 2] <= 1e-3))
      }
    }
  }
})

test_that("\"peak\": a battery ends above its level for an export miss", {
  opt_data <- order_data()
  surplus <- order_over(opt_data)
  opt_data$static <- 0
  opt_data$production <- ifelse(order_day == 2, 100 + surplus, 50)
  opt_data$import_capacity <- 0
  opt_data$export_capacity <- 100
  for (objective in list("grid", 0.5)) {
    B <- quietly(add_battery_optimization(
      opt_data, objective, Bcap = 40, Bc = 50, Bd = 50, SOCini = 20,
      minimize_grid_congestion = "peak"
    ))
    over <- pmax(opt_data$production - B - 100, 0)
    expect_equal(sum(over) / 4, sum(surplus) / 4 - 32, tolerance = 1e-4)
    expect_equal(max(over), order_level(surplus, 32), tolerance = 1e-4)
    stored <- 8 + cumsum(B) / 4
    expect_equal(stored[c(96, 192, 288)], c(8, 40, 8), tolerance = 1e-4)
  }
})

test_that("\"peak\": the battery returns only where its window leaves room", {
  # Day 3 has 5 kW under the capacity for 4 hours: 20 of the 32 kWh come back
  opt_data <- order_data()
  opt_data$static[order_day == 3] <- 100
  opt_data$static[order_day == 3 & order_h >= 2 & order_h < 6] <- 95
  for (objective in list("grid", 0.5)) {
    B <- quietly(add_battery_optimization(
      opt_data, objective, Bcap = 40, Bc = 50, Bd = 50, SOCini = 80,
      minimize_grid_congestion = "peak"
    ))
    expect_equal((32 + cumsum(B) / 4)[c(192, 288)], c(0, 20), tolerance = 1e-4)
    expect_true(all(order_over(opt_data, B)[order_day == 3] <= 1e-3))
  }
})

test_that("\"peak\": battery capacity and unmissed windows do not change", {
  opt_data <- order_data()
  run <- function(opt_data, objective, value) {
    order_battery(opt_data, objective, 50, minimize_grid_congestion = value)
  }
  expect_identical(
    run(opt_data, "capacity", "peak"),
    run(opt_data, "capacity", "volume")
  )
  opt_data$import_capacity <- 140
  for (objective in list("grid", 0.5)) {
    expect_identical(
      run(opt_data, objective, "peak"),
      run(opt_data, objective, "volume")
    )
  }
})

test_that("\"peak\": demand removes the kWh first, then the highest step", {
  # Day 2 has 8 slots of 5 kW after the peak: 10 of the 40 kWh can leave it
  for (dip in c(FALSE, TRUE)) {
    opt_data <- order_demand_data(dip)
    over0 <- order_over(opt_data, opt_data$flexible)
    level <- order_level(over0, 10, power = 10)
    # MILP, QP with ramping, and the weights' QP
    cases <- list(list(0, 0), list(0, 0.01), list(0.1, 0), list(0.5, 0), list(0.9, 0.01))
    for (case in cases) {
      O <- quietly(optimize_demand(
        opt_data, case[[1]],
        lambda = case[[2]], minimize_grid_congestion = "peak"
      ))
      over <- order_over(opt_data, O)
      expect_equal(sum(over) / 4, sum(over0) / 4 - 10, tolerance = 1e-3)
      expect_equal(max(over), level, tolerance = 1e-3)
      # No slot worse than the load it starts from
      expect_true(all(over <= over0 + 0.011))
      expect_equal(sum(O), sum(opt_data$flexible), tolerance = 2e-3)
    }
  }
})

test_that("\"peak\": the objective still decides below the highest step", {
  # With the same kWh and highest step, the cost is at most the grid's
  opt_data <- order_demand_data(dip = TRUE)
  cost <- function(objective) {
    O <- quietly(optimize_demand(
      opt_data, objective, minimize_grid_congestion = "peak"
    ))
    sum((opt_data$static + O) * opt_data$price_imported) / 4
  }
  opt_data$price_imported[order_day == 2 & order_h >= 23] <- 0.01
  # More room than the load needs: the cheapest of it is used
  opt_data$static[order_day == 2 & order_h >= 22] <- 60
  expect_lt(cost("cost"), cost("grid") - 0.5)
})

test_that("\"peak\": demand takes an export miss from the highest steps", {
  # 8 kW of load before a PV peak that exports up to 40 kW over the capacity.
  # Export pays best in the peak, so the cost keeps the load out of it.
  opt_data <- order_data()
  surplus <- order_over(opt_data)
  opt_data$static <- 0
  opt_data$production <- ifelse(surplus > 0, 100 + surplus, 0)
  opt_data$import_capacity <- Inf
  opt_data$export_capacity <- 100
  opt_data$load_capacity <- 15
  opt_data$flexible <- ifelse(order_h >= 14 & order_h < 18, 8, 0)
  opt_data$price_imported <- ifelse(surplus > 0, 0.30, 0.10)
  opt_data$price_exported <- ifelse(surplus > 0, 0.25, 0.05)
  over <- function(value, objective = "cost") {
    O <- quietly(optimize_demand(
      opt_data, objective, minimize_grid_congestion = value
    ))
    pmax(opt_data$production - O - 100, 0)
  }
  for (objective in list("cost", 0.2)) {
    peak <- over("peak", objective)
    expect_equal(sum(peak) / 4, sum(surplus) / 4 - 32, tolerance = 1e-3)
    expect_equal(max(peak), order_level(surplus, 32, power = 15), tolerance = 1e-3)
  }
  expect_gt(sum(over("volume")) / 4, sum(surplus) / 4 - 31)
})

test_that("\"peak\": demand grid, capacity and unmissed windows do not change", {
  opt_data <- order_demand_data(dip = TRUE)
  run <- function(opt_data, objective, value) {
    quietly(optimize_demand(opt_data, objective, minimize_grid_congestion = value))
  }
  for (objective in list("grid", "capacity", 1)) {
    expect_identical(
      run(opt_data, objective, "peak"),
      run(opt_data, objective, "volume")
    )
  }
  # Days 1 and 3 are within the capacity, and so is day 2 under 150 kW
  for (objective in list("cost", 0.5)) {
    expect_identical(
      run(opt_data, objective, "peak")[order_day != 2],
      run(opt_data, objective, "volume")[order_day != 2]
    )
  }
  opt_data$import_capacity <- 150
  for (objective in list("cost", 0.5)) {
    expect_identical(
      run(opt_data, objective, "peak"),
      run(opt_data, objective, "volume")
    )
  }
})

test_that("\"peak\": smart charging keeps cheap energy under the capacity", {
  opt_data <- order_data()
  opt_data$price_imported[order_day == 2 & order_h >= 17 & order_h < 18] <- 0.05
  for (objective in list("cost", 0.1, 0.5)) {
    for (energy_min in c(1, 0.5, 0)) {
      result <- quietly(smart_charging(
        order_sessions(), opt_data, objective, "curtail", 1, 12,
        energy_min = energy_min, minimize_grid_congestion = "peak"
      ))
      # Only the site's own breach is left, and no energy is dropped for it
      for (load in list(result$setpoints$Fleet, result$demand$Fleet)) {
        expect_equal(
          order_summary(order_over(opt_data, load)),
          c(kwh = 102.03, peak = 39.81),
          tolerance = 1e-3
        )
        expect_equal(sum(load) / 4, 80, tolerance = 2e-3)
      }
    }
  }
})

test_that("\"peak\": smart charging drops to the minimum energy before a capacity", {
  # The cars leave at 22:00 and the site is at its capacity all the while, so
  # everything they charge is above it: they charge `energy_min`
  opt_data <- order_data()
  opt_data$price_imported[order_day == 2 & order_h >= 17 & order_h < 18] <- 0.05
  for (objective in list("cost", 0.5)) {
    setpoint <- quietly(smart_charging(
      order_sessions(hours = 5, energy = 10), opt_data, objective, "none",
      1, 12,
      energy_min = 0.5, minimize_grid_congestion = "peak"
    ))$setpoints$Fleet
    expect_equal(sum(setpoint) / 4, 20, tolerance = 2e-3)
    expect_equal(
      order_summary(order_over(opt_data, setpoint)),
      c(kwh = 122.03, peak = 39.81),
      tolerance = 1e-3
    )
  }
})

test_that("\"peak\": a saturated fleet levels its excess within its minimum", {
  # As above, with 5 kW of room from 20:00: the fleet fits 10 kWh there and
  # owes 20, so 10 kWh stay above the capacity, off the highest steps
  opt_data <- order_data()
  opt_data$static[order_peak] <- 100
  opt_data$static[order_day == 2 & order_h >= 20 & order_h < 22] <- 95
  opt_data$price_imported[order_day == 2 & order_h >= 17.5 & order_h < 18] <- 0.05
  setpoint <- function(value) {
    quietly(smart_charging(
      order_sessions(hours = 5, energy = 10), opt_data, "cost", "none", 1, 12,
      energy_min = 0.5, minimize_grid_congestion = value
    ))$setpoints$Fleet
  }
  over <- order_over(opt_data, setpoint("peak"))
  expect_equal(sum(over) / 4, 10, tolerance = 2e-3)
  # The minimum-energy profile charges in four slots, 17:00 to 18:00
  expect_equal(max(over), 10, tolerance = 2e-3)
  expect_gt(max(order_over(opt_data, setpoint("volume"))), 12)
})

test_that("\"peak\": smart charging weights of 0 and 1 are the pure objectives", {
  opt_data <- order_data()
  opt_data$price_imported[order_day == 2 & order_h >= 17 & order_h < 18] <- 0.05
  run <- function(objective, value) {
    quietly(smart_charging(
      order_sessions(), opt_data, objective, "curtail", 1, 12,
      energy_min = 0.5, minimize_grid_congestion = value
    ))[c("sessions", "setpoints", "demand")]
  }
  expect_identical(run(1, "peak"), run("grid", "peak"))
  expect_identical(run(0, "peak"), run("cost", "peak"))
  expect_identical(run("grid", "peak"), run("grid", "volume"))
  expect_identical(run("capacity", "peak"), run("capacity", "volume"))
})

# Cars that charge 20 kWh up to 80 % of their battery: a 60 kWh one arrives with
# 16 kWh above its floor
order_v2g <- function(opt_data, objective, value, efficiency = 1, n = 4,
                      start = 17, ...) {
  sessions <- order_sessions(n, start)
  sessions$BatteryCapacity <- 60
  if (efficiency < 1) {
    sessions$Efficiency <- efficiency
  }
  quietly(smart_v2g(
    sessions, opt_data, objective, 1, 12,
    soc_final_min = 80, soc_max = 100,
    minimize_grid_congestion = value, ...
  ))
}

test_that("\"peak\": V2G removes the kWh first, then the highest step", {
  opt_data <- order_data()
  over0 <- order_over(opt_data)
  level <- order_level(over0, 64, power = 44)
  for (objective in list("cost", 0.1, 0.5)) {
    for (lambda in c(0, 0.01)) {
      result <- order_v2g(opt_data, objective, "peak", lambda = lambda)
      for (load in list(result$setpoints$Fleet, result$demand$Fleet)) {
        over <- order_over(opt_data, load)
        expect_equal(sum(over) / 4, sum(over0) / 4 - 64, tolerance = 3e-3)
        expect_equal(max(over), level, tolerance = 5e-3)
        expect_true(all(over <= over0 + 0.011))
      }
      # They leave with their energy
      expect_equal(sum(result$sessions$Energy), 80, tolerance = 5e-3)
    }
  }
})

test_that("\"peak\": V2G lowers the steps below one it cannot reach", {
  # One car from 17:00 and three from 19:30. At 19:15 the one takes 11 kW off
  # a 35.28 kW step, and by default that level holds for the whole evening,
  # with energy left in the cars.
  opt_data <- order_data()
  over0 <- order_over(opt_data)
  for (objective in list("cost", 0.5)) {
    over <- function(value) {
      order_over(
        opt_data,
        order_v2g(
          opt_data, objective, value,
          start = c(17, 19.5, 19.5, 19.5)
        )$setpoints$Fleet
      )
    }
    peak <- over("peak")
    expect_equal(sum(peak) / 4, sum(over0) / 4 - 64, tolerance = 3e-3)
    expect_equal(max(peak), over0[order_peak[6]] - 11, tolerance = 5e-3)
    expect_true(all(peak <= over0 + 0.011))
  }
  opt_data$price_imported <- 0.30
  volume <- order_over(opt_data, order_v2g(
    opt_data, "cost", "volume",
    start = c(17, 19.5, 19.5, 19.5)
  )$setpoints$Fleet)
  expect_gt(sum(volume) / 4, sum(over0) / 4 - 60)
})

test_that("\"peak\": V2G counts the charging losses in the level", {
  # 64 kWh of battery give 64 * 0.9 kWh to the grid. With "volume" the plan
  # leaves the losses out and the cars run empty before the peak ends.
  opt_data <- order_data()
  over0 <- order_over(opt_data)
  level <- order_level(over0, 64 * 0.9, power = 44)
  for (objective in list("cost", 0.5)) {
    over <- function(value) {
      order_over(
        opt_data,
        order_v2g(opt_data, objective, value, 0.9)$demand$Fleet
      )
    }
    expect_equal(max(over("peak")), level, tolerance = 5e-3)
    expect_equal(sum(over("peak")) / 4, sum(over0) / 4 - 57.6, tolerance = 3e-3)
    expect_gt(max(over("volume")), level + 5)
  }
})

test_that("\"peak\": V2G takes an export miss from the highest steps", {
  # PV up to 40 kW over the export capacity while the cars are plugged in.
  # Two cars take 40 kWh, and 24 of headroom, at up to 22 kW. Under "cost" they
  # also discharge at 17:00 to make room, so only their power limits them.
  opt_data <- order_data()
  surplus <- order_over(opt_data)
  opt_data$static <- 0
  opt_data$production <- ifelse(surplus > 0, 100 + surplus, 0)
  opt_data$import_capacity <- Inf
  opt_data$export_capacity <- 100
  opt_data$price_exported <- 0.05
  for (objective in list("cost", 0.5)) {
    result <- order_v2g(opt_data, objective, "peak", n = 2)
    over <- pmax(opt_data$production - result$setpoints$Fleet - 100, 0)
    taken <- if (objective == "cost") sum(pmin(surplus, 22)) / 4 else 64
    expect_equal(sum(over) / 4, sum(surplus) / 4 - taken, tolerance = 3e-3)
    expect_equal(max(over), max(surplus) - 22, tolerance = 5e-3)
  }
})

test_that("\"peak\": V2G keeps its departure levels first", {
  # Gone at 22:00 from a site at its capacity all evening: what they cannot
  # charge is dropped as by default, and nothing is added to the miss
  opt_data <- order_data()
  for (objective in list("cost", 0.5)) {
    run <- function(value) {
      quietly(smart_v2g(
        order_sessions(hours = 5, energy = 10), opt_data, objective, 1, 12,
        minimize_grid_congestion = value
      ))
    }
    peak <- run("peak")
    expect_equal(
      sum(peak$sessions$Energy), sum(run("volume")$sessions$Energy),
      tolerance = 1e-2
    )
    expect_true(all(
      order_over(opt_data, peak$setpoints$Fleet) <= order_over(opt_data) + 0.011
    ))
  }
})

test_that("\"peak\": V2G grid, capacity and unmissed windows do not change", {
  opt_data <- order_data()
  same <- function(opt_data, objective) {
    parts <- c("sessions", "setpoints", "demand")
    expect_identical(
      order_v2g(opt_data, objective, "peak", 0.9)[parts],
      order_v2g(opt_data, objective, "volume", 0.9)[parts]
    )
  }
  same(opt_data, "grid")
  same(opt_data, "capacity")
  same(opt_data, 1)
  opt_data$import_capacity <- 150
  same(opt_data, "cost")
  same(opt_data, 0.5)
  # A weight of 0 is the cost
  opt_data <- order_data()
  expect_identical(
    order_v2g(opt_data, 0, "peak")$setpoints,
    order_v2g(opt_data, "cost", "peak")$setpoints
  )
})

test_that("minimize_grid_congestion is checked in every function", {
  opt_data <- order_demand_data()
  expect_error(
    optimize_demand(opt_data, "cost", minimize_grid_congestion = "short"),
    "must be \"volume\" or \"peak\""
  )
  expect_error(
    smart_charging(
      order_sessions(), order_data(), "cost", "none", 1, 12,
      minimize_grid_congestion = "short"
    ),
    "must be \"volume\" or \"peak\""
  )
  expect_error(
    smart_v2g(
      order_sessions(), order_data(), "cost", 1, 12,
      minimize_grid_congestion = "short"
    ),
    "must be \"volume\" or \"peak\""
  )
})

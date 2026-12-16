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
  # Under "capacity" they discharge nothing: nothing can be charged back
  # within the slice
  over <- order_over(opt_data, quietly(smart_v2g(
    sessions, opt_data, "capacity", 1, 12,
    soc_final_min = 80, soc_max = 100
  ))$setpoints$Fleet)
  expect_equal(order_summary(over), c(kwh = 102.03, peak = 39.81), tolerance = 1e-3)
})

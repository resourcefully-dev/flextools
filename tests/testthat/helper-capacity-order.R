# Three days at 15 minutes against a 100 kW import capacity: 50 kW of static
# load on days 1 and 3, and day 2 at exactly the capacity with a 16-slot
# evening peak above it from 18:00 (102.03 kWh over, 39.81 kW at its highest).
# Energy costs 0.10 before 07:00 and 0.30 after, so the evening is flat.
order_h <- rep(seq(0, 23.75, by = 0.25), 3)
order_day <- rep(1:3, each = 96)
order_peak <- which(order_day == 2 & order_h >= 18)[1:16]

order_data <- function() {
  static <- ifelse(order_day == 2, 100, 50)
  static[order_peak] <- 100 + round(40 * sin(pi * (seq_len(16) - 0.5) / 16), 2)
  tibble::tibble(
    datetime = seq(
      as.POSIXct("2025-03-10 00:00", tz = "UTC"),
      by = "15 min",
      length.out = 288
    ),
    production = 0,
    static = static,
    import_capacity = 100,
    price_imported = ifelse(order_h < 7, 0.10, 0.30),
    price_exported = 0
  )
}

# The same site with a 10 kW flexible load from 17:00 to 21:00 every day.
# Day 2 is at 95 kW outside the peak, so 5 kW of it can move to 22:00 and
# after. `dip` makes 19:30 to 20:30 of day 2, inside the peak, the cheapest
# hour of the evening.
order_demand_data <- function(dip = FALSE) {
  opt_data <- order_data()
  opt_data$static[order_day == 2 & opt_data$static == 100] <- 95
  opt_data$flexible <- ifelse(order_h >= 17 & order_h < 21, 10, 0)
  if (dip) {
    opt_data$price_imported[
      order_day == 2 & order_h >= 19.5 & order_h < 20.5
    ] <- 0.05
  }
  opt_data
}

# Four 11 kW cars plugged in at 17:00 of day 2, 20 kWh each
order_sessions <- function(n = 4, start = 17, hours = 14, energy = 20) {
  tibble::tibble(
    Session = paste0("S", seq_len(n)),
    Timecycle = "Workday",
    Profile = "Fleet",
    ConnectionStartDateTime = as.POSIXct("2025-03-11 00:00", tz = "UTC") +
      start * 3600,
    ConnectionHours = hours,
    Power = 11,
    Energy = energy
  )
}

# kW above the import capacity in each slot, with `load` on top of the site
order_over <- function(opt_data, load = 0) {
  pmax(
    opt_data$static + load - opt_data$production - opt_data$import_capacity,
    0
  )
}

# kWh above the capacity and the highest step (kW)
order_summary <- function(over) {
  c(kwh = sum(over) / 4, peak = max(over))
}

# The level the highest steps of `over` (kW) come down to when `energy` kWh
# are taken off them from the top, at most `power` kW in each slot
order_level <- function(over, energy, power = Inf) {
  level <- uniroot(
    function(z) sum(pmin(pmax(over - z, 0), power)) / 4 - energy,
    c(0, max(over)),
    tol = 1e-8
  )$root
  max(level, max(over) - power)
}

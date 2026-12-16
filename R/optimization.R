# Active shared optimization helpers --------------------------------------

check_optimization_data <- function(opt_data, opt_objective) {
  if (!("datetime" %in% names(opt_data))) {
    stop("Error: `datetime` variable must exist in `opt_data`")
  }
  if (!("flexible" %in% names(opt_data))) {
    stop("Error: variable `flexible` must exist in `opt_data`")
  }
  if (!("static" %in% names(opt_data))) {
    opt_data$static <- 0
  }
  if (!("production" %in% names(opt_data))) {
    warning(
      "`production` variable not found in `opt_data`. No local energy production will be considered."
    )
    opt_data$production <- 0
  }

  if ("grid_capacity" %in% names(opt_data)) {
    if (!("import_capacity" %in% names(opt_data))) {
      opt_data$import_capacity <- opt_data$grid_capacity
    }
    if (!("export_capacity" %in% names(opt_data))) {
      opt_data$export_capacity <- opt_data$grid_capacity
    }
  } else {
    if (!("import_capacity" %in% names(opt_data))) {
      opt_data$import_capacity <- Inf
    }
    if (!("export_capacity" %in% names(opt_data))) {
      opt_data$export_capacity <- Inf
    }
  }

  if (!("load_capacity" %in% names(opt_data))) {
    opt_data$load_capacity <- Inf
  }

  if (
    !(opt_objective %in% c("grid", "cost", "none", "capacity")) &&
      !is.numeric(opt_objective)
  ) {
    stop("Error: `opt_objective` not valid")
  }

  if (opt_objective == "cost" || is.numeric(opt_objective)) {
    if (!("price_imported" %in% names(opt_data))) {
      warning("`price_imported` variable not found in `opt_data`.")
      opt_data$price_imported <- 1
    }
    if (!("price_exported" %in% names(opt_data))) {
      message("`price_exported` variable not found in `opt_data`.")
      opt_data$price_exported <- 0
    }
    if (!("price_turn_up" %in% names(opt_data))) {
      opt_data$price_turn_up <- 0
    }
    if (!("price_turn_down" %in% names(opt_data))) {
      opt_data$price_turn_down <- 0
    }
  }

  opt_data
}


triangulate_matrix <- function(mat, direction = c("l", "u"), k = 0) {
  if (is.null(k) || length(k) != 1 || !is.finite(k)) {
    k <- 0
  }
  k <- as.integer(round(k))
  k <- max(min(k, ncol(mat)), -nrow(mat))

  if (direction == "l") {
    return(as.matrix(Matrix::tril(mat, k = k)))
  }
  if (direction == "u") {
    return(as.matrix(Matrix::triu(mat, k = k)))
  }
}


get_lambda_matrix <- function(time_slots) {
  identityMat <- diag(time_slots)
  nextMat <- identityMat
  nextMat[1, 1] <- 0
  nextMat[time_slots, time_slots] <- 0
  lambdaMat <- identityMat +
    nextMat -
    triangulate_matrix(
      triangulate_matrix(matrix(1, time_slots, time_slots), "u", 1),
      "l",
      1
    ) -
    triangulate_matrix(
      triangulate_matrix(matrix(1, time_slots, time_slots), "l", -1),
      "u",
      -1
    )

  lambdaMat
}


get_flex_windows <- function(
  dttm_seq,
  window_days,
  window_start_hour,
  flex_window_hours = NULL
) {
  start_hour_idx <- which(
    (lubridate::hour(dttm_seq) == window_start_hour) &
      (lubridate::minute(dttm_seq) == 0)
  )
  n_windows <- trunc(length(start_hour_idx) / window_days)

  if (window_days > 1) {
    window_days_idx <- rep(seq_len(n_windows), each = window_days)
    start_windows_idx <- split(
      start_hour_idx[seq_len(n_windows * window_days)],
      window_days_idx
    ) %>%
      unname() %>%
      purrr::map_int(~ .x[1])
  } else {
    start_windows_idx <- start_hour_idx
  }

  if (n_windows > 1) {
    windows_length <- dplyr::lead(start_windows_idx) - start_windows_idx
    windows_length[is.na(windows_length)] <- windows_length[1]
  } else {
    windows_length <- length(dttm_seq)
  }

  resolution <- as.numeric(dttm_seq[2] - dttm_seq[1], units = "mins")
  if (is.null(flex_window_hours)) {
    flex_windows_length <- windows_length
  } else {
    if (flex_window_hours > 24 * window_days) {
      message("`flex_window_hours` must be lower than `window_days` hours.")
      flex_window_hours <- 24 * window_days
    }
    flex_window_length <- flex_window_hours * 60 / resolution
    flex_windows_length <- purrr::map_dbl(
      windows_length,
      ~ ifelse(.x < flex_window_length, .x, flex_window_length)
    )
  }

  dplyr::tibble(
    start = start_windows_idx,
    end = start_windows_idx + windows_length - 1,
    flex_end = start_windows_idx + flex_windows_length - 1,
    flex_idx = purrr::map2(.data$start, .data$flex_end, ~ seq(.x, .y))
  ) %>%
    dplyr::filter(.data$end <= length(dttm_seq))
}


optimization_solution_tolerance <- function() {
  1e-5
}


#' Ceiling for grid-capacity slack
#'
#' How far a grid capacity may be missed when it cannot be met: only as far as
#' the pre-optimization net flow already needed. The result is zero wherever
#' the original profile was within its capacity, which keeps those slots hard
#' capped, so a soft-constrained solution can never create a grid violation
#' worse than the profile it started from.
#'
#' @param capacity numeric vector, grid capacity (kW). May contain `Inf`.
#' @param flow numeric vector, pre-optimization net flow in the same direction
#'   as `capacity` (kW).
#'
#' @return numeric vector, non-negative and finite.
#' @keywords internal
#'
optimization_slack_ceiling <- function(capacity, flow) {
  ceiling <- pmax(0, flow - capacity)
  # `capacity = Inf` yields -Inf before the pmax; guard anything non-finite
  # (including the Inf - Inf = NaN corner) back to "no relaxation allowed".
  ceiling[!is.finite(ceiling)] <- 0
  ceiling
}


#' Linear penalty weight for grid-capacity slack
#'
#' The weight must strictly dominate the marginal gain of the quadratic
#' objective it is added to, otherwise the optimizer prefers a better objective
#' value over respecting the grid capacity. The caller therefore passes an
#' envelope bounding whatever that objective differentiates to: the achievable
#' net flow for `sum(net^2)`, where `|d/dB sum(net^2)| = 2*|net|`, or the
#' battery power rating for `sum(B^2)`. `2 * max(envelope)` is then a tight and
#' valid bound.
#'
#' Keeping the envelope no larger than the objective needs matters for
#' performance, not just tidiness: an oversized weight leaves the optimum
#' untouched but multiplies the ADMM iteration count. On a one-year benchmark a
#' weight derived from a battery power rating far above the site's own flows
#' needed 8600 iterations against 2625 for the flow-derived one, for an
#' identical solution.
#'
#' @param envelope numeric, one or more bounds on the absolute value of the
#'   quantity the objective is quadratic in (kW). Only the largest is used, so
#'   callers may pass either a per-slot vector or a single global bound.
#'
#' @return numeric scalar
#' @keywords internal
#'
optimization_slack_penalty <- function(envelope) {
  envelope <- abs(envelope[is.finite(envelope)])
  if (!length(envelope)) {
    envelope <- 0
  }
  10 * (2 * max(envelope) + 1)
}


#' Concentrate an unavoidable grid-capacity miss
#'
#' When a capacity cannot be met, the slack of
#' [optimization_slack_ceiling()] is penalised linearly in the *volume* missed.
#' Every way of spending the battery's limited energy across the affected slots
#' therefore costs the objective exactly the same, and the quadratic net-power
#' term breaks the tie by flattening: the miss is spread thinly so that every
#' slot ends marginally over its capacity. That is the worst distribution for a
#' capacity contract, whose cost is counted in slots (or hours) in violation —
#' `congestion_time` in [get_energy_kpis()] — not in kWh: it keeps 100% of the
#' window in violation whatever the battery size, so the metric only moves once
#' the battery is large enough to clear the window entirely.
#'
#' This redistributes the *same* energy inside each run of violating slots so
#' the capacity is met exactly for as many slots as it covers, in chronological
#' order, and missed on the remainder.
#'
#' The redistribution is energy-preserving per run, which is what keeps it
#' feasible: every `cumsum` outside a run is untouched, and inside a run both
#' the flat and the front-loaded profile move in one direction only and end at
#' the same value, so the extremum of the storage path is unchanged.
#'
#' Three things make it safe to call unconditionally. A run is skipped when its
#' battery power does not consistently point the way the violation needs, when
#' rearranging the energy cannot bring a single slot inside its capacity (a run
#' the battery misses on *power*, where this would only spike the profile), and
#' the whole result is dropped in favour of `B` if it turns out worse than `B`
#' on any bound.
#'
#' @param B numeric vector, solved battery power (kW), positive when charging.
#' @param net0 numeric vector, pre-battery net flow `L - G` (kW).
#' @param import_capacity,export_capacity numeric vectors of capacities (kW),
#'   constraining the net flow. May contain `Inf`.
#' @param lb_B,ub_B numeric vectors, the box the solution must stay inside.
#' @param lb_cumsum,ub_cumsum numeric vectors, the storage band on `cumsum(B)`.
#' @param tol numeric, tolerance for both the violation test and the
#'   feasibility check.
#'
#' @return numeric vector the same length as `B`: the concentrated profile, or
#'   `B` unchanged when nothing could be improved feasibly.
#' @keywords internal
#'
optimization_concentrate_slack <- function(
  B,
  net0,
  import_capacity,
  export_capacity,
  lb_B,
  ub_B,
  lb_cumsum,
  ub_cumsum,
  tol = optimization_solution_tolerance()
) {
  n <- length(B)
  import_capacity <- rep_len(import_capacity, n)
  export_capacity <- rep_len(export_capacity, n)
  net <- net0 + B

  # +1: over the import capacity, needs more discharge. -1: over the export
  # capacity, needs more charge. A slot cannot be both.
  direction <- rep(0L, n)
  direction[is.finite(import_capacity) & net > import_capacity + tol] <- 1L
  direction[is.finite(export_capacity) & -net > export_capacity + tol] <- -1L
  if (!any(direction != 0L)) {
    return(B)
  }

  # Where the battery would have to sit for the violated capacity to be met
  # exactly, kept inside the box and inside the capacity of the *other*
  # direction so concentrating one miss can never open another.
  target <- ifelse(
    direction == 1L,
    import_capacity - net0,
    -export_capacity - net0
  )
  floor_other <- ifelse(
    is.finite(export_capacity),
    -export_capacity - net0,
    -Inf
  )
  ceil_other <- ifelse(is.finite(import_capacity), import_capacity - net0, Inf)
  target <- pmin(pmax(target, pmax(lb_B, floor_other)), pmin(ub_B, ceil_other))

  runs <- rle(direction)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1L

  out <- B
  for (k in which(runs$values != 0L)) {
    idx <- starts[k]:ends[k]
    if (length(idx) < 2L) {
      next
    }
    sign_needed <- if (runs$values[k] == 1L) -1 else 1
    # The energy to redistribute, and the target it is redistributed towards,
    # must both point the way the violation needs, or front-loading would not
    # be a monotone rearrangement of the storage path and the argument above
    # would not hold. The target can point the wrong way when the two
    # capacities contradict each other, leaving an empty band.
    if (any(sign_needed * B[idx] < -tol)) {
      next
    }
    if (any(sign_needed * target[idx] < -tol)) {
      next
    }

    budget <- sum(B[idx])
    spent <- 0
    repaired <- numeric(length(idx))
    for (j in seq_along(idx)) {
      remaining <- budget - spent
      if (sign_needed < 0) {
        step <- max(target[idx[j]], min(remaining, 0))
      } else {
        step <- min(target[idx[j]], max(remaining, 0))
      }
      repaired[j] <- step
      spent <- spent + step
    }

    # Only worth it when it actually buys slots back. A run the battery misses
    # on *power* rather than on energy cannot meet its capacity in any slot no
    # matter how the energy is arranged: concentrating there would spike the
    # profile for nothing, so leave the solver's flat answer alone. Every slot
    # in the run is in violation by construction, so the count before is its
    # length.
    net_repaired <- net0[idx] + repaired
    still_over <- if (runs$values[k] == 1L) {
      sum(net_repaired > import_capacity[idx] + tol)
    } else {
      sum(-net_repaired > export_capacity[idx] + tol)
    }
    if (still_over < length(idx)) {
      out[idx] <- repaired
    }
  }

  if (isTRUE(all.equal(out, B))) {
    return(B)
  }

  # Measured against the solved profile, not against the bounds alone: OSQP
  # terminates at a tolerance, so its own answer can sit a whisker outside the
  # storage band (1.2e-05 over the ceiling in the scenario this was written
  # for). Checking absolutely would reject the redistribution over residue that
  # is already in the input and has nothing to do with it. The question that
  # matters is whether this made anything worse, so every bound is widened to
  # whatever the input already used.
  #
  # The storage band is compared on its extremes rather than per slot: the
  # redistribution deliberately moves the storage path *within* a run, and the
  # guarantee is about how far it goes, not slot by slot.
  storage_in <- cumsum(B)
  storage_out <- cumsum(out)
  storage_floor <- min(min(rep_len(lb_cumsum, n)), min(storage_in))
  storage_ceiling <- max(max(rep_len(ub_cumsum, n)), max(storage_in))

  feasible <- abs(sum(out) - sum(B)) <= tol &&
    all(out >= pmin(lb_B, B) - tol) &&
    all(out <= pmax(ub_B, B) + tol) &&
    all(storage_out >= storage_floor - tol) &&
    all(storage_out <= storage_ceiling + tol)
  if (!feasible) {
    return(B)
  }

  out
}


#' What to minimise of unavoidable grid congestion
#'
#' Checks the `minimize_grid_congestion` argument of
#' [add_battery_optimization()], [add_tank_optimization()],
#' [optimize_demand()], [smart_charging()] and [smart_v2g()]. `"volume"` is the default of
#' them all; what `"peak"` adds is documented in each.
#'
#' @param minimize_grid_congestion character, `"volume"` or `"peak"`
#'
#' @return the chosen value
#' @keywords internal
#'
optimization_check_grid_congestion <- function(minimize_grid_congestion) {
  choices <- c("volume", "peak")
  if (identical(minimize_grid_congestion, choices)) {
    return("volume")
  }
  if (
    !is.character(minimize_grid_congestion) ||
      length(minimize_grid_congestion) != 1 ||
      is.na(minimize_grid_congestion) ||
      !(minimize_grid_congestion %in% choices)
  ) {
    stop(
      "Error: `minimize_grid_congestion` must be \"volume\" or \"peak\".",
      call. = FALSE
    )
  }
  minimize_grid_congestion
}


#' Price of the highest grid congestion, relative to its volume
#'
#' With `minimize_grid_congestion = "peak"`, the highest congestion step of a
#' window (its largest slack) costs this fraction of the slack penalty per kW,
#' on top of the penalty every kW and slot of congestion already pays. Below
#' 1, so the volume comes first; far above any energy price, so the peak
#' comes before the cost.
#'
#' @return numeric scalar
#' @keywords internal
#'
optimization_peak_weight <- function() {
  0.1
}


#' Rows of the peak term on grid-capacity slack
#'
#' A linear slack penalty prices every kW and slot missed alike, so among the
#' schedules that miss a capacity by the same volume the solver is indifferent
#' to how high the miss is in any one slot: with flat prices it may leave the
#' battery idle at the window's highest step and shave lower ones instead. The
#' epigraph term `z >= s_t` for every slot `t` that may miss the capacity,
#' with `z` priced, makes the highest miss cost on its own, so the solver
#' lowers it first, water-filling the miss across the slots that have one. It
#' adds one variable and one row per such slot, and keeps the problem linear.
#'
#' One `z` per direction (import, export) with any slot that may miss it.
#'
#' @param slack_idx list of integer vectors, the slack columns of each
#'   direction, one per slot of the window
#' @param slack_max list of numeric vectors, the slack's ceiling in each slot
#'   (see [optimization_slack_ceiling()]); slots at 0 cannot miss and get no
#'   row
#' @param nv integer, number of variables before the `z` columns
#'
#' @return list: `n`, the number of `z` columns (appended after `nv`); `ub`,
#'   their upper bounds; `A`, the rows `s_t - z <= 0` (a sparse matrix of
#'   `nv + n` columns, `NULL` when `n` is 0)
#' @keywords internal
#'
optimization_peak_rows <- function(slack_idx, slack_max, nv) {
  i <- integer(0)
  j <- integer(0)
  x <- numeric(0)
  ub <- numeric(0)
  nr <- 0L
  for (d in seq_along(slack_idx)) {
    soft <- which(slack_max[[d]] > 0)
    if (!length(soft)) {
      next
    }
    z <- nv + length(ub) + 1L
    r <- nr + seq_along(soft)
    i <- c(i, r, r)
    j <- c(j, slack_idx[[d]][soft], rep(z, length(soft)))
    x <- c(x, rep(1, length(soft)), rep(-1, length(soft)))
    nr <- nr + length(soft)
    ub <- c(ub, max(slack_max[[d]]))
  }
  if (!length(ub)) {
    return(list(n = 0L, ub = numeric(0), A = NULL))
  }
  list(
    n = length(ub),
    ub = ub,
    A = Matrix::sparseMatrix(i = i, j = j, x = x, dims = c(nr, nv + length(ub)))
  )
}


#' Hold a window at the least grid congestion it can be left with
#'
#' The order of `minimize_grid_congestion = "peak"` at a grid capacity the
#' window cannot meet, as a sequence of LPs on the flexible power `x`:
#'
#' 1. the least congestion volume, the sum over the slots of the net flow above
#'    the capacity;
#' 2. of those schedules, the lowest highest step, one per direction;
#' 3. of those, with `energy`, the most energy.
#'
#' It returns the bounds on `x` that only such schedules satisfy, and the
#' caller solves its own objective within them. Nothing is priced, so no weight
#' has to dominate the objective whatever its prices, the window's length or
#' the number of slots at the highest step, and the final problem has no
#' variable or row more than without congestion.
#'
#' The schedules of least volume are described with the duals `y` of the first
#' LP (complementary slackness: every optimum meets with equality each bound
#' and row whose dual is not 0). With `s` the congestion of a slot, a price of
#' 1 and the row `x - s <= limit`, the dual is between 0 and 1: below 1, `s` is
#' 0 in every optimum and the capacity is hard; above 0, the row is tight, so
#' the net flow is at the capacity or above it.
#'
#' Only the slots with a slack above 0 may miss their capacity. `lower` and
#' `upper` must keep the others within theirs, and admit `capacity + slack` in
#' these.
#'
#' @param A,lhs,rhs matrix and numeric vectors, the constraints on `x`
#' @param lower,upper numeric vectors, the box of `x`
#' @param net0 numeric vector, net flow without `x` (kW)
#' @param import_capacity,export_capacity numeric vectors, capacities of the
#'   net flow `net0 + x` and of its opposite
#' @param import_slack,export_slack numeric vectors, how far each slot may miss
#'   them (see [optimization_slack_ceiling()])
#' @param energy numeric vector or `NULL`, the energy each unit of `x` carries,
#'   when the window may carry less than all of it
#'
#' @return list with the new `lower`, `upper`, `lhs` and `rhs`, and `energy`,
#'   the least energy to carry (`NULL` without `energy`). `NULL` when no slot
#'   may miss its capacity or an LP has no solution.
#' @keywords internal
#'
optimization_least_congestion <- function(
  A,
  lhs,
  rhs,
  lower,
  upper,
  net0,
  import_capacity,
  export_capacity,
  import_slack,
  export_slack,
  energy = NULL
) {
  n <- length(net0)
  over_import <- which(import_slack > 0)
  over_export <- which(export_slack > 0)
  slot <- c(over_import, over_export)
  n_slack <- length(slot)
  if (n_slack == 0) {
    return(NULL)
  }
  # One row per slot and direction that may miss: `sign * x - s <= limit`
  direction <- rep(1:2, c(length(over_import), length(over_export)))
  sign <- c(1, -1)[direction]
  limit <- c(
    rep_len(import_capacity, n)[over_import] - net0[over_import],
    rep_len(export_capacity, n)[over_export] + net0[over_export]
  )
  A <- Matrix::Matrix(A, sparse = TRUE)
  nr <- nrow(A)
  capacity_rows <- nr + seq_len(n_slack)

  # Minimises `L` over [x, extra], with `extra` in the capacity rows through
  # the matrix `extra_cols`
  solve_lp <- function(L, extra_cols, extra_upper) {
    n_extra <- ncol(extra_cols)
    result <- highs::highs_solve(
      L = L,
      lower = c(lower, rep(0, n_extra)),
      upper = c(upper, extra_upper),
      A = rbind(
        cbind(A, Matrix::Matrix(0, nr, n_extra, sparse = TRUE)),
        cbind(
          Matrix::sparseMatrix(
            i = seq_len(n_slack),
            j = slot,
            x = sign,
            dims = c(n_slack, n)
          ),
          extra_cols
        )
      ),
      lhs = c(lhs, rep(-Inf, n_slack)),
      rhs = c(rhs, limit),
      control = optimization_highs_options()
    )
    if (
      identical(result$status_message, "Optimal") &&
        !is.null(result$primal_solution)
    ) {
      result
    }
  }

  # 1. The volume
  volume <- solve_lp(
    rep(c(0, 1), c(n, n_slack)),
    -Matrix::Diagonal(n_slack),
    c(import_slack[over_import], export_slack[over_export])
  )
  if (is.null(volume)) {
    return(NULL)
  }
  # HiGHS's duals are positive at a lower bound and negative at an upper one
  col_dual <- volume$solver_msg$col_dual[seq_len(n)]
  row_dual <- volume$solver_msg$row_dual
  price <- -row_dual[capacity_rows]
  row_dual <- row_dual[seq_len(nr)]
  nonzero <- 1e-6
  upper <- ifelse(col_dual > nonzero, lower, upper)
  lower <- ifelse(col_dual < -nonzero, upper, lower)
  rhs <- ifelse(row_dual > nonzero, lhs, rhs)
  lhs <- ifelse(row_dual < -nonzero, rhs, lhs)
  # The least and the most `sign * x` each slot may reach
  at_least <- ifelse(price > nonzero, limit, -Inf)
  at_most <- ifelse(
    price < 1 - nonzero,
    limit,
    limit + c(import_slack[over_import], export_slack[over_export])
  )
  tighten <- function(at_least, at_most) {
    imports <- direction == 1
    i <- slot[imports]
    e <- slot[!imports]
    lower[i] <<- pmax(lower[i], pmin(at_least[imports], upper[i]))
    upper[i] <<- pmax(pmin(upper[i], at_most[imports]), lower[i])
    upper[e] <<- pmin(upper[e], pmax(-at_least[!imports], lower[e]))
    lower[e] <<- pmin(pmax(lower[e], -at_most[!imports]), upper[e])
  }
  tighten(at_least, at_most)

  # 2. The highest step: X = [x, z], one z per direction
  directions <- unique(direction)
  highest <- solve_lp(
    rep(c(0, 1), c(n, length(directions))),
    -Matrix::sparseMatrix(
      i = seq_len(n_slack),
      j = match(direction, directions),
      x = 1,
      dims = c(n_slack, length(directions))
    ),
    rep(Inf, length(directions))
  )
  if (is.null(highest)) {
    return(NULL)
  }
  z <- highest$primal_solution[n + match(direction, directions)]
  tol <- optimization_solution_tolerance()
  tighten(rep(-Inf, n_slack), limit + pmax(z, 0) + tol)

  bounds <- list(lower = lower, upper = upper, lhs = lhs, rhs = rhs)

  # 3. The energy, within the bounds of 1 and 2
  if (!is.null(energy)) {
    kept <- highs::highs_solve(
      L = energy,
      lower = lower,
      upper = upper,
      A = A,
      lhs = lhs,
      rhs = rhs,
      maximum = TRUE,
      control = optimization_highs_options()
    )
    if (!identical(kept$status_message, "Optimal")) {
      return(NULL)
    }
    bounds$energy <- kept$objective_value - tol
  }
  bounds
}


#' Initial OSQP step size of a problem held at its least congestion
#'
#' The bounds of [optimization_least_congestion()] leave many slots a single
#' value, and from OSQP's default step (0.1) about one window in ten ran to the
#' iteration limit. From this one 60 random windows of 96 slots took 4475
#' iterations at most.
#'
#' @return numeric scalar
#' @keywords internal
#'
optimization_congestion_rho <- function() {
  0.01
}


optimization_objective_tolerance <- function() {
  1e-8
}


optimization_relative_gap_tolerance <- function() {
  1e-3
}


optimization_objective_gap <- function(lower_bound, incumbent) {
  (incumbent - lower_bound) / max(1, abs(lower_bound), abs(incumbent))
}


optimization_highs_options <- function(
  include_mip_gap = FALSE,
  time_limit = NULL,
  ...
) {
  # `threads = 1L` is intentional: callers typically parallelize at the
  # window level (e.g. via mirai + purrr::in_parallel), so letting HiGHS
  # spawn its own threads would oversubscribe the machine.
  args <- list(
    threads = 1L,
    log_to_console = FALSE
  )

  if (include_mip_gap) {
    args$mip_rel_gap <- optimization_relative_gap_tolerance()
  }

  if (!is.null(time_limit) && is.finite(time_limit) && time_limit > 0) {
    args$time_limit <- as.numeric(time_limit)
  }

  do.call(highs::highs_control, c(args, list(...)))
}


# `adaptive_rho = FALSE` fixes OSQP's step size `rho` at its initial value
# instead of adapting it as the iterations go. `rho` sets that initial value
# (OSQP's own, 0.1, when `NULL`).
solve_osqp <- function(P, q, A, lb, ub, adaptive_rho = TRUE, rho = NULL) {
  settings <- list(
    verbose = FALSE,
    eps_abs = 1e-6,
    eps_rel = 1e-6,
    polishing = TRUE,
    max_iter = 100000L
  )
  if (!adaptive_rho) {
    settings$adaptive_rho <- 0L
  }
  if (!is.null(rho)) {
    settings$rho <- rho
  }
  osqp_result <- tryCatch(
    {
      solver <- osqp::osqp(
        P = P,
        q = q,
        A = A,
        l = lb,
        u = ub,
        do.call(osqp::osqpSettings, settings)
      )
      solver@Solve()
    },
    error = function(e) {
      list(info = list(status_val = -7L, status = conditionMessage(e)))
    }
  )

  if (osqp_result$info$status_val %in% c(1L, 2L)) {
    list(result = list(status_message = "Optimal"), x = osqp_result$x)
  } else {
    list(result = list(status_message = osqp_result$info$status), x = NULL)
  }
}


optimization_normalize_quadratic <- function(
  P,
  tolerance = 1e-8,
  problem_name = "optimization"
) {
  if (is.null(P) || !is.matrix(P)) {
    return(NULL)
  }

  P_symmetric <- (P + t(P)) / 2
  if (max(abs(P_symmetric)) <= tolerance) {
    return(NULL)
  }

  eig <- eigen(P_symmetric, symmetric = TRUE, only.values = TRUE)
  if (any(eig$values < -tolerance)) {
    stop(sprintf("Error: %s objective must be convex", problem_name))
  }

  P_symmetric
}

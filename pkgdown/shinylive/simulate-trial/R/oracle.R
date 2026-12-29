# The oracle: the cheapest package within the bounds whose true marginal
# outcome at the target center reaches the goal. A real trial cannot know it.
# The simulation does, and measures each recommendation against it.
#
# The marginal outcome rises with the linear predictor, so the goal is
# eta(x) >= the linear predictor whose marginal outcome is the goal, which is
# beta' x >= `need` for the components. For linear costs this is a linear
# program, solved exactly by filling the components in order of effect per
# unit of cost (Nevo, Lok and Spiegelman 2021, section 2.5). For other costs
# the oracle searches a grid, then a finer one around its best point.
sim_oracle <- function(truth, settings, grid_points = NULL) {
  beta <- truth$effects
  p <- length(beta)
  lower <- settings$lower
  upper <- settings$upper
  z <- sim_target_z(truth, settings)
  eta_goal <- sim_marginal_inverse(settings$outcome_goal, truth$sigma_b, truth$outcome_type)
  need <- eta_goal - truth$intercept - truth$z_effect * z
  best_x <- ifelse(beta > 0, upper, lower)
  max_outcome <- sim_true_outcome(truth, matrix(best_x, 1), z)
  unreachable <- list(x = rep(NA_real_, p), cost = NA_real_, reachable = FALSE, max_outcome = max_outcome, unique = NA)
  if (sum(beta * best_x) < need - 1e-12) return(unreachable)

  linear <- all(lengths(settings$costs) <= 2)
  if (linear) {
    slope <- vapply(settings$costs, function(v) if (length(v) >= 2) v[2] else 0, numeric(1))
    x <- lower
    # a component with a negative effect stays at its lower bound, and one
    # that costs nothing per unit, or less, goes to the bound that helps
    free <- slope <= 0 & beta > 0
    x[free] <- upper[free]
    left <- need - sum(beta * x)
    ratio <- ifelse(beta > 0 & !free, beta / slope, -Inf)
    order_p <- order(ratio, decreasing = TRUE)
    for (q in order_p) {
      if (left <= 1e-12 || !is.finite(ratio[q])) break
      room <- upper[q] - x[q]
      step <- min(room, left / beta[q])
      x[q] <- x[q] + step
      left <- left - step * beta[q]
    }
    # two components with the same effect per cost give many optima
    used <- ratio[is.finite(ratio)]
    unique <- length(used) < 2 || !any(abs(diff(sort(used))) < 1e-9 * max(abs(used)))
    return(list(x = stats::setNames(x, names(beta)), cost = sim_cost(settings, x), reachable = TRUE,
                max_outcome = max_outcome, unique = unique))
  }

  if (is.null(grid_points)) grid_points <- if (p <= 2) 401 else 81
  search <- function(from, to, points) {
    grid <- as.matrix(expand.grid(lapply(seq_len(p), function(q) seq(from[q], to[q], length.out = points))))
    grid <- grid[as.vector(grid %*% beta) >= need - 1e-12, , drop = FALSE]
    costs <- sim_cost(settings, grid)
    i <- which.min(costs)
    list(x = as.vector(grid[i, ]), cost = costs[i])
  }
  best <- search(lower, upper, grid_points)
  # a second grid, 2 steps to each side of the best point, which it contains
  step <- (upper - lower) / (grid_points - 1)
  for (round in 1:2) {
    near <- search(pmax(best$x - 2 * step, lower), pmin(best$x + 2 * step, upper), 41)
    if (length(near$cost) && near$cost < best$cost) best <- near
    step <- step / 10
  }
  list(x = stats::setNames(best$x, names(beta)), cost = best$cost, reachable = TRUE,
       max_outcome = max_outcome, unique = NA)
}

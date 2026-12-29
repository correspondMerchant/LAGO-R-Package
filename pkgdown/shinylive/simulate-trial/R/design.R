# The design of a simulated trial, the settings of its optimization, and the
# checks made before anything runs.

# The design. `stage1` is a named package (one value per component), given to
# every intervention center of stage 1, or a data frame of packages with a
# column n_centers, one row per group of centers (a factorial start).
sim_design <- function(stages,
                       centers_per_stage,
                       patients_per_center,
                       control_fraction = 0.5,
                       stage1,
                       delivery_sd = 0,
                       confounding = 0,
                       delivery_max = Inf,
                       adjust_period = FALSE,
                       fixed_comparator = c("same_split", "repeat_stage1")) {
  fixed_comparator <- match.arg(fixed_comparator)
  stages <- as.integer(stages)
  centers <- rep_len(as.integer(centers_per_stage), stages)
  patients <- rep_len(as.integer(patients_per_center), stages)
  fraction <- rep_len(control_fraction, stages)
  n_control <- as.integer(round(fraction * centers))
  if (is.data.frame(stage1)) {
    cells <- stage1
  } else {
    cells <- as.data.frame(as.list(stage1))
    cells$n_centers <- centers[1] - n_control[1]
  }
  structure(list(
    stages = stages,
    centers = centers,
    patients = patients,
    control_fraction = fraction,
    n_control = n_control,
    stage1 = cells,
    delivery_sd = delivery_sd,
    confounding = confounding,
    delivery_max = delivery_max,
    adjust_period = isTRUE(adjust_period),
    fixed_comparator = fixed_comparator
  ), class = "sim_design")
}

# The goals, the bounds and the costs, which lago_optimization() is given.
# `costs` is a list with one vector of polynomial coefficients per component,
# as cost_list_of_vectors takes it: c(0, 3) is 3 per unit.
sim_settings <- function(lower, upper, costs, outcome_goal,
                         power_goal = NULL, power_goal_approach = "unconditional",
                         optimization_method = "numerical", target_z = NULL) {
  list(
    lower = lower, upper = upper, costs = costs, outcome_goal = outcome_goal,
    power_goal = power_goal, power_goal_approach = power_goal_approach,
    optimization_method = optimization_method, target_z = target_z
  )
}

# The center characteristic value the recommendation and the oracle target.
sim_target_z <- function(truth, settings) {
  if (is.null(settings$target_z)) truth$z_ref else settings$target_z
}

# The cost of packages x (a matrix, one row per package).
sim_cost <- function(settings, x) {
  x <- matrix(x, ncol = length(settings$costs))
  total <- numeric(nrow(x))
  for (p in seq_along(settings$costs)) {
    coef <- settings$costs[[p]]
    total <- total + as.vector(outer(x[, p], seq_along(coef) - 1, `^`) %*% coef)
  }
  total
}

# The cost of the packages that centers are asked to deliver (a matrix, one
# row per center), for the trial cost. A component planned at 0 is not
# delivered, so it costs nothing, not even the constant term of its cost.
sim_delivery_cost <- function(settings, x) {
  x <- matrix(x, ncol = length(settings$costs))
  total <- 0
  for (p in seq_along(settings$costs)) {
    used <- x[, p] > 0
    if (any(used)) total <- total + sum(sim_cost(replace(settings, "costs", list(settings$costs[p])), x[used, p]))
  }
  total
}

# The stage-1 package the recommendation of stage 2 shrinks toward when the
# goal looks out of reach: the package itself, or the mean of the factorial
# cells, weighted by their centers, inside the bounds.
sim_stage1_target <- function(design, settings, components) {
  cells <- as.matrix(design$stage1[, components, drop = FALSE])
  x <- colSums(cells * design$stage1$n_centers) / sum(design$stage1$n_centers)
  pmin(pmax(x, settings$lower), settings$upper)
}

# The checks made before a run. Each problem is a sentence that says what is
# wrong and what to do. `errors` stop the run, and `warnings` are shown with
# the results.
sim_check <- function(truth, design, settings) {
  errors <- character(0)
  warnings <- character(0)
  comps <- truth$components
  p <- length(comps)
  add_error <- function(...) errors <<- c(errors, paste0(...))
  add_warning <- function(...) warnings <<- c(warnings, paste0(...))

  if (p > 3) add_error("The page simulates at most 3 components, to keep a run short in the browser.")
  if (design$stages < 2) add_error("A LAGO trial needs at least 2 stages: one to learn from, and one to use what was learned.")
  if (length(settings$lower) != p || length(settings$upper) != p || length(settings$costs) != p) {
    add_error("Give a lower bound, an upper bound and a cost for each component.")
  } else if (any(settings$lower > settings$upper)) {
    add_error("A lower bound is above its upper bound.")
  }
  if (!all(comps %in% names(design$stage1))) add_error("The stage-1 package needs a value for each component.")
  fixed_controls <- vapply(seq_len(design$stages), function(k) sim_fixed_controls(design, k), integer(1))
  if (any(design$n_control < 1) || any(design$centers - design$n_control < 1) ||
      any(fixed_controls < 1) || any(design$centers - fixed_controls < 1)) {
    add_error(
      "Every stage needs at least one control center and one intervention center. ",
      "Raise the centers per stage, or change the control fraction."
    )
  }
  if (any(design$patients < 2)) add_error("Each center needs at least 2 patients.")
  # a continuous outcome is analyzed with one row per patient, so it is slower
  most <- if (truth$outcome_type == "binary") 1e6 else 1e5
  if (sum(as.numeric(design$centers) * design$patients) > most) {
    add_error("The page allows up to ", format(most, big.mark = ",", scientific = FALSE), " patients in all stages together for a ",
              truth$outcome_type, " outcome, to keep each run short in the browser.")
  }
  if (sum(design$centers) > 400) {
    add_error("The page allows up to 400 centers in all stages together, to keep each run short in the browser.")
  }
  counts <- design$stage1$n_centers
  if (any(!is.finite(counts)) || any(counts < 0) || any(abs(counts - round(counts)) > 1e-9)) {
    add_error("The number of centers of each stage-1 group must be a whole number, 0 or more.")
  }
  sd <- design$delivery_sd
  if (any(!is.finite(sd)) || any(sd < 0)) add_error("The delivery variation must be 0 or more.")
  if (!is.finite(design$confounding) || design$confounding < 0 || design$confounding > 0.9) {
    add_error("Confounding by indication must be between 0 and 0.9.")
  }
  if (!is.null(truth$characteristic) && !(truth$characteristic$sd > 0)) {
    add_error(
      "The characteristic's SD must be above 0. A characteristic that is the same in every center ",
      "cannot be told apart from the control rate: turn the characteristic off instead."
    )
  }
  if (sum(design$stage1$n_centers) != design$centers[1] - design$n_control[1]) {
    add_error(
      "The stage-1 groups have ", sum(design$stage1$n_centers), " centers, but stage 1 has ",
      design$centers[1] - design$n_control[1], " intervention centers. Make the counts add up."
    )
  }
  if (truth$outcome_type == "binary" && !(settings$outcome_goal > 0 && settings$outcome_goal < 1)) {
    add_error("The outcome goal of a binary outcome must be between 0 and 1.")
  }
  if (!is.null(settings$power_goal)) {
    if (truth$outcome_type != "binary") {
      add_error("The package has a power goal for binary outcomes only. Remove the power goal, or use a binary outcome.")
    }
    if (any(abs(design$control_fraction[-1] - 0.5) > 1e-9)) {
      add_warning(
        "The power goal assumes the next stage splits its centers evenly between the arms. ",
        "With another control fraction, the power it aims for is not the power the trial gets. ",
        "The results show the power the trial really gets."
      )
    }
    if (design$stages > 2) {
      add_warning(
        "The power goal treats the next stage as the last one, so with more than 2 stages ",
        "its early recommendations aim for the wrong total sample size."
      )
    }
    if (truth$sigma_b > 0 && (design$n_control[1] < 2 || design$centers[1] - design$n_control[1] < 2)) {
      add_error(
        "With an ICC above 0, the package's power goal needs at least 2 control and 2 intervention ",
        "centers in stage 1, to estimate the ICC's effect. Add centers to stage 1, raise its control ",
        "fraction, or set the ICC to 0."
      )
    }
  }
  terms <- 1 + p + !is.null(truth$characteristic)
  if (design$centers[1] < terms) {
    add_error(
      "Stage 1 has ", design$centers[1], " centers, but its model has ", terms, " terms (the control level, each component",
      if (!is.null(truth$characteristic)) " and the center characteristic", "), so it could not recommend a package for stage 2. ",
      "Add centers to stage 1."
    )
  }
  if (length(errors)) return(list(errors = errors, warnings = warnings))

  # a group with no centers delivers nothing, so it does not count here
  cells <- as.matrix(design$stage1[design$stage1$n_centers > 0, comps, drop = FALSE])
  if (any(sweep(cells, 2, settings$lower) < -1e-9) || any(sweep(cells, 2, settings$upper) > 1e-9)) {
    add_warning("A stage-1 package is outside the bounds. The recommendations will stay inside them.")
  }
  # stage 1 must tell the components apart: with the control package 0, the
  # stage-1 packages, and an intercept, the design needs rank p + 1
  packages <- unique(rbind(0, cells))
  if (qr(cbind(1, packages))$rank < p + 1) {
    sd <- rep_len(design$delivery_sd, p)
    message <- paste0(
      "Stage 1 cannot tell the ", p, " components apart: it has only ", nrow(packages) - 1,
      " different package(s) besides control. Use a factorial start, with groups of centers ",
      "that get different packages."
    )
    unused <- comps[colSums(abs(cells)) == 0]
    if (length(unused)) {
      # a component planned at 0 is not delivered, so nothing varies it
      add_error("No center of stage 1 gets ", paste(unused, collapse = " or "), ", so stage 1 cannot learn what it does. ",
                "Give it an amount above 0 in at least one stage-1 group.")
    } else if (all(sd == 0)) {
      add_error(message)
    } else {
      add_warning(message, " Here only the delivery variation tells them apart, which a trial cannot plan on.")
    }
  }
  df <- sum(design$centers) - design$stages - 1
  if (df < 3) {
    add_warning(
      "The trial has only ", sum(design$centers), " centers in all, so the center-level test has ",
      "little power. Add centers."
    )
  }
  # the fixed design repeats the stage-1 groups; when a later stage's
  # intervention centers do not split evenly among them, each run gives the
  # leftover centers to groups at random
  n_groups <- sum(design$stage1$n_centers > 0)
  share <- design$stage1$n_centers / sum(design$stage1$n_centers)
  uneven <- vapply(seq_len(design$stages)[-1], function(k) {
    n_treat <- design$centers[k] - sim_fixed_controls(design, k)
    any(abs(share * n_treat - round(share * n_treat)) > 1e-9)
  }, logical(1))
  if (n_groups > 1 && any(uneven)) {
    add_warning(
      "In stage ", paste(which(uneven) + 1, collapse = " and "), ", the fixed design's intervention ",
      "centers do not split evenly among the stage-1 groups, so each run gives the leftover centers ",
      "to groups at random. The comparison with LAGO is fair, but noisier than with an even split."
    )
  }
  if (!is.null(truth$period_effects) && !isTRUE(design$adjust_period)) {
    add_warning(
      "The outcome changes from stage to stage, but the analysis does not adjust for stage. The model then ",
      "mixes the stages, so the recommendations aim at a level between them, not at the stage-1 level the page ",
      "grades them at, and they can miss the goal. Tick Adjust the analysis for stage to see the difference."
    )
  }
  if (!is.null(truth$period_effects) && length(truth$period_effects) != design$stages) {
    add_error("Give one period effect per stage, with 0 for stage 1.")
  }
  if (any(design$confounding != 0) && all(rep_len(design$delivery_sd, p) == 0)) {
    add_warning("Confounding has no effect when every center delivers exactly the recommended package.")
  }
  if (any(design$confounding != 0) && truth$sigma_b == 0) {
    add_warning("Confounding links delivery to the center random effect, so it has no effect when the ICC is 0.")
  }
  flat <- comps[vapply(settings$costs, function(v) all(v[-1] == 0), logical(1))]
  if (length(flat)) {
    add_warning(
      "The cost of ", paste(flat, collapse = " and "), " is the same at every amount, so the recommendation has no cost ",
      "reason to use less of it. With cubic costs, the first number is a fixed cost: for a cost of 8 per unit, enter 0, 8."
    )
  }
  oracle <- sim_oracle(truth, settings)
  if (!oracle$reachable) {
    add_warning(
      "Under your guesses, no package within the bounds reaches the outcome goal (the best is ",
      format(signif(oracle$max_outcome, 3)), "). The trial will recommend a package that falls short."
    )
  }
  list(errors = errors, warnings = warnings)
}

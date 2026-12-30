# One simulated trial, from its first stage to its final analysis.
#
# Common random numbers: each replicate and stage has its own seed, and every
# random draw of a stage (the centers, their arms, characteristics and random
# effects, the delivery deviations, and one uniform or normal draw per
# patient) is made before the package of that stage is known. So the fixed
# design sees the same centers and patients as LAGO, a later stage never
# changes an earlier stage's data, and a replicate gives the same result
# whenever it runs.

# lago_optimization() of the installed package. The package is named in a
# variable, so shinylive's scan of the app's dependencies does not try to
# bundle it at export time: the page installs it at run time from the site's
# WebAssembly repository.
sim_package <- "LAGOtrials"
sim_lago_optimization <- function() get("lago_optimization", asNamespace(sim_package))

# The seed of one replicate and stage. The seed is first turned into a
# random start (the first draw of R's generator from that seed), then mixed
# with the replicate and the stage by multiplications modulo the prime
# 2^31 - 1 (the multiplier of Park and Miller's minimal standard generator),
# which are exact in double precision. Within one seed, every replicate and
# stage gets its own stream. Two seeds share a stream only by the chance of
# their random starts lining up, about 1 in 2 billion per pair of runs.
sim_stream_start <- function(seed) {
  sim_with_seed(seed, sample.int(2147483646L, 1))
}
sim_stream_seed <- function(seed, replicate, stage, start = sim_stream_start(seed)) {
  m <- 2147483647
  a <- 48271
  h <- ((as.numeric(start) %% m) * a) %% m
  h <- ((h + as.numeric(replicate) %% m) * a) %% m
  h <- ((h + stage) * a) %% m
  as.integer(h)
}

# Run `code` with its own random number stream, and leave the caller's as it was.
sim_with_seed <- function(seed, code) {
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had_seed) get(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit(
    if (had_seed) assign(".Random.seed", old, envir = globalenv()) else rm(".Random.seed", envir = globalenv()),
    add = TRUE
  )
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  code
}

# The random draws of one stage.
sim_draw_stage <- function(truth, design, seed, replicate, stage) {
  j <- design$centers[stage]
  n <- design$patients[stage]
  p <- length(truth$components)
  sim_with_seed(sim_stream_seed(seed, replicate, stage), {
    # one random order of the centers: the first n_control are the controls,
    # so a fixed design with another control count uses the same order
    order <- sample.int(j)
    control <- sort(order[seq_len(design$n_control[stage])])
    z <- if (is.null(truth$characteristic)) rep(0, j) else stats::rnorm(j, truth$characteristic$mean, truth$characteristic$sd)
    b_std <- stats::rnorm(j)
    xi <- matrix(stats::rnorm(j * p), j, p)
    patient <- if (truth$outcome_type == "binary") matrix(stats::runif(j * n), j, n) else matrix(stats::rnorm(j * n), j, n)
    # which stage-1 groups get the leftover centers in the fixed design, when
    # a later stage's centers do not split evenly among them
    tie <- stats::runif(nrow(design$stage1))
    list(control = control, order = order, z = z, b_std = b_std, xi = xi, patient = patient, tie = tie)
  })
}

# The data of one stage, given its draws and the packages the intervention
# centers are asked to deliver (one row per intervention center).
sim_stage_data <- function(truth, design, draws, stage, planned) {
  comps <- truth$components
  p <- length(comps)
  j <- design$centers[stage]
  n <- design$patients[stage]
  treat <- setdiff(seq_len(j), draws$control)
  delivered <- matrix(0, j, p, dimnames = list(NULL, comps))
  sd <- rep_len(design$delivery_sd, p)
  rho <- design$confounding
  deviation <- sweep(rho * draws$b_std[treat] + sqrt(1 - rho^2) * draws$xi[treat, , drop = FALSE], 2, sd, `*`)
  given <- planned + deviation
  # a component planned at 0 is not delivered at all, and no center delivers
  # less than 0 or more than its physical limit
  given[planned == 0] <- 0
  given <- pmax(given, 0)
  given <- sweep(given, 2, rep_len(design$delivery_max, p), pmin)
  delivered[treat, ] <- given
  period <- if (is.null(truth$period_effects)) 0 else truth$period_effects[stage]
  eta <- sim_eta(truth, delivered, draws$z, truth$sigma_b * draws$b_std, period)
  centers <- data.frame(
    center = paste0("s", stage, "c", seq_len(j)),
    period = stage,
    group = ifelse(seq_len(j) %in% treat, "treatment", "control"),
    stringsAsFactors = FALSE
  )
  centers <- cbind(centers, as.data.frame(delivered))
  if (!is.null(truth$characteristic)) centers[[truth$characteristic$name]] <- draws$z
  if (truth$outcome_type == "binary") {
    centers$proportion <- rowMeans(draws$patient < stats::plogis(eta))
    centers$center_sample_size <- n
    return(centers)
  }
  rows <- centers[rep(seq_len(j), each = n), , drop = FALSE]
  rows$y <- rep(eta, each = n) + truth$residual_sd * as.vector(t(draws$patient))
  rownames(rows) <- NULL
  rows
}

# The packages the intervention centers of a stage are asked to deliver: the
# stage-1 groups, or one package for every center.
sim_planned <- function(design, stage, draws, package, components) {
  n_treat <- design$centers[stage] - length(draws$control)
  if (is.null(package)) {
    cells <- design$stage1
    rows <- rep(seq_len(nrow(cells)), cells$n_centers)
    return(as.matrix(cells[rows, components, drop = FALSE]))
  }
  matrix(package, n_treat, length(components), byrow = TRUE, dimnames = list(NULL, components))
}

# One call of lago_optimization() on the data so far. It returns the
# recommendation, whether it was shrunk or the power goal could not be met,
# the warnings, and the error code when it failed.
sim_recommend <- function(data, truth, design, settings, stage, shrink_to, next_stage) {
  comps <- truth$components
  binary <- truth$outcome_type == "binary"
  args <- list(
    data = data,
    outcome_name = if (binary) "proportion" else "y",
    outcome_type = truth$outcome_type,
    input_data_structure = if (binary) "center_level" else "individual_level",
    intervention_components = comps,
    intervention_lower_bounds = settings$lower,
    intervention_upper_bounds = settings$upper,
    cost_list_of_vectors = settings$costs,
    outcome_goal = settings$outcome_goal,
    optimization_method = settings$optimization_method,
    prev_recommended_interventions = pmin(pmax(shrink_to, settings$lower), settings$upper),
    # each stage has new centers, so a fitted center effect would be of no use
    # for the next stage, and with one row per center it leaves nothing to fit
    include_center_effects = FALSE,
    include_confidence_set = FALSE,
    quiet = TRUE
  )
  if (!is.null(truth$characteristic)) {
    args$center_characteristics <- truth$characteristic$name
    args$center_characteristics_optimization_values <- sim_target_z(truth, settings)
  }
  # The analysis adjusts for stage when the design says so, whatever the
  # truth. The recommendation is made for the stage-1 level of the outcome,
  # the level the page grades it at and the oracle uses, so a trend does not
  # move the goal.
  if (isTRUE(design$adjust_period) && stage >= 2) {
    args$include_time_effects <- TRUE
    args$time_effect_optimization_value <- 1
  }
  if (!is.null(settings$power_goal) && next_stage) {
    args$power_goal <- settings$power_goal
    args$power_goal_approach <- settings$power_goal_approach
    args$num_centers_in_next_stage <- design$centers[stage + 1]
    args$patients_per_center_in_next_stage <- design$patients[stage + 1]
    # the trial plans with the guess about the ICC, which can be wrong
    icc <- sim_analysis_icc(if (is.null(settings$guess)) truth else settings$guess, settings$outcome_goal)
    if (!is.null(icc)) {
      args$icc <- icc
      args$power_goal_cluster_id <- "center"
    }
  }
  warned <- character(0)
  result <- tryCatch(
    withCallingHandlers(
      do.call(sim_lago_optimization(), args),
      warning = function(w) {
        warned <<- c(warned, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")
    ),
    error = function(e) e
  )
  if (inherits(result, "error")) {
    return(list(
      rec = rep(NA_real_, length(comps)), shrunk = NA, unreachable = NA, warnings = warned,
      error = if (!is.null(result$code)) result$code else "other", message = conditionMessage(result)
    ))
  }
  rec <- as.numeric(result$rec_int)
  # the optimizer can leave a component at 1e-14 instead of 0. A center is not
  # asked to deliver that, so it is 0 for the delivery and the costs.
  rec[settings$lower <= 0 & abs(rec) < 1e-6 * pmax(1, settings$upper - settings$lower)] <- 0
  list(
    rec = stats::setNames(rec, comps),
    shrunk = isTRUE(result$shrinking_method_used),
    unreachable = any(grepl("power goal cannot be reached", warned, fixed = TRUE)),
    warnings = warned, error = NA_character_, message = NA_character_
  )
}

# The final analysis of a trial: the final recommendation, and the tests. A
# null run needs only the tests, so it skips the recommendation, which is
# the slow part.
sim_final <- function(data, truth, design, settings, shrink_to, recommend = TRUE, method = "hc2") {
  comps <- truth$components
  final <- if (recommend) {
    sim_recommend(data, truth, design, settings, design$stages, shrink_to, next_stage = FALSE)
  } else {
    list(rec = stats::setNames(rep(NA_real_, length(comps)), comps), shrunk = NA, unreachable = NA,
         warnings = character(0), error = NA_character_, message = NA_character_)
  }
  characteristic <- if (is.null(truth$characteristic)) NULL else truth$characteristic$name
  centers <- sim_center_table(data, comps, characteristic, truth$outcome_type)
  outcome <- if (truth$outcome_type == "binary") "proportion" else "y"
  primary <- sim_test_center_means(centers, outcome, method)
  fit <- sim_fit_components(centers, comps, characteristic, isTRUE(design$adjust_period) && design$stages > 1, truth$outcome_type,
                            patient_data = if (truth$outcome_type == "continuous") data)
  naive <- sim_test_two_arm(centers, outcome, truth$outcome_type, data)
  list(final = final, primary = primary, fit = fit, naive = naive)
}

# One replicate: the LAGO trial and the fixed design on the same draws.
# Returns one row of results.
sim_replicate <- function(truth, design, settings, seed, replicate, recommend_final = TRUE) {
  comps <- truth$components
  stages <- design$stages
  draws <- lapply(seq_len(stages), function(k) sim_draw_stage(truth, design, seed, replicate, k))
  shrink_to <- sim_stage1_target(design, settings, comps)

  # LAGO: each stage after the first gets the package recommended from the
  # stages before it
  lago_data <- NULL
  package <- NULL
  recs <- list()
  lago_cost <- 0
  for (k in seq_len(stages)) {
    planned <- sim_planned(design, k, draws[[k]], package, comps)
    lago_cost <- lago_cost + sim_delivery_cost(settings, planned)
    lago_data <- rbind(lago_data, sim_stage_data(truth, design, draws[[k]], k, planned))
    if (k < stages) {
      step <- sim_recommend(lago_data, truth, design, settings, k, if (is.null(package)) shrink_to else package, TRUE)
      recs[[k]] <- step
      # a failed recommendation keeps the stage's package, as a real trial would
      if (!is.na(step$error)) {
        package <- if (is.null(package)) shrink_to else package
      } else {
        package <- step$rec
      }
    }
  }
  lago <- sim_final(lago_data, truth, design, settings, package, recommend_final,
                    method = sim_primary_method(design$n_control / design$centers, design$patients))

  # the fixed design: the stage-1 packages in every stage, with LAGO's
  # control centers, or with stage 1's control fraction ("repeat_stage1")
  fixed_data <- NULL
  fixed_cost <- 0
  for (k in seq_len(stages)) {
    d <- draws[[k]]
    if (k > 1) d$control <- sort(d$order[seq_len(sim_fixed_controls(design, k))])
    planned <- if (k == 1) sim_planned(design, 1, d, NULL, comps) else sim_planned_fixed(design, k, d, comps)
    fixed_cost <- fixed_cost + sim_delivery_cost(settings, planned)
    fixed_data <- rbind(fixed_data, sim_stage_data(truth, design, d, k, planned))
  }
  fixed <- sim_final(fixed_data, truth, design, settings, shrink_to, recommend_final,
                     method = sim_primary_method(sim_fixed_fractions(design), design$patients))

  row <- list(replicate = replicate)
  for (k in seq_along(recs)) {
    for (q in seq_along(comps)) row[[paste0("rec", k + 1, "_", comps[q])]] <- recs[[k]]$rec[[q]]
    row[[paste0("shrunk", k + 1)]] <- recs[[k]]$shrunk
    row[[paste0("unreachable", k + 1)]] <- recs[[k]]$unreachable
    row[[paste0("error", k + 1)]] <- recs[[k]]$error
  }
  for (arm in c("lago", "fixed")) {
    res <- if (arm == "lago") lago else fixed
    for (q in seq_along(comps)) {
      row[[paste0(arm, "_final_", comps[q])]] <- res$final$rec[[q]]
      row[[paste0(arm, "_beta_", comps[q])]] <- unname(res$fit$estimate[q])
      row[[paste0(arm, "_se_model_", comps[q])]] <- unname(res$fit$se_model[q])
      row[[paste0(arm, "_se_cr2_", comps[q])]] <- unname(res$fit$se_cr2[q])
      row[[paste0(arm, "_df_cr2_", comps[q])]] <- unname(res$fit$df_cr2[q])
    }
    row[[paste0(arm, "_final_shrunk")]] <- res$final$shrunk
    row[[paste0(arm, "_final_error")]] <- res$final$error
    row[[paste0(arm, "_primary")]] <- res$primary$reject
    row[[paste0(arm, "_cr2")]] <- res$fit$wald_cr2_reject
    row[[paste0(arm, "_wald_model")]] <- res$fit$wald_model_reject
    row[[paste0(arm, "_naive")]] <- res$naive$reject
    row[[paste0(arm, "_trial_cost")]] <- if (arm == "lago") lago_cost else fixed_cost
  }
  row$warnings <- paste(unique(unlist(c(lapply(recs, `[[`, "warnings"), lago$final$warnings))), collapse = " | ")
  as.data.frame(row, stringsAsFactors = FALSE)
}

# The control fraction of each stage of the fixed design.
sim_fixed_fractions <- function(design) {
  vapply(seq_len(design$stages), function(k) sim_fixed_controls(design, k) / design$centers[k], numeric(1))
}

# The number of control centers of the fixed design in a stage.
sim_fixed_controls <- function(design, stage) {
  if (identical(design$fixed_comparator, "repeat_stage1")) {
    return(as.integer(round(design$control_fraction[1] * design$centers[stage])))
  }
  design$n_control[stage]
}

# The packages of the fixed design in a later stage: the stage-1 groups again,
# spread over that stage's intervention centers in the same proportions. When
# they do not split evenly, the leftover centers go to the groups with the
# largest remainders, with ties broken at random by the stage's draws (made
# before any package is known), so no group is left out in every run.
sim_planned_fixed <- function(design, stage, draws, components) {
  n_treat <- design$centers[stage] - length(draws$control)
  cells <- design$stage1
  share <- cells$n_centers / sum(cells$n_centers)
  counts <- floor(share * n_treat + 1e-9)
  left <- n_treat - sum(counts)
  if (left > 0) {
    remainder <- round(share * n_treat - counts, 9)
    tie <- if (length(draws$tie) == nrow(cells)) draws$tie else seq_len(nrow(cells))
    extra <- order(-remainder, tie)[seq_len(left)]
    counts[extra] <- counts[extra] + 1
  }
  as.matrix(cells[rep(seq_len(nrow(cells)), counts), components, drop = FALSE])
}

# Many replicates, `null = TRUE` for the runs with no effect. `from` lets a
# run add replicates to an earlier one with the same seed.
sim_run <- function(truth, design, settings, n, seed = 1, null = FALSE, from = 1, progress = NULL) {
  if (null) truth <- sim_null_truth(truth)
  offset <- if (null) 1000000L else 0L
  rows <- vector("list", n)
  for (i in seq_len(n)) {
    rows[[i]] <- sim_replicate(truth, design, settings, seed, offset + from + i - 1L, recommend_final = !null)
    if (!is.null(progress)) progress(i, n)
  }
  out <- do.call(rbind, rows)
  out$null <- null
  out
}

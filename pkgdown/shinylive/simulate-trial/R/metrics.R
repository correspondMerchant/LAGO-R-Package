# The summaries of a simulation, each with its Monte Carlo (MC) standard
# error (Morris, White and Crowther 2019, Table 6).

# A share of the runs and its MC standard error. A missing value counts as
# "no": every run counts in every denominator.
sim_share <- function(x) {
  x <- !is.na(x) & as.logical(x)
  n <- length(x)
  p <- if (n) mean(x) else NA_real_
  c(estimate = p, mcse = if (n) sqrt(p * (1 - p) / n) else NA_real_, n = n)
}

# A mean and its MC standard error, over the runs where it is known.
sim_mean <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  c(estimate = if (n) mean(x) else NA_real_, mcse = if (n > 1) stats::sd(x) / sqrt(n) else NA_real_, n = n)
}

# A quantile and its MC standard error, by the bootstrap.
sim_quantile <- function(x, prob, boot = 200) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 2) return(c(estimate = NA_real_, mcse = NA_real_, n = n))
  est <- unname(stats::quantile(x, prob, type = 7))
  reps <- sim_with_seed(20261223, vapply(seq_len(boot), function(i) {
    unname(stats::quantile(x[sample.int(n, n, replace = TRUE)], prob, type = 7))
  }, numeric(1)))
  c(estimate = est, mcse = stats::sd(reps), n = n)
}

# A table row: a label, what it measures, and its estimate with MC error.
sim_row <- function(what, for_design, value) {
  data.frame(what = what, design = for_design, estimate = value[["estimate"]], mcse = value[["mcse"]],
             runs = value[["n"]], stringsAsFactors = FALSE)
}

# The tests: power (the runs with effects) and type I error (the null runs).
sim_summary_tests <- function(runs) {
  tests <- c(primary = "Center-level test (primary)", cr2 = "Cluster-robust test of the components",
             naive = "Naive two-arm test (package)", wald_model = "Naive test of the components")
  out <- list()
  for (null in c(FALSE, TRUE)) {
    part <- runs[runs$null == null, , drop = FALSE]
    if (!nrow(part)) next
    for (key in names(tests)) {
      for (arm in c("lago", "fixed")) {
        out[[length(out) + 1]] <- sim_row(tests[[key]], if (arm == "lago") "LAGO" else "Fixed", sim_share(part[[paste0(arm, "_", key)]]))
        out[[length(out)]]$measure <- if (null) "Type I error" else "Power"
      }
      # the paired difference, LAGO minus fixed, on the same draws
      d <- as.numeric(!is.na(part[[paste0("lago_", key)]]) & part[[paste0("lago_", key)]]) -
        as.numeric(!is.na(part[[paste0("fixed_", key)]]) & part[[paste0("fixed_", key)]])
      out[[length(out) + 1]] <- sim_row(tests[[key]], "LAGO minus fixed", sim_mean(d))
      out[[length(out)]]$measure <- if (null) "Type I error" else "Power"
    }
  }
  res <- do.call(rbind, out)
  # The two-arm tests count an effect only in the helpful direction, so their
  # type I error should be 2.5%, half of the two-sided 5%. The tests of the
  # components have no direction, so theirs should be 5%. A type I error is
  # flagged as too high when an exact binomial test says it is above its
  # level, with a Holm correction over the cells shown, so a valid test is
  # flagged in at most about 5% of simulations.
  directional <- res$what %in% tests[c("primary", "naive")]
  res$level <- ifelse(res$measure == "Type I error", ifelse(directional, 0.025, 0.05), NA_real_)
  cells <- res$measure == "Type I error" & res$design != "LAGO minus fixed"
  res$too_high <- FALSE
  if (any(cells)) {
    hits <- round(res$estimate[cells] * res$runs[cells])
    p_values <- stats::pbinom(hits - 1, res$runs[cells], res$level[cells], lower.tail = FALSE)
    res$too_high[cells] <- stats::p.adjust(p_values, "holm") < 0.05
  }
  res[, c("measure", "what", "design", "estimate", "mcse", "runs", "level", "too_high")]
}

# The recommendations: for each stage's recommendation and the final one, the
# true outcome it gives at the target center, how often it reaches the goal,
# its cost against the oracle, and how often it was shrunk or failed.
sim_summary_recommendations <- function(runs, truth, design, settings, oracle, success_margin = 0) {
  comps <- truth$components
  part <- runs[!runs$null, , drop = FALSE]
  if (!nrow(part)) return(NULL)
  z <- sim_target_z(truth, settings)
  rows <- list()
  add <- function(label, prefix, shrunk, error, unreachable = NULL) {
    x <- as.matrix(part[, paste0(prefix, comps), drop = FALSE])
    ok <- stats::complete.cases(x)
    outcome <- rep(NA_real_, nrow(x))
    outcome[ok] <- sim_true_outcome(truth, x[ok, , drop = FALSE], z)
    cost <- rep(NA_real_, nrow(x))
    cost[ok] <- sim_cost(settings, x[ok, , drop = FALSE])
    reach <- outcome >= settings$outcome_goal - 1e-9
    dist <- if (oracle$reachable) sqrt(rowSums(sweep(x, 2, oracle$x)^2)) else rep(NA_real_, nrow(x))
    mean_outcome <- sim_mean(outcome)
    low <- sim_quantile(outcome, 0.025)
    high <- sim_quantile(outcome, 0.975)
    reached <- sim_share(reach)
    extra <- if (oracle$reachable) sim_mean(cost - oracle$cost) else c(estimate = NA_real_, mcse = NA_real_)
    shrunk_share <- sim_share(shrunk)
    out_of_reach <- if (is.null(unreachable)) c(estimate = NA_real_, mcse = NA_real_) else sim_share(unreachable)
    failed_share <- sim_share(!is.na(error))
    row <- data.frame(
      recommendation = label,
      outcome_mean = mean_outcome[["estimate"]],
      outcome_mean_mcse = mean_outcome[["mcse"]],
      outcome_low = low[["estimate"]],
      outcome_low_mcse = low[["mcse"]],
      outcome_median = sim_quantile(outcome, 0.5)[["estimate"]],
      outcome_high = high[["estimate"]],
      outcome_high_mcse = high[["mcse"]],
      reach_goal = reached[["estimate"]],
      reach_goal_mcse = reached[["mcse"]],
      extra_cost = extra[["estimate"]],
      extra_cost_mcse = extra[["mcse"]],
      distance = if (oracle$reachable) sim_mean(dist)[["estimate"]] else NA_real_,
      shrunk = shrunk_share[["estimate"]],
      shrunk_mcse = shrunk_share[["mcse"]],
      power_goal_unreachable = out_of_reach[["estimate"]],
      power_goal_unreachable_mcse = out_of_reach[["mcse"]],
      failed = failed_share[["estimate"]],
      failed_mcse = failed_share[["mcse"]],
      stringsAsFactors = FALSE
    )
    rows[[length(rows) + 1]] <<- row
  }
  for (k in seq_len(design$stages - 1) + 1) {
    add(paste("Stage", k, "package (LAGO)"), paste0("rec", k, "_"), part[[paste0("shrunk", k)]], part[[paste0("error", k)]],
        if (!is.null(settings$power_goal)) part[[paste0("unreachable", k)]])
  }
  add("Final package (LAGO)", "lago_final_", part$lago_final_shrunk, part$lago_final_error)
  add("Final package (fixed design)", "fixed_final_", part$fixed_final_shrunk, part$fixed_final_error)
  do.call(rbind, rows)
}

# P(LAGO success): the primary test finds an effect AND the final package
# really reaches the goal, less a margin. The same for the fixed design. An
# unbiased final package lands below the goal about half the time, so with a
# margin of 0 P(success) is near half the power at most. It is shown at the
# margin asked for and at a few others.
sim_summary_success <- function(runs, truth, settings, success_margin = 0) {
  part <- runs[!runs$null, , drop = FALSE]
  if (!nrow(part)) return(NULL)
  comps <- truth$components
  z <- sim_target_z(truth, settings)
  outcome_of <- function(arm) {
    x <- as.matrix(part[, paste0(arm, "_final_", comps), drop = FALSE])
    ok <- stats::complete.cases(x)
    outcome <- rep(NA_real_, nrow(x))
    outcome[ok] <- sim_true_outcome(truth, x[ok, , drop = FALSE], z)
    outcome
  }
  outcomes <- list(lago = outcome_of("lago"), fixed = outcome_of("fixed"))
  margins <- sort(unique(c(success_margin, if (truth$outcome_type == "binary") c(0, 0.01, 0.02, 0.05) else NULL)))
  rows <- lapply(margins, function(margin) {
    success <- function(arm) {
      reject <- part[[paste0(arm, "_primary")]]
      !is.na(reject) & reject & !is.na(outcomes[[arm]]) & outcomes[[arm]] >= settings$outcome_goal - margin - 1e-9
    }
    s_lago <- success("lago")
    s_fixed <- success("fixed")
    out <- rbind(
      sim_row("P(success)", "LAGO", sim_share(s_lago)),
      sim_row("P(success)", "Fixed", sim_share(s_fixed)),
      sim_row("P(success)", "LAGO minus fixed", sim_mean(as.numeric(s_lago) - as.numeric(s_fixed)))
    )
    out$margin <- margin
    out$chosen <- abs(margin - success_margin) < 1e-12
    out
  })
  do.call(rbind, rows)
}

# The component effects: the estimates of the LAGO trial against the value a
# fit without center random effects converges to, with the model and the
# cluster-robust standard errors and the coverage of their 95% intervals.
sim_summary_effects <- function(runs, truth) {
  part <- runs[!runs$null, , drop = FALSE]
  if (!nrow(part)) return(NULL)
  target <- sim_marginal_effects(truth)
  rows <- lapply(truth$components, function(comp) {
    est <- part[[paste0("lago_beta_", comp)]]
    se_m <- part[[paste0("lago_se_model_", comp)]]
    se_r <- part[[paste0("lago_se_cr2_", comp)]]
    df_r <- part[[paste0("lago_df_cr2_", comp)]]
    # the model interval uses the normal, the cluster-robust one t with its
    # Bell-McCaffrey degrees of freedom
    cover <- function(se, q) abs(est - target[[comp]]) <= q * se
    mean_est <- sim_mean(est)
    cover_model <- sim_share(cover(se_m, stats::qnorm(0.975)))
    cover_cr2 <- sim_share(cover(se_r, stats::qt(0.975, pmax(df_r, 1))))
    data.frame(
      component = comp,
      true_effect = truth$effects[[comp]],
      target = target[[comp]],
      mean_estimate = mean_est[["estimate"]],
      bias = mean_est[["estimate"]] - target[[comp]],
      bias_mcse = mean_est[["mcse"]],
      empirical_sd = stats::sd(est, na.rm = TRUE),
      mean_model_se = mean(se_m, na.rm = TRUE),
      mean_cr2_se = mean(se_r, na.rm = TRUE),
      coverage_model = cover_model[["estimate"]],
      coverage_model_mcse = cover_model[["mcse"]],
      coverage_cr2 = cover_cr2[["estimate"]],
      coverage_cr2_mcse = cover_cr2[["mcse"]],
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# The cost of the trial: the cost of the packages its intervention centers
# were asked to deliver, summed over the centers of all stages. Control
# centers, and components planned at 0, cost nothing.
sim_summary_trial_cost <- function(runs) {
  part <- runs[!runs$null, , drop = FALSE]
  if (!nrow(part) || is.null(part$lago_trial_cost)) return(NULL)
  rbind(
    sim_row("Trial cost", "LAGO", sim_mean(part$lago_trial_cost)),
    sim_row("Trial cost", "Fixed", sim_mean(part$fixed_trial_cost)),
    sim_row("Trial cost", "LAGO minus fixed", sim_mean(part$lago_trial_cost - part$fixed_trial_cost))
  )
}

# In how many LAGO trials each kind of warning of the package came up, the
# null runs included. A run counts once for each kind. A value at the end of a
# warning, such as the observed mean, is dropped, so one kind of warning is
# one row.
sim_summary_warnings <- function(runs) {
  kinds <- lapply(strsplit(runs$warnings[nzchar(runs$warnings)], " | ", fixed = TRUE), function(w) {
    kind <- sub("(:|\\.\\s|\\.$|\n).*$", "", trimws(w))
    unique(sub(", which is [-+0-9.e]+$", "", kind))
  })
  if (!length(kinds)) return(data.frame(warning = character(0), runs = integer(0)))
  counts <- sort(table(unlist(kinds)), decreasing = TRUE)
  data.frame(warning = names(counts), runs = as.integer(counts), stringsAsFactors = FALSE)
}

# Everything, for the page.
sim_summarize <- function(runs, truth, design, settings, success_margin = 0) {
  oracle <- sim_oracle(truth, settings)
  list(
    tests = sim_summary_tests(runs),
    success = sim_summary_success(runs, truth, settings, success_margin),
    recommendations = sim_summary_recommendations(runs, truth, design, settings, oracle, success_margin),
    effects = sim_summary_effects(runs, truth),
    trial_cost = sim_summary_trial_cost(runs),
    warnings = sim_summary_warnings(runs),
    oracle = oracle,
    n_runs = sum(!runs$null),
    n_null = sum(runs$null)
  )
}

# What the guesses imply, before anything runs.
sim_truth_card <- function(truth, design, settings) {
  comps <- truth$components
  z <- sim_target_z(truth, settings)
  oracle <- sim_oracle(truth, settings)
  out <- function(x) sim_true_outcome(truth, matrix(x, 1), z)
  cond <- function(x) {
    eta <- sim_eta(truth, matrix(x, 1), z)
    if (truth$outcome_type == "binary") stats::plogis(eta) else eta
  }
  zero <- rep(0, length(comps))
  cells <- as.matrix(design$stage1[, comps, drop = FALSE])
  lines <- data.frame(
    item = c("No intervention (control)", paste("Stage-1 package", apply(cells, 1, function(r) paste(format(r), collapse = ", "))),
             "Every component at its upper bound", "Best package (oracle)"),
    marginal = c(out(zero), apply(cells, 1, out), out(settings$upper), if (oracle$reachable) out(oracle$x) else NA),
    conditional = c(cond(zero), apply(cells, 1, cond), cond(settings$upper), if (oracle$reachable) cond(oracle$x) else NA),
    cost = c(sim_cost(settings, zero), sim_cost(settings, cells), sim_cost(settings, settings$upper),
             if (oracle$reachable) oracle$cost else NA),
    stringsAsFactors = FALSE
  )
  icc_outcome <- if (truth$outcome_type == "binary") sim_icc_outcome(truth$sigma_b, out(zero)) else truth$icc
  icc_latent <- if (truth$outcome_type == "binary") truth$sigma_b^2 / (truth$sigma_b^2 + pi^2 / 3) else truth$icc
  marginal_or <- NULL
  if (truth$outcome_type == "binary") {
    marginal_or <- vapply(seq_along(comps), function(q) {
      one <- zero
      one[q] <- 1
      p1 <- out(one)
      p0 <- out(zero)
      (p1 / (1 - p1)) / (p0 / (1 - p0))
    }, numeric(1))
    names(marginal_or) <- comps
  }
  list(
    outcomes = lines,
    oracle = oracle,
    goal = settings$outcome_goal,
    icc_outcome = icc_outcome,
    icc_latent = icc_latent,
    marginal_odds_ratios = marginal_or,
    conditional_odds_ratios = if (truth$outcome_type == "binary") exp(truth$effects) else NULL
  )
}

# Several settings side by side: the designs a user saved, or one design under
# other guesses. Each is a named item with its own configuration. All items
# run with one seed, so run r of one item and run r of another use the same
# random streams, and the differences are paired by run. Items with the same
# centers and patients then share every random draw.

# What one run of an item says, one row per run.
sim_measures <- function(runs, truth, settings, success_margin = 0) {
  part <- runs[!runs$null, , drop = FALSE]
  x <- as.matrix(part[, paste0("lago_final_", truth$components), drop = FALSE])
  ok <- stats::complete.cases(x)
  outcome <- rep(NA_real_, nrow(x))
  outcome[ok] <- sim_true_outcome(truth, x[ok, , drop = FALSE], sim_target_z(truth, settings))
  yes <- function(v) as.numeric(!is.na(v) & v)
  within <- function(margin) yes(outcome >= settings$outcome_goal - margin - 1e-9)
  data.frame(
    replicate = part$replicate,
    power = yes(part$lago_primary),
    fixed_power = yes(part$fixed_primary),
    reach_goal = within(0),
    success = yes(part$lago_primary) * within(success_margin),
    trial_cost = part$lago_trial_cost
  )
}

# The table of a comparison: each item's measures with their MC standard
# errors, and their differences from the first item, paired by run.
sim_compare <- function(items, runs, success_margin = 0) {
  measures <- lapply(seq_along(items), function(i) {
    sim_measures(runs[[i]], items[[i]]$cfg$truth, items[[i]]$cfg$settings, success_margin)
  })
  keys <- setdiff(names(measures[[1]]), "replicate")
  rows <- lapply(seq_along(items), function(i) {
    m <- measures[[i]]
    both <- intersect(m$replicate, measures[[1]]$replicate)
    row <- data.frame(name = items[[i]]$name, runs = nrow(m), stringsAsFactors = FALSE)
    for (key in keys) {
      value <- if (key == "trial_cost") sim_mean(m[[key]]) else sim_share(m[[key]] > 0)
      change <- sim_mean(m[[key]][match(both, m$replicate)] - measures[[1]][[key]][match(both, measures[[1]]$replicate)])
      row[[key]] <- value[["estimate"]]
      row[[paste0(key, "_mcse")]] <- value[["mcse"]]
      row[[paste0(key, "_change")]] <- if (i == 1) NA_real_ else change[["estimate"]]
      row[[paste0(key, "_change_mcse")]] <- if (i == 1) NA_real_ else change[["mcse"]]
    }
    row
  })
  do.call(rbind, rows)
}

# What the user guesses, or wants the trial to reach, as opposed to what they
# plan. Designs compare fairly only when these are the same.
sim_guesses <- function(cfg) {
  truth <- unclass(cfg$truth)
  trend <- if (is.null(truth$period_effects)) 0 else truth$period_effects[2]
  truth$period_effects <- NULL
  goals <- cfg$settings[c("lower", "upper", "costs", "outcome_goal")]
  list(truth = truth, trend = trend, goals = goals, z = sim_target_z(cfg$truth, cfg$settings),
       delivery_sd = cfg$design$delivery_sd, confounding = cfg$design$confounding)
}
sim_same_guesses <- function(cfgs) {
  first <- sim_guesses(cfgs[[1]])
  all(vapply(cfgs[-1], function(cfg) isTRUE(all.equal(sim_guesses(cfg), first, tolerance = 1e-9)), logical(1)))
}

# The truth again with some of its guesses changed.
sim_change_truth <- function(truth, effects = truth$effects, icc = truth$icc, control = truth$control_outcome,
                             residual_sd = truth$residual_sd) {
  sim_truth(truth$outcome_type, control, effects,
            control_outcome_scale = truth$control_outcome_scale, characteristic = truth$characteristic,
            icc = icc, icc_scale = truth$icc_scale, period_effects = truth$period_effects, residual_sd = residual_sd)
}

# Whether some package within the bounds reaches the goal.
sim_goal_reachable <- function(truth, settings) {
  best <- ifelse(truth$effects > 0, settings$upper, settings$lower)
  sim_true_outcome(truth, matrix(best, 1), sim_target_z(truth, settings)) >= settings$outcome_goal - 1e-9
}

# One design under other guesses, one guess at a time. `off` says how far off
# each guess is: a share for the effects and the residual SD, and an amount
# for the ICC and the control outcome. NULL leaves a guess alone. The trial
# itself does not know that its guesses are wrong, so a power goal still
# plans with the ICC of the first guess (`settings$guess`).
sim_what_if <- function(cfg, off) {
  truth <- cfg$truth
  show <- function(x) format(round(x, 6), digits = 6, scientific = FALSE, trim = TRUE)
  items <- list(list(name = "Your guesses", guess = "", cfg = cfg, reachable = sim_goal_reachable(truth, cfg$settings)))
  skipped <- character(0)
  add <- function(guess, name, change) {
    changed <- tryCatch(change(), error = function(e) NULL)
    if (is.null(changed)) {
      skipped <<- c(skipped, name)
      return(invisible())
    }
    other <- cfg
    other$truth <- changed
    other$settings$guess <- truth
    items[[length(items) + 1]] <<- list(name = name, guess = guess, cfg = other, reachable = sim_goal_reachable(changed, cfg$settings))
  }
  if (!is.null(off$effects)) {
    share <- show(100 * off$effects)
    add("effects", paste0("Effects ", share, "% weaker"), function() sim_change_truth(truth, effects = truth$effects * (1 - off$effects)))
    add("effects", paste0("Effects ", share, "% stronger"), function() sim_change_truth(truth, effects = truth$effects * (1 + off$effects)))
  }
  if (!is.null(off$icc)) {
    # the ICC cannot go below 0 or above the page's limit
    low <- max(truth$icc - off$icc, 0)
    high <- min(truth$icc + off$icc, 0.95)
    if (high > truth$icc) add("ICC", paste("ICC of", show(high)), function() sim_change_truth(truth, icc = high))
    if (low < truth$icc) add("ICC", paste("ICC of", show(low)), function() sim_change_truth(truth, icc = low))
  }
  if (!is.null(off$control)) {
    what <- if (truth$outcome_type == "binary") "Control rate of" else "Control mean of"
    for (control in truth$control_outcome + c(-1, 1) * off$control) {
      local({
        value <- control
        add("control outcome", paste(what, show(value)), function() sim_change_truth(truth, control = value))
      })
    }
  }
  if (!is.null(off$residual_sd) && truth$outcome_type == "continuous") {
    for (sd in truth$residual_sd * (1 + c(1, -1) * off$residual_sd)) {
      local({
        value <- sd
        add("residual SD", paste("Residual SD of", show(value)), function() sim_change_truth(truth, residual_sd = value))
      })
    }
  }
  list(items = items, skipped = skipped)
}

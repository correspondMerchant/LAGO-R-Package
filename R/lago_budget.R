#' Budget-constrained LAGO optimization
#'
#' @description Answers the reverse of the usual LAGO question. Instead of "what
#' is the least costly intervention that reaches an outcome goal?"
#' ([lago_optimization()]), `lago_budget()` asks "given a fixed budget, what is
#' the best outcome I can reach, and with which intervention?".
#'
#' The best-outcome-within-budget intervention always lies on the same
#' least-cost frontier that [lago_optimization()] traces out (for any target
#' outcome, the cheapest way to reach it is what the optimizer already finds), so
#' `lago_budget()` sweeps the outcome goal across the outcome's range with
#' [lago_sensitivity()], reads the recommended cost and estimated outcome at each
#' goal, and returns the reachable goal whose recommended cost is highest without
#' exceeding the budget (for `outcome_goal_intention = "maximize"`; the lowest
#' reachable outcome within budget for `"minimize"`). It does not touch the
#' optimizer internals, so it inherits the same model, cost functions and bounds.
#'
#' @param object An optional `lago` result from [lago_optimization()]. When
#' supplied, the baseline optimization arguments are read from the call it
#' carries, so the whole call need not be retyped, and anything in `...`
#' overrides those stored values. When `NULL` (the default), the baseline
#' arguments come from `...`. Passing a non-`lago` object, or a `lago` result
#' from a version that did not record its call arguments, is an error.
#' @param ... The baseline [lago_optimization()] arguments (the user's own
#' optimization call), forwarded unchanged to every run. `outcome_goal` is
#' swept and so need not be supplied; `include_confidence_set` and `quiet` are
#' overridden (the confidence set is never computed during the search).
#' @param budget A single positive, finite numeric value. The maximum total cost
#' allowed, in the same units as the supplied `cost_list_of_vectors` (or
#' `unit_costs`).
#' @param n_grid A single whole number (>= 2) giving how many outcome goals to try
#' across the outcome's range. Larger values give a finer, more precise answer
#' at the cost of more optimization runs. A second refinement pass tries
#' `n_grid` more goals strictly inside the gap at the affordability boundary,
#' and that gap is then halved one run at a time until it is narrower than
#' 1/10000 of the range of the reached estimated outcomes and the cost at the
#' boundary is known to within 1/10000 of the spread of the reached costs, so
#' the answer does not depend much on `n_grid`. These tolerances are never
#' looser than 1/10000 of the goal range and of the budget. Near the best
#' reachable outcome, where the cost is not known until the goal gets very
#' close to that outcome, the halving goes on until the gap is narrower than
#' 1e-9 of that range of reached outcomes.
#' Default 25.
#' @param quiet A boolean forwarded to [lago_optimization()] via
#' [lago_sensitivity()]. Defaults to `TRUE` so the search is not noisy.
#'
#' @details The candidate outcome goals span the outcome's range: `(0, 1)` for a
#' binary outcome, or the observed range of the outcome column (padded by half a
#' span on each side) for a continuous one. Each goal is one
#' [lago_optimization()] run with the confidence set off. A goal beyond the
#' reachable range does not error: the optimizer's shrinking method returns a
#' recommendation whose estimated outcome falls short of the goal, so such a goal
#' is not counted as genuinely reached and does not become a candidate (only
#' goals the recommendation actually delivers are considered). Among the reached
#' goals whose recommended cost is at most `budget`, the one with the best
#' estimated outcome is chosen (largest for `"maximize"`, smallest for
#' `"minimize"`). Goals that tie on the estimated outcome return the same
#' intervention, and the one furthest in the improving direction is taken. The
#' grid is extended in the improving direction until goals stop being reached
#' or affordable, up to 30 times with a warning if that is not enough. When no
#' reached goal is affordable, the grid is also extended in the other direction,
#' towards the cheaper and worse outcomes, until a reached goal is affordable or
#' the cheapest reached goal stops getting cheaper. A refinement sweep and a
#' bisection are then run near the affordability boundary to tighten the
#' estimate.
#'
#' If no reachable goal is affordable (the budget is below the cost of even the
#' cheapest reachable intervention), the result has `feasible = FALSE` and `NA`
#' recommendation fields. If every reachable goal is affordable, the budget does
#' not bind (`binding = FALSE`) and the maximum reachable outcome is returned.
#' If [lago_optimization()] fails for every goal of a sweep, for example because
#' the outcome model cannot be fitted or the outcome has no finite value, the
#' result has `feasible = FALSE`, the
#' warning and the printed result give the error of the first failed run, and
#' `run_error` holds it.
#'
#' @return An object of class `"lago_budget"`, a list with:
#' \describe{
#'   \item{budget}{The supplied budget.}
#'   \item{feasible}{`TRUE` if at least one reachable intervention was
#'   affordable.}
#'   \item{binding}{`TRUE` if the budget constrained the choice: an outcome at
#'   least as good, up to round off, was reachable with another intervention
#'   that cost more than the budget. `FALSE` if the best reachable outcome was
#'   already affordable.}
#'   \item{rec_int}{The recommended intervention (one value per component), or
#'   `NA` when not `feasible`.}
#'   \item{rec_int_cost}{Its cost (at most `budget`), or `NA`.}
#'   \item{est_outcome}{Its estimated outcome, or `NA`.}
#'   \item{outcome_goal}{The outcome goal that produced the recommendation
#'   (equal to `est_outcome` up to the grid resolution), or `NA`.}
#'   \item{frontier}{A `data.frame` of the reachable goals searched (the
#'   cost/outcome tradeoff curve): `outcome_goal`, `rec_int_cost`, `est_outcome`,
#'   `affordable`, `status`.}
#'   \item{component_names}{The intervention component names.}
#'   \item{intention}{The `outcome_goal_intention` used.}
#'   \item{run_error}{The error of the first failed run when every run of a
#'   sweep failed, otherwise `NULL`.}
#'   \item{run_error_code}{The code of that error from [lago_error_codes()],
#'   `NA` when it was not a LAGO error, or `NULL` when `run_error` is `NULL`.}
#' }
#' The object carries the attribute `power_goal_used`, `TRUE` when the search
#' had a power goal. Every run then has to reach the outcome the power goal
#' implies, so the cheapest intervention named when no recommendation fits the
#' budget is the cheapest one that reaches that outcome.
#'
#' @examples
#' \donttest{
#' # How good an outcome can a budget of 100 buy? (mtcars, continuous.)
#' b <- lago_budget(
#'   data = mtcars,
#'   outcome_name = "mpg",
#'   outcome_type = "continuous",
#'   glm_family = "gaussian",
#'   link = "identity",
#'   intervention_components = c("gear", "qsec"),
#'   intervention_lower_bounds = c(0, 0),
#'   intervention_upper_bounds = c(10, 350),
#'   cost_list_of_vectors = list(c(0, 4), c(4, 6)),
#'   outcome_goal_intention = "maximize",
#'   budget = 100
#' )
#' b
#' plot(b)
#'
#' # Reuse a fitted result's call instead of retyping it.
#' opt <- lago_optimization(
#'   data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
#'   glm_family = "gaussian", link = "identity",
#'   intervention_components = c("gear", "qsec"),
#'   intervention_lower_bounds = c(0, 0),
#'   intervention_upper_bounds = c(10, 350),
#'   cost_list_of_vectors = list(c(0, 4), c(4, 6)),
#'   outcome_goal = 30, outcome_goal_intention = "maximize",
#'   include_confidence_set = FALSE, quiet = TRUE
#' )
#' lago_budget(opt, budget = 100)
#' }
#'
#' @family LAGO functions
#' @seealso [lago_optimization()], [lago_sensitivity()]
#' @export
lago_budget <- function(object = NULL, ..., budget, n_grid = 25L,
                        quiet = TRUE) {
  dots <- list(...)

  # Resolve the baseline optimization arguments the same way lago_sensitivity()
  # does: from a fitted result's stored call (with `...` overriding), or from
  # `...` directly. We only need a few of them here to build the goal grid; the
  # full set is forwarded to lago_sensitivity() below.
  if (!is.null(object)) {
    base <- merge_call_args(stored_call_args(object), dots)
  } else {
    base <- dots
  }

  # --- validate budget / n_grid --------------------------------------------
  if (missing(budget) || !is.numeric(budget) || length(budget) != 1L ||
    !is.finite(budget) || budget <= 0) {
    lago_abort("budget_invalid", "`budget` must be a single positive, finite numeric value.",
      argument = "budget", fix = "Give budget as one positive number."
    )
  }
  # a fraction or text is refused rather than cut down to a whole number
  if (!is.numeric(n_grid) || length(n_grid) != 1L || !is.finite(n_grid) ||
    n_grid != round(n_grid) || n_grid < 2 || n_grid > .Machine$integer.max) {
    lago_abort("n_grid_invalid", paste(
      "`n_grid` must be a single integer >= 2, a whole number and not a",
      "fraction or text."
    ), argument = "n_grid", fix = "Give n_grid as one whole number of 2 or more.")
  }
  n_grid <- as.integer(n_grid)

  data <- base$data
  outcome_name <- base$outcome_name
  outcome_type <- base$outcome_type
  intention <- base$outcome_goal_intention
  if (is.null(intention)) intention <- "maximize"
  maximize <- !identical(intention, "minimize")
  if (is.null(data) || is.null(outcome_name) || is.null(outcome_type)) {
    lago_abort("budget_inputs_missing", paste(
      "`data`, `outcome_name` and `outcome_type` must be available (via",
      "`object` or `...`) to run a budget search."
    ), fix = "Pass a lago_optimization() result as object or give data, outcome_name and outcome_type.")
  }
  # each component gets a column of the search table, next to these fixed ones
  components <- if (isTRUE(base$include_interaction_terms) && !is.null(base$main_components)) {
    base$main_components
  } else {
    base$intervention_components
  }
  reserved <- c(
    "outcome_goal", "rec_int_cost", "est_outcome", "status", "reached",
    "out_of_reach", "affordable"
  )
  clashing <- intersect(gsub("`", "", components), reserved)
  if (length(clashing) > 0) {
    lago_abort("component_name_reserved", paste0(
      "The intervention component(s) ", paste0("'", clashing, "'", collapse = ", "),
      " have the name of a column lago_budget() uses in its search (",
      paste(reserved, collapse = ", "), "). Rename them in the data."
    ), argument = "intervention_components", fix = "Rename these component columns in the data.")
  }
  if (!outcome_name %in% names(data)) {
    lago_abort("budget_outcome_not_in_data",
      sprintf("`outcome_name` \"%s\" is not a column of `data`.", outcome_name),
      argument = "outcome_name", fix = "Give the name of a column of data as outcome_name."
    )
  }

  # --- candidate outcome goals across the outcome's range -------------------
  goal_grid <- function(n) {
    if (identical(outcome_type, "binary")) {
      seq(0.02, 0.98, length.out = n)
    } else {
      y <- suppressWarnings(as.numeric(data[[outcome_name]]))
      y <- y[is.finite(y)]
      # with no finite outcome every run fails, and the sweep then reports the
      # error of lago_optimization() in run_error
      if (!length(y)) y <- 0
      rng <- range(y)
      span <- diff(rng)
      if (!is.finite(span) || span <= 0) span <- abs(rng[1]) + 1
      seq(rng[1] - span / 2, rng[2] + span / 2, length.out = n)
    }
  }

  # One sensitivity sweep over a set of goals -> a tidy data.frame with the
  # recommended cost, estimated outcome and per-run status. lago_sensitivity()
  # warns when some runs fail; unreachable goals are expected here, so that
  # warning is muffled (genuine data/model warnings from each fit still show).
  # each sweep validates the same inputs, so each input note is shown once overall
  once <- show_each_input_note_once()
  run_error <- NULL
  run_error_code <- NULL
  # every sweep fits the same outcome model, so they share one fit
  if (open_fit_cache()) on.exit(close_fit_cache(), add = TRUE)
  # progress counts the runs of all the sweeps together, see R/lago_progress.R
  progress <- .lago_progress_start_budget()
  on.exit(.lago_progress_end_budget(progress), add = TRUE)
  sweep <- function(goals) {
    sens_args <- c(
      list(object = object), dots,
      list(parameter = "outcome_goal", values = goals, quiet = quiet)
    )
    sens <- withCallingHandlers(
      do.call(lago_sensitivity, sens_args),
      warning = function(w) {
        # an input warning is shown once over all the sweeps
        once(w)
        # muffle warnings that are artifacts of scanning the goal range, not of
        # the user's chosen configuration: lago_sensitivity()'s "N run(s) failed"
        # summary; lago_optimization()'s "the specified outcome goal is <below/at
        # the observed mean>" note (fires for every low goal); and its "not
        # estimated to be achievable" note (fires for every goal beyond the
        # reachable range, which the shrinking method then pulls back rather than
        # erroring, so these arrive as ordinary warnings). Genuine data/model-fit
        # warnings (rank deficiency, dropped covariates, non-convergence) still
        # surface.
        m <- conditionMessage(w)
        if (grepl("run\\(s\\) failed", m) ||
          grepl("specified outcome goal intention", m) ||
          grepl("not estimated to be achievable", m)) {
          invokeRestart("muffleWarning")
        }
      },
      message = once
    )
    # every goal failing is a problem with the inputs, so keep its error to report
    if (is.null(run_error) && nrow(sens) > 0 && all(sens$status == "error")) {
      run_error <<- unname(attr(sens, "error_messages")[1])
      run_error_code <<- unname(attr(sens, "error_codes")[1])
    }
    comps <- attr(sens, "component_names")
    ok <- sens$status == "ok" &
      is.finite(sens$rec_int_cost) & is.finite(sens$est_outcome_goal)
    # A goal beyond the reachable range does not error: the shrinking method
    # returns a recommendation whose estimated outcome falls short of the goal.
    # Such a point is not a genuine point on the cost/outcome frontier, so mark
    # only goals the recommendation actually meets as `reached` (est reaches the
    # goal, up to a tolerance; overshoot from the grid counts as reached).
    # The numerical optimizer accepts a point up to 1e-6 of the larger of the
    # goal and the best reachable outcome short of the goal, so the tolerance
    # here allows for that, with the largest estimate standing in for the best
    # reachable outcome and a margin for the difference.
    largest <- max(c(0, abs(sens$est_outcome_goal[ok])))
    tol <- 1e-5 * pmax(1, abs(sens$value), largest)
    # with a power goal a run targets the higher power implied goal, so it
    # reaches its goal only when it meets that one
    target <- sens$value
    effective <- attr(sens, "effective_outcome_goal")
    if (maximize && length(effective) == length(target)) {
      target <- ifelse(is.na(effective), target, pmax(target, effective))
    }
    # a shrunk run did not reach its goal, whatever its estimate
    shrunk <- attr(sens, "shrinking_method_used")
    not_shrunk <- if (length(shrunk) == length(target)) !(shrunk %in% TRUE) else TRUE
    reached <- ok & not_shrunk & (if (maximize) {
      sens$est_outcome_goal >= target - tol
    } else {
      sens$est_outcome_goal <= target + tol
    })
    data.frame(
      outcome_goal = sens$value,
      rec_int_cost = sens$rec_int_cost,
      est_outcome = sens$est_outcome_goal,
      status = sens$status,
      reached = reached,
      # the shrinking method was used, so the goal is beyond the best
      # reachable outcome
      out_of_reach = ok & !not_shrunk,
      affordable = ok & sens$rec_int_cost <= budget,
      stringsAsFactors = FALSE
    ) -> df
    attr(df, "component_names") <- comps
    # keep the per-component recommended doses alongside, by component name
    for (cn in comps) df[[cn]] <- sens[[cn]]
    df
  }

  fr <- sweep(goal_grid(n_grid))
  comps <- attr(fr, "component_names")

  # The goal grid spans the outcome's observed range, but interventions near
  # their bounds can push the outcome beyond it, so the true affordable maximum
  # may sit above the initial grid. If the improving-most goal tried is still
  # reachable AND affordable, the answer lies further out: extend the grid in the
  # improving direction (up for maximize, down for minimize) until that extreme
  # goal is either unreachable or unaffordable (so the boundary is bracketed), or
  # a small cap is hit to bound the work.
  extreme_ok_afford <- function(df) {
    g <- if (maximize) max(df$outcome_goal) else min(df$outcome_goal)
    row <- df[df$outcome_goal == g, , drop = FALSE][1, ]
    # extend only while the improving-most goal is genuinely reached (not pulled
    # back by shrinking) AND affordable; once it is unreachable or unaffordable
    # the boundary is bracketed, which also stops the shrinking region from
    # extending the grid to its cap for a large budget.
    isTRUE(row$reached && row$affordable)
  }
  # the span doubles with each extension, so 30 covers about 1e9 times the range
  extensions <- 0L
  # a binary goal cannot pass 0 or 1, so the search stops once the improving
  # most reached goal is at that limit, as on the identity link it can be
  at_limit <- function(df) {
    if (!identical(outcome_type, "binary")) {
      return(FALSE)
    }
    g <- if (maximize) max(df$outcome_goal) else min(df$outcome_goal)
    est <- df$est_outcome[df$outcome_goal == g][1]
    gap <- if (maximize) 1 - g else g
    gap < 1e-6 || (maximize && isTRUE(est >= 1)) || (!maximize && isTRUE(est <= 0))
  }
  while (extreme_ok_afford(fr) && !at_limit(fr) && extensions < 30L) {
    span <- diff(range(fr$outcome_goal))
    if (!is.finite(span) || span <= 0) span <- abs(fr$outcome_goal[1]) + 1
    if (identical(outcome_type, "binary")) {
      # a probability cannot pass 0 or 1, so the new goals fill the gap
      # towards it, strictly inside
      inside <- seq(0, 1, length.out = n_grid + 2L)[-c(1L, n_grid + 2L)]
      new_goals <- if (maximize) {
        g0 <- max(fr$outcome_goal)
        g0 + (1 - g0) * inside
      } else {
        g0 <- min(fr$outcome_goal)
        g0 * inside
      }
    } else if (maximize) {
      # only the far goal decides whether to extend again, and the refinement
      # below fills in the gap it leaves, so one run per extension is enough
      new_goals <- max(fr$outcome_goal) + span
    } else {
      new_goals <- min(fr$outcome_goal) - span
    }
    fr <- rbind(fr, sweep(new_goals))
    fr <- fr[order(fr$outcome_goal), , drop = FALSE]
    rownames(fr) <- NULL
    extensions <- extensions + 1L
  }
  if (extreme_ok_afford(fr) && !at_limit(fr)) {
    warning(paste(
      "The goal grid was extended 30 times and its best goal is still reached",
      "and affordable, so a better affordable outcome may exist. Check the",
      "intervention bounds."
    ), call. = FALSE)
  }

  # index of the best affordable, reachable goal (best = largest outcome for
  # maximize, smallest for minimize).
  best_idx <- function(df) {
    # only genuinely reached goals are real candidates: a shrunk (unreachable)
    # point does not actually deliver its goal, so it must not be recommended
    # even if its shrunk cost happens to fit the budget.
    aff <- which(df$reached & df$affordable)
    if (!length(aff)) {
      return(NA_integer_)
    }
    best <- if (maximize) max(df$est_outcome[aff]) else min(df$est_outcome[aff])
    # goals that tie on the outcome all return the same intervention, so take
    # the furthest one in the improving direction, where the refinement belongs
    # within the solver's tolerance, since its last digits differ from goal to
    # goal and from platform to platform
    tied <- aff[abs(df$est_outcome[aff] - best) <= 1e-6 * max(abs(best), 1e-12)]
    tied[if (maximize) which.max(df$outcome_goal[tied]) else which.min(df$outcome_goal[tied])]
  }

  # The cheap interventions reach only the worse outcomes, so a small budget
  # may afford only goals below the grid when maximizing, or above it when
  # minimizing. The grid then also grows the other way until a reached goal is
  # affordable: a binary goal fills the gap towards 0 or 1, and a continuous
  # goal extends by the span of the goals so far. Once some goal is reached, it
  # stops when a pass makes the cheapest reached goal no cheaper, since the
  # goals further on then cost the same, at the lower bounds.
  binary <- identical(outcome_type, "binary")
  inside <- seq(0, 1, length.out = n_grid + 2L)[-c(1L, n_grid + 2L)]
  cheapest_reached <- function(df) {
    costs <- df$rec_int_cost[df$reached]
    if (length(costs)) min(costs) else NA_real_
  }
  passes <- 0L
  cheapest <- cheapest_reached(fr)
  while (is.na(best_idx(fr)) && passes < 30L) {
    g0 <- if (maximize) min(fr$outcome_goal) else max(fr$outcome_goal)
    if (binary) {
      gap <- if (maximize) g0 else 1 - g0
      if (gap < 1e-6) break
      new_goals <- if (maximize) g0 * inside else g0 + (1 - g0) * inside
    } else {
      span <- diff(range(fr$outcome_goal))
      new_goals <- if (maximize) g0 - span * rev(seq_len(n_grid)) / n_grid else g0 + span * seq_len(n_grid) / n_grid
    }
    fr <- rbind(fr, sweep(new_goals))
    fr <- fr[order(fr$outcome_goal), , drop = FALSE]
    rownames(fr) <- NULL
    passes <- passes + 1L
    now <- cheapest_reached(fr)
    if (!is.na(cheapest) && !(now < cheapest - 1e-9 * max(1, abs(cheapest)))) break
    cheapest <- now
  }

  # --- refinement: tighten the estimate near the affordability boundary -----
  # The best affordable outcome sits between the furthest goal in the improving
  # direction that is reached and affordable, and the next goal beyond it, which
  # is unaffordable or unreachable. A first sweep tries n_grid goals strictly
  # inside that gap, so n_grid = 2 still refines it. The gap is then halved, one
  # run at a time, until it is narrower than a small part of the goal range and
  # the cost is pinned down too, so a coarse grid does not leave a better
  # affordable outcome behind. Near the best reachable outcome a tiny change of
  # the goal can still change the cost a lot, so the goal gap alone is not
  # enough there.
  bracket <- function(df) {
    ok <- df$reached & df$affordable
    # goals in the improving direction are larger here, whatever the intention
    g <- if (maximize) df$outcome_goal else -df$outcome_goal
    # with no such goal, or no goal beyond it, max() or min() gives an infinite end
    lo <- suppressWarnings(max(g[ok]))
    hi <- suppressWarnings(min(g[g > lo]))
    if (!is.finite(lo) || !is.finite(hi)) {
      return(NULL)
    }
    sort(if (maximize) c(lo, hi) else -c(lo, hi))
  }
  # whether the cost at the boundary is known closely enough. When the goal
  # beyond the boundary is reached but over budget, the cost gap between the two
  # ends bounds how much of the budget is left unused. When that goal is out of
  # reach, the cost of the best reachable outcome is unknown, so the gap stays
  # open until the goals close in on that outcome. A goal whose estimate
  # falls just short of it by the optimizer's round off is neither, so it does
  # not keep the halving going.
  cost_settled <- function(df, br) {
    ends <- match(br, df$outcome_goal)
    beyond <- ends[if (maximize) 2L else 1L]
    within <- ends[if (maximize) 1L else 2L]
    if (isTRUE(df$out_of_reach[beyond])) {
      return(FALSE)
    }
    !isTRUE(df$reached[beyond]) ||
      df$rec_int_cost[beyond] - df$rec_int_cost[within] <= cost_tol(df)
  }
  # The tolerances are parts of the frontier found so far: the range of the
  # reached estimated outcomes and the spread of the reached costs. A narrow
  # reachable range then is still searched closely. They are never looser
  # than parts of the goal range and of the budget, and those stand in while
  # the frontier has no spread.
  goal_range <- diff(range(goal_grid(n_grid)))
  # the halving runs only with a reached goal, whose cost and estimate are
  # finite
  spread <- function(v, fallback) {
    s <- diff(range(v))
    if (s > 0) min(s, fallback) else fallback
  }
  goal_scale <- function(df) spread(df$est_outcome[df$reached], goal_range)
  goal_tol <- function(df) 1e-4 * goal_scale(df)
  # the finest goal gap the halving goes down to, where the cost of a goal this
  # close to the best reachable outcome is that outcome's cost up to round off
  goal_tol_fine <- function(df) 1e-9 * goal_scale(df)
  cost_tol <- function(df) 1e-4 * spread(df$rec_int_cost[df$reached], budget)
  br <- bracket(fr)
  if (!is.null(br)) {
    fr <- rbind(fr, sweep(seq(br[1], br[2], length.out = n_grid + 2L)[-c(1L, n_grid + 2L)]))
    fr <- fr[order(fr$outcome_goal), , drop = FALSE]
    rownames(fr) <- NULL
  }
  halvings <- 0L
  while (!is.null(br <- bracket(fr)) && halvings < 60L &&
    (diff(br) > goal_tol(fr) ||
      (diff(br) > goal_tol_fine(fr) && !cost_settled(fr, br)))) {
    fr <- rbind(fr, sweep(mean(br)))
    fr <- fr[order(fr$outcome_goal), , drop = FALSE]
    rownames(fr) <- NULL
    halvings <- halvings + 1L
  }
  bi <- best_idx(fr)

  # "reachable" here means genuinely reached (the recommendation delivers the
  # goal), not merely non-erroring: unreachable goals return via shrinking.
  reachable <- fr$reached
  n_reachable <- sum(reachable)
  feasible <- !is.na(bi)
  # The budget binds if a goal beyond the chosen one, in the improving
  # direction, is reached with an outcome at least as good but with another
  # intervention or a higher cost. The chosen goal is the furthest affordable
  # one among those tied on the outcome, so such a goal is over budget. The
  # outcomes are compared with the tie rule of best_idx(), so round off on a
  # large outcome does not make the budget bind. The intervention and cost
  # decide, since near the best reachable outcome of a flat curve a much costlier
  # intervention can gain less than the round off of the outcome.
  binding <- FALSE
  if (feasible) {
    chosen_out <- fr$est_outcome[bi]
    tie <- 1e-6 * max(abs(chosen_out), 1e-12)
    beyond <- reachable & (if (maximize) {
      fr$outcome_goal > fr$outcome_goal[bi] & fr$est_outcome >= chosen_out - tie
    } else {
      fr$outcome_goal < fr$outcome_goal[bi] & fr$est_outcome <= chosen_out + tie
    })
    chosen_cost <- fr$rec_int_cost[bi]
    costlier <- fr$rec_int_cost - chosen_cost > 1e-6 * max(abs(chosen_cost), 1)
    moved <- rep(FALSE, nrow(fr))
    for (cn in comps) {
      moved <- moved | abs(fr[[cn]] - fr[[cn]][bi]) > 1e-6 * max(abs(fr[[cn]][bi]), 1)
    }
    binding <- any(beyond & (costlier | moved %in% TRUE))
  }

  if (feasible) {
    rec_int <- if (length(comps)) as.numeric(fr[bi, comps]) else numeric(0)
    names(rec_int) <- comps
    result <- list(
      budget = budget,
      feasible = TRUE,
      binding = binding,
      rec_int = rec_int,
      rec_int_cost = fr$rec_int_cost[bi],
      est_outcome = fr$est_outcome[bi],
      outcome_goal = fr$outcome_goal[bi]
    )
  } else {
    cheapest <- if (n_reachable > 0L) {
      min(fr$rec_int_cost[reachable])
    } else {
      NA_real_
    }
    if (n_reachable == 0L && !is.null(run_error)) {
      warning(paste(
        "No outcome goal in the searched range was reachable, because every",
        "run of lago_optimization() failed. The first failed with:", run_error
      ), call. = FALSE)
    } else if (n_reachable == 0L) {
      warning(paste(
        "No outcome goal in the searched range was reachable, so no",
        "budget-constrained recommendation could be made.",
        if (!is.null(base$power_goal)) {
          "Every run also has to reach the outcome the power goal implies, so check the power goal and the next-stage size, as well as the model and bounds."
        } else {
          "Check the model, bounds and outcome type."
        }
      ), call. = FALSE)
    } else {
      warning(sprintf(paste(
        "The budget (%s) is below the cost of the %s (%s), so no",
        "recommendation fits it."
      ), .lago_num_text(budget), .lago_cheapest_text(!is.null(base$power_goal)),
      .lago_num_text(cheapest)), call. = FALSE)
    }
    result <- list(
      budget = budget,
      feasible = FALSE,
      binding = TRUE,
      rec_int = stats::setNames(rep(NA_real_, length(comps)), comps),
      rec_int_cost = NA_real_,
      est_outcome = NA_real_,
      outcome_goal = NA_real_
    )
  }

  # report only genuinely reached goals as the cost/outcome frontier, so the
  # frontier (and its plot) is the real tradeoff curve, not the shrunk points
  # that beyond-reachable goals collapse to.
  result$frontier <- fr[fr$reached,
    c("outcome_goal", "rec_int_cost", "est_outcome", "affordable", "status")]
  rownames(result$frontier) <- NULL
  result$component_names <- comps
  result$intention <- intention
  result$run_error <- run_error
  result$run_error_code <- run_error_code
  class(result) <- "lago_budget"
  # whether the search had a power goal, for print()
  attr(result, "power_goal_used") <- !is.null(base$power_goal)
  # the baseline arguments and the grid, for lago_code()
  attr(result, "lago_call_args") <- base
  attr(result, "n_grid") <- n_grid
  result
}

# What the cheapest intervention of a budget search reaches: any reachable
# outcome, or with a power goal the outcome that goal implies, since every run
# then has to reach it.
.lago_cheapest_text <- function(power_goal_used) {
  if (isTRUE(power_goal_used)) {
    "cheapest intervention that reaches the outcome the power goal implies"
  } else {
    "cheapest reachable intervention"
  }
}

#' Print a budget-constrained LAGO result
#'
#' @description Prints a short header with the budget and whether it binds, then
#' the recommended intervention, its cost and estimated outcome. When no
#' intervention fits the budget, it prints a note that gives the cost of the
#' cheapest reachable intervention instead, or with a power goal the cost of
#' the cheapest intervention that reaches the outcome the power goal implies.
#' The estimated outcome is rounded as [print.lago()] rounds it.
#'
#' @param x A `"lago_budget"` object from [lago_budget()].
#' @param ... Ignored.
#'
#' @return `x`, invisibly.
#'
#' @examples
#' \donttest{
#' b <- lago_budget(
#'   data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
#'   glm_family = "gaussian", link = "identity",
#'   intervention_components = c("gear", "qsec"),
#'   intervention_lower_bounds = c(0, 0),
#'   intervention_upper_bounds = c(10, 350),
#'   cost_list_of_vectors = list(c(0, 4), c(4, 6)),
#'   outcome_goal_intention = "maximize", budget = 100
#' )
#' print(b)
#' }
#'
#' @exportS3Method print lago_budget
print.lago_budget <- function(x, ...) {
  cli::cli_h2("LAGO budget-constrained optimization")
  cli::cli_text("Budget: {(.lago_num_text(x$budget))} ({x$intention}).")
  if (!x$feasible && !is.null(x$run_error)) {
    cli::cli_alert_warning(
      "Every run of lago_optimization() failed, so no recommendation could be made: {x$run_error}"
    )
    return(invisible(x))
  }
  if (!x$feasible) {
    # the frontier holds the reached goals, so it is empty when none was reached
    if (NROW(x$frontier) == 0L) {
      cli::cli_alert_warning(
        "No outcome goal in the searched range was reachable, so no budget would help."
      )
    } else {
      # written in full, so a cost just above the budget does not read as equal
      cheapest_txt <- .lago_num_text(min(x$frontier$rec_int_cost))
      cli::cli_alert_warning(paste0(
        "No reachable intervention fits this budget. The ",
        .lago_cheapest_text(attr(x, "power_goal_used")), " costs ", cheapest_txt,
        ". Increase the budget."
      ))
    }
    return(invisible(x))
  }

  comps <- x$component_names
  rec <- x$rec_int
  rec_txt <- if (length(comps)) {
    paste(paste0(comps, " = ", .lago_num_text(.lago_fmt_value(as.numeric(rec)))), collapse = ", ")
  } else {
    "(none)"
  }
  # rounded as print.lago() rounds them
  # a cost just under the budget can round up past it, so it is then shown
  # one unit of its last digit lower, which keeps it within the budget
  cost_txt <- .lago_fmt_cost_within(x$rec_int_cost, x$budget)
  # written in full, as print.lago() writes numbers
  cost_txt <- .lago_num_text(cost_txt)
  # rounded as print.lago() rounds the estimated outcome
  est_txt <- .lago_num_text(.lago_fmt_interval(x$est_outcome))
  budget_txt <- .lago_num_text(x$budget)
  cli::cli_text("Recommended intervention: {rec_txt}")
  cli::cli_text("Cost: {cost_txt} (of {budget_txt}).")
  cli::cli_text("Estimated outcome: {est_txt}.")
  if (!x$binding) {
    best <- if (identical(x$intention, "minimize")) "minimum" else "maximum"
    cli::cli_alert_info(paste0(
      "The budget did not bind: the whole reachable outcome range fits it, ",
      "so this is the ", best, " reachable outcome."
    ))
  }
  invisible(x)
}

#' Plot a budget-constrained LAGO result
#'
#' @description Draws the cost/outcome frontier the search traced out (estimated
#' outcome against recommended cost across the swept goals), with a vertical line
#' at the budget and the chosen recommendation highlighted.
#'
#' @param x A `"lago_budget"` object from [lago_budget()].
#' @param ... Ignored.
#'
#' @return A [ggplot2][ggplot2::ggplot] object, or `NULL` invisibly when there is
#' nothing reachable to plot.
#'
#' @examples
#' \donttest{
#' b <- lago_budget(
#'   data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
#'   glm_family = "gaussian", link = "identity",
#'   intervention_components = c("gear", "qsec"),
#'   intervention_lower_bounds = c(0, 0),
#'   intervention_upper_bounds = c(10, 350),
#'   cost_list_of_vectors = list(c(0, 4), c(4, 6)),
#'   outcome_goal_intention = "maximize", budget = 100
#' )
#' plot(b)
#' }
#'
#' @import ggplot2
#' @importFrom ggplot2 .data
#' @exportS3Method plot lago_budget
plot.lago_budget <- function(x, ...) {
  fr <- x$frontier
  keep <- fr$status == "ok" & is.finite(fr$rec_int_cost) &
    is.finite(fr$est_outcome)
  if (!any(keep)) {
    message("No reachable points to plot.")
    return(invisible(NULL))
  }
  d <- fr[keep, , drop = FALSE]
  d <- d[order(d$rec_int_cost), , drop = FALSE]

  p <- ggplot2::ggplot(
    d, ggplot2::aes(x = .data[["rec_int_cost"]], y = .data[["est_outcome"]])
  ) +
    ggplot2::geom_line(color = "#0066cc") +
    ggplot2::geom_point(
      ggplot2::aes(color = .data[["affordable"]]), size = 2
    ) +
    ggplot2::scale_color_manual(
      values = c(`TRUE` = "#0066cc", `FALSE` = "#b0b7c0"),
      labels = c(`TRUE` = "within budget", `FALSE` = "over budget"),
      name = NULL
    ) +
    ggplot2::geom_vline(
      xintercept = x$budget, linetype = "dashed", color = "#cc3300"
    ) +
    ggplot2::labs(
      title = "LAGO budget frontier: best outcome per cost",
      x = "recommended cost", y = "estimated outcome"
    ) +
    ggplot2::theme_minimal(base_size = 14)

  if (isTRUE(x$feasible)) {
    p <- p + ggplot2::annotate(
      "point",
      x = x$rec_int_cost, y = x$est_outcome,
      color = "#cc3300", size = 3.5, shape = 18
    )
  }
  p
}

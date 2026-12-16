# Formals of lago_optimization() that cannot be swept as a scalar numeric,
# because they are the data, a character option, a boolean flag, a list, or a
# vector-valued argument. Anything NOT in this set (e.g. outcome_goal,
# power_goal, icc, time_effect_optimization_value,
# num_centers_in_next_stage, patients_per_center_in_next_stage) is a scalar
# numeric that a run can override with one element of `values`. Kept as an
# explicit denylist so a new scalar numeric formal is sweepable without editing
# this file, while the vector/character/boolean formals are still rejected with
# a clear message. Confidence-set-only scalars are rejected separately (see
# .lago_confidence_set_only_formals).
.lago_non_sweepable_formals <- function() {
  c(
    "data", "input_data_structure", "outcome_name", "outcome_type",
    "intervention_components", "intervention_lower_bounds",
    "intervention_upper_bounds", "outcome_goal_intention",
    "power_goal_approach", "power_goal_cluster_id", "unit_costs", "unit_cost_doses",
    "default_cost_fxn_type", "cost_list_of_vectors", "glm_family", "link",
    "optimization_method", "weights", "center_characteristics",
    "center_characteristics_optimization_values", "main_components",
    "additional_covariates", "center_weights_for_outcome_goal",
    "optimization_grid_search_step_size", "confidence_set_grid_step_size",
    "include_confidence_set", "include_center_effects",
    "center_effects_optimization_values", "include_time_effects",
    "include_interaction_terms", "prev_recommended_interventions", "quiet"
  )
}

# Scalar numeric formals that only affect the confidence set. lago_sensitivity()
# forces include_confidence_set = FALSE, and none of the reported columns
# (rec_int, rec_int_cost, est_outcome_goal) depend on the confidence set, so
# sweeping one of these would return identical rows. They are rejected with a
# tailored message rather than silently producing a flat, meaningless curve.
.lago_confidence_set_only_formals <- function() {
  c("confidence_set_alpha")
}

#' Sensitivity analysis for a LAGO recommendation
#'
#' @description Trial designers often are unsure about some of the inputs to
#' [lago_optimization()], chiefly the outcome goal and the assumed intervention
#' costs. `lago_sensitivity()` answers "how much does the recommendation move
#' if that input is different?" by re-running [lago_optimization()] across a
#' sweep of one input and reporting how the recommended intervention, its cost,
#' and the estimated outcome change. This turns a single point recommendation
#' into a robustness picture: a stringency curve for the outcome goal, or a
#' straight line for a uniform cost rescaling.
#'
#' The confidence set is the slow part of [lago_optimization()] and is not
#' needed to see how a recommendation moves, so every run is forced to
#' `include_confidence_set = FALSE` for speed. A single run failing does not
#' abort the sweep: its outputs are recorded as `NA` and a single warning names
#' the failed values afterwards.
#'
#' @param object An optional `lago` result from [lago_optimization()]. When
#' supplied, the baseline optimization arguments are taken from the call it
#' carries (so the whole call need not be retyped), and any arguments in `...`
#' override those stored values. When `NULL` (the default), the baseline
#' arguments come from `...`. Passing an object that is not a `lago` result is
#' an error, as is passing a `lago` result from an older version of the package
#' that did not record its call arguments. A data frame given as the first,
#' unnamed argument is refused with a note to name it `data`.
#' @param ... The baseline [lago_optimization()] arguments (the user's own
#' optimization call). They are forwarded unchanged to every run. When `object`
#' is not supplied, these are the baseline arguments and the user typically
#' copies their `lago_optimization(...)` call in and simply adds `parameter` and
#' `values`. When `object` is supplied, anything here overrides the arguments
#' stored on the object, so every argument here must then be named.
#' `include_confidence_set` and `quiet` supplied here are overridden (see
#' Details).
#' @param parameter A single character string naming what to vary. Two modes:
#' \enumerate{
#'   \item The name of a scalar numeric argument of [lago_optimization()] that
#'   affects the recommendation (for example `"outcome_goal"`, `"power_goal"`,
#'   or `"icc"`). Each run overrides that argument with one
#'   element of `values`. Vector-valued arguments such as
#'   `intervention_lower_bounds`, and confidence-set-only arguments such as
#'   `confidence_set_alpha` (the confidence set is not computed during a sweep),
#'   are rejected. So is `"shrinkage_threshold"`, which
#'   [lago_optimization()] does not use. So are
#'   `"time_effect_optimization_value"` without `include_time_effects = TRUE`,
#'   and `"icc"`, `"num_centers_in_next_stage"` and
#'   `"patients_per_center_in_next_stage"` without a `power_goal`, since they
#'   would not change the recommendation.
#'   \item The special string `"cost_multiplier"`: each run multiplies every
#'   coefficient of every vector in the baseline `cost_list_of_vectors` by one
#'   element of `values`, so `values = c(0.8, 1, 1.2)` evaluates the costs at
#'   80%, 100%, and 120%. When the baseline gives `unit_costs` instead of
#'   `cost_list_of_vectors`, each run multiplies `unit_costs` by the value,
#'   which scales the linear or cubic cost built from them in the same way.
#'   This mode requires `cost_list_of_vectors` or `unit_costs` (in `...` or
#'   stored on `object`), and all `values` must be positive.
#' }
#' @param values A non-empty numeric vector, all finite. One run per element.
#' For `parameter = "time_effect_optimization_value"` it can also be a
#' character vector of period labels, a factor, a Date vector, or a date-time
#' (`POSIXct`) vector. It can hold `NA`, or be a lone `NA`, only when the
#' `period` column is a factor with an explicit `NA` level, made with
#' [addNA()], and `NA` then selects that level. The other values must then be
#' finite. A factor or a date-time is matched by its label, as in
#' [lago_optimization()], and the `value` column then holds the labels. A
#' date-time is labeled in the time zone of a date-time `period` column.
#' @param quiet A boolean forwarded to [lago_optimization()]. Defaults to
#' `TRUE` so the sweep is not noisy. Genuine warnings about the data or model
#' fit are still shown. The runs share one model fit, so each distinct warning
#' from that fit is shown once per sweep.
#'
#' @details Each run builds the modified argument list from `...`, forces
#' `include_confidence_set = FALSE`, sets `quiet = quiet`, and calls
#' [lago_optimization()] inside `tryCatch()`. A run that errors contributes a
#' row of `NA` outputs with a non-`"ok"` status instead of stopping the sweep.
#'
#' @return An object of class `"lago_sensitivity"`, which is a `data.frame`
#' with one row per element of `values` and columns:
#' \describe{
#'   \item{value}{The swept value for that run.}
#'   \item{\emph{component}}{One numeric column per intervention component, named by
#'   the component, holding its recommended value for that run.}
#'   \item{rec_int_cost}{The cost of the recommended intervention.}
#'   \item{est_outcome_goal}{The estimated outcome at the recommendation.}
#'   \item{status}{`"ok"` for a successful run, otherwise `"error"`.}
#' }
#' The object carries attributes `parameter` (the swept string),
#' `component_names` (the component column names), `baseline` (the full
#' [lago_optimization()] result at the baseline value, i.e. multiplier 1 for
#' `"cost_multiplier"` or the value supplied in `...` for a named parameter, or
#' `NULL` if not present; for a numeric value, the closest run within a
#' tolerance of about 1.5e-8 times the baseline, and only an exact match for a
#' baseline of 0), `effective_outcome_goal` (one value per run: the
#' outcome goal the run targeted, which a power goal can raise above the
#' outcome goal, or `NA` for a failed run and for a run without a power goal),
#' `shrinking_method_used` (one value
#' per run: `TRUE` when the goal was out of reach and the shrinking method gave
#' the recommendation, `FALSE` when it was not used, or `NA` for a failed run),
#' and, when any run failed, `error_messages` (the error text named by the
#' failed values) and `error_codes` (named the same way, the code of each
#' failed run's error from [lago_error_codes()], or `NA` when the error was not
#' a LAGO error).
#'
#' @examples
#' \donttest{
#' # Recommended flow: fit once, then sweep the fitted result. Passing the
#' # `lago` result reuses its call, so there is no need to retype the
#' # arguments. Each run is a separate optimization, so this is wrapped in
#' # \donttest to keep automated checks fast; the confidence set is off
#' # internally so the sweep still runs quickly.
#' opt <- lago_optimization(
#'   data = mtcars,
#'   outcome_name = "mpg",
#'   outcome_type = "continuous",
#'   glm_family = "gaussian",
#'   link = "identity",
#'   intervention_components = c("gear", "qsec"),
#'   intervention_lower_bounds = c(0, 0),
#'   intervention_upper_bounds = c(10, 350),
#'   cost_list_of_vectors = list(c(0, 4), c(4, 6)),
#'   outcome_goal = 30,
#'   outcome_goal_intention = "maximize",
#'   include_confidence_set = FALSE,
#'   quiet = TRUE
#' )
#' sens <- lago_sensitivity(
#'   opt,
#'   parameter = "outcome_goal",
#'   values = c(30, 35, 40)
#' )
#' sens
#' plot(sens)
#'
#' # The same sweep spelled out directly (no fitted object). This is the
#' # equivalent long form and gives the same result.
#' sens2 <- lago_sensitivity(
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
#'   parameter = "outcome_goal",
#'   values = c(30, 35, 40)
#' )
#'
#' # How sensitive is it to the assumed costs? A uniform rescaling never changes
#' # which intervention is cheapest, so the recommendation is unchanged and the
#' # cost scales linearly with the multiplier. Only the fitted object is
#' # passed, so every other argument is reused from the original call.
#' cost_sens <- lago_sensitivity(
#'   opt,
#'   parameter = "cost_multiplier",
#'   values = c(0.8, 1, 1.2)
#' )
#' cost_sens
#' }
#'
#' @family LAGO functions
#' @seealso [lago_optimization()]
#' @export
lago_sensitivity <- function(object = NULL, ..., parameter, values,
                             quiet = TRUE) {
  # The baseline lago_optimization() arguments come from one of two sources. If
  # a fitted `lago` result is supplied, they are read from the call arguments it
  # carries (attr(object, "lago_call_args")) and anything in `...` overrides
  # them, so the user can tweak on top without retyping the whole call.
  # Otherwise they come straight from `...` (the original behavior). Either way
  # `dots` ends up holding the baseline arguments and the sweep below is
  # identical.
  if (!is.null(object)) {
    dots <- merge_call_args(stored_call_args(object), list(...))
  } else {
    dots <- list(...)
  }

  # --- validate `parameter` -------------------------------------------------
  if (missing(parameter) || !is.character(parameter) ||
    length(parameter) != 1L || is.na(parameter)) {
    lago_abort("sweep_parameter_invalid", "`parameter` must be a single, non-NA character string.",
      argument = "parameter",
      fix = "Give parameter as one name in quotes, such as \"outcome_goal\"."
    )
  }

  cost_mode <- identical(parameter, "cost_multiplier")

  if (!cost_mode) {
    formal_names <- names(formals(lago_optimization))
    if (!parameter %in% formal_names) {
      lago_abort("sweep_parameter_unknown", sprintf(
        paste0(
          "`parameter` must be \"cost_multiplier\" or the name of a scalar ",
          "numeric argument of lago_optimization(); \"%s\" is not a formal ",
          "argument."
        ),
        parameter
      ),
      argument = "parameter",
      fix = "Use \"cost_multiplier\" or the name of an argument of lago_optimization()."
      )
    }
    if (parameter %in% .lago_non_sweepable_formals()) {
      lago_abort("sweep_parameter_not_scalar", sprintf(
        paste0(
          "`parameter` \"%s\" is not a scalar numeric argument and cannot be ",
          "swept. Sweep a scalar numeric argument such as \"outcome_goal\", ",
          "\"power_goal\", or \"icc\", or use ",
          "\"cost_multiplier\"."
        ),
        parameter
      ),
      argument = "parameter",
      fix = "Sweep a scalar numeric argument such as \"outcome_goal\" or use \"cost_multiplier\"."
      )
    }
    if (parameter %in% .lago_confidence_set_only_formals()) {
      lago_abort("sweep_parameter_no_effect", sprintf(
        paste0(
          "`parameter` \"%s\" only affects the confidence set, which ",
          "lago_sensitivity() does not compute (it forces ",
          "include_confidence_set = FALSE for speed), so sweeping it would ",
          "return identical rows. Sweep a parameter that affects the ",
          "recommendation, such as \"outcome_goal\" or \"power_goal\", or use ",
          "\"cost_multiplier\"."
        ),
        parameter
      ),
      argument = "parameter",
      fix = "Sweep a parameter that changes the recommendation, such as \"outcome_goal\"."
      )
    }
    # these only change the recommendation together with another input, so
    # without it every row would be the same
    if (identical(parameter, "time_effect_optimization_value") &&
      !isTRUE(dots[["include_time_effects"]])) {
      lago_abort("sweep_parameter_no_effect", paste(
        "`parameter` \"time_effect_optimization_value\" only affects the",
        "recommendation when include_time_effects = TRUE, so sweeping it",
        "without time effects would return identical rows. Set",
        "include_time_effects = TRUE, or sweep another parameter."
      ),
      argument = "include_time_effects",
      fix = "Set include_time_effects = TRUE or sweep another parameter."
      )
    }
    if (parameter %in% c(
      "icc", "num_centers_in_next_stage", "patients_per_center_in_next_stage"
    ) && is.null(dots[["power_goal"]])) {
      lago_abort("sweep_parameter_no_effect", sprintf(paste(
        "`parameter` \"%s\" only affects the recommendation through the",
        "power goal, so sweeping it without a power_goal would return",
        "identical rows. Set power_goal, or sweep another parameter."
      ), parameter),
      argument = "power_goal",
      fix = "Set power_goal or sweep another parameter."
      )
    }
    if (identical(parameter, "shrinkage_threshold")) {
      lago_abort("sweep_parameter_no_effect", paste(
        "`parameter` \"shrinkage_threshold\" is not used by",
        "lago_optimization(), so sweeping it would return identical rows.",
        "Sweep a parameter that affects the recommendation, such as",
        "\"outcome_goal\" or \"power_goal\", or use \"cost_multiplier\"."
      ),
      argument = "parameter",
      fix = "Sweep a parameter that changes the recommendation, such as \"outcome_goal\"."
      )
    }
  }

  # --- validate `values` ----------------------------------------------------
  # a period can be a label, so the period sweep also takes text or dates
  period_mode <- identical(parameter, "time_effect_optimization_value")
  values_message <- if (period_mode) {
    paste(
      "`values` must be a non-empty numeric, character, or Date vector, or",
      "a factor or date-time vector, for `parameter`",
      "\"time_effect_optimization_value\"."
    )
  } else {
    "`values` must be a non-empty numeric vector."
  }
  values_fix <- if (period_mode) {
    "Give values as a vector of periods, as numbers, labels or dates."
  } else {
    "Give values as a numeric vector with at least one value."
  }
  if (missing(values)) {
    lago_abort("sweep_values_invalid", values_message, argument = "values", fix = values_fix)
  }
  # a lone NA is logical, so a period sweep reads NA alone as a numeric NA
  if (period_mode && is.logical(values) && length(values) > 0L && all(is.na(values))) {
    values <- as.numeric(values)
  }
  labels_ok <- period_mode && (is.character(values) || is.factor(values) ||
    inherits(values, c("Date", "POSIXt")))
  if (length(values) == 0L || !(is.numeric(values) || labels_ok)) {
    lago_abort("sweep_values_invalid", values_message, argument = "values", fix = values_fix)
  }
  # the period column of the data, or NULL when there is none
  period_col <- as.list(dots[["data"]])[["period"]]
  # an explicit NA level, as from addNA(), is a period that NA selects
  na_period <- is.factor(period_col) && anyNA(levels(period_col))
  # NaN is not NA here, so it is still refused as not finite
  na_value <- if (is.numeric(values)) is.na(values) & !is.nan(values) else is.na(values)
  if (period_mode && any(na_value) && !na_period) {
    lago_abort("sweep_values_not_finite", paste(
      "`values` must not contain NA, unless the 'period' column is a factor",
      "with an explicit NA level, made with addNA()."
    ), argument = "values", fix = "Remove the NA values from values.")
  }
  # a date-time is labeled in the time zone of the period column, as in
  # lago_optimization(), so the same instant in another time zone is the same
  # period
  in_period_zone <- function(v) {
    if (inherits(v, "POSIXt") && inherits(period_col, "POSIXt")) {
      v <- as.POSIXct(v)
      attr(v, "tzone") <- attr(period_col, "tzone")
    }
    v
  }
  values <- in_period_zone(values)
  # a factor or date-time period is matched by its label, as in
  # lago_optimization(), so the sweep runs and reports the labels
  if (is.factor(values) || inherits(values, "POSIXt")) {
    values <- as.character(values)
  }
  # an NA that selects the NA level of the period column is not checked
  if (!labels_ok && any(!is.finite(values[!(na_value & na_period)]))) {
    lago_abort("sweep_values_not_finite", "`values` must be all finite (no NA, NaN, or Inf).",
      argument = "values", fix = "Remove the NA, NaN and Inf values from values."
    )
  }

  # --- cost_multiplier-specific validation ----------------------------------
  # lago_optimization() uses cost_list_of_vectors when it is given, and
  # otherwise builds the costs from unit_costs. Both the linear and the cubic
  # cost built from unit_costs scale with them, so scaling unit_costs scales
  # the whole cost function.
  scale_unit_costs <- cost_mode && is.null(dots[["cost_list_of_vectors"]])
  if (cost_mode) {
    if (scale_unit_costs && is.null(dots[["unit_costs"]])) {
      lago_abort("sweep_costs_missing", paste(
        "`parameter = \"cost_multiplier\"` requires `cost_list_of_vectors` or",
        "`unit_costs`, in `...` or stored on `object` (the baseline costs to",
        "scale)."
      ), argument = "unit_costs", fix = "Give unit_costs or cost_list_of_vectors as the baseline costs.")
    }
    if (any(values <= 0)) {
      lago_abort("sweep_multiplier_not_positive", paste(
        "For `parameter = \"cost_multiplier\"`, all `values` must be",
        "positive; a non-positive cost multiplier is not meaningful."
      ), argument = "values", fix = "Give only cost multipliers above 0.")
    }
  }

  # component names to fall back on if every run fails (so the columns are
  # still meaningful). rec_int / display_components hold main effects only, so
  # main_components is preferred when interaction terms are used.
  guess_components <- if (isTRUE(dots[["include_interaction_terms"]]) &&
    !is.null(dots[["main_components"]])) {
    dots[["main_components"]]
  } else {
    dots[["intervention_components"]]
  }
  # each component gets a column of the result, next to these fixed ones
  reserved <- c("value", "rec_int_cost", "est_outcome_goal", "status")
  clashing <- intersect(gsub("`", "", guess_components), reserved)
  if (length(clashing) > 0) {
    lago_abort("component_name_reserved", paste0(
      "The intervention component(s) ", paste0("'", clashing, "'", collapse = ", "),
      " have the name of a column of the lago_sensitivity() result (",
      paste(reserved, collapse = ", "), "). Rename them in the data."
    ), argument = "intervention_components", fix = "Rename these component columns in the data.")
  }

  # --- run the sweep --------------------------------------------------------
  n <- length(values)
  runs <- vector("list", n)
  errors <- rep(NA_character_, n)
  # the code of each failed run, NA when its error was not a LAGO error
  error_codes <- rep(NA_character_, n)
  # every run validates the same inputs, so each input note is shown once
  once <- show_each_input_note_once()
  # no swept input changes the outcome model, so the runs share one fit
  if (open_fit_cache()) on.exit(close_fit_cache(), add = TRUE)
  for (i in seq_len(n)) {
    args <- dots
    if (scale_unit_costs) {
      args$unit_costs <- dots[["unit_costs"]] * values[i]
    } else if (cost_mode) {
      args$cost_list_of_vectors <- lapply(
        dots[["cost_list_of_vectors"]], function(v) v * values[i]
      )
    } else if (period_mode && is.na(values[i])) {
      # NA selects the explicit NA level of the period column
      args[[parameter]] <- NA_character_
    } else {
      args[[parameter]] <- values[i]
    }
    # the confidence set is the slow part and is not needed to see how a
    # recommendation moves, so it is forced off; quiet is honored.
    args$include_confidence_set <- FALSE
    args$quiet <- quiet

    res <- tryCatch(
      withCallingHandlers(do.call(lago_optimization, args), message = once, warning = once),
      error = function(e) e
    )
    if (inherits(res, "error")) {
      errors[i] <- conditionMessage(res)
      if (inherits(res, "lago_error")) error_codes[i] <- res$code
      # leave runs[[i]] as its pre-allocated NULL (do NOT assign NULL, which
      # would delete the element and shift the list).
    } else {
      runs[[i]] <- res
    }
    .lago_progress_tick(i, n)
  }

  ok <- !vapply(runs, is.null, logical(1))

  # --- resolve the component column names -----------------------------------
  component_names <- NULL
  first_ok <- which(ok)
  if (length(first_ok) >= 1L) {
    r <- runs[[first_ok[1]]]
    component_names <- r$display_components %||% r$intervention_components
  }
  if (is.null(component_names)) component_names <- guess_components
  if (is.null(component_names)) component_names <- character(0)
  n_comp <- length(component_names)

  # --- assemble the per-run outputs -----------------------------------------
  comp_mat <- matrix(NA_real_, nrow = n, ncol = n_comp)
  cost <- rep(NA_real_, n)
  est <- rep(NA_real_, n)
  status <- rep(NA_character_, n)
  # the goal each run targeted, which a power goal can raise above its value,
  # and whether it was shrunk
  effective <- rep(NA_real_, n)
  shrunk <- rep(NA, n)
  for (i in seq_len(n)) {
    if (ok[i]) {
      r <- runs[[i]]
      ri <- as.numeric(r$rec_int)
      if (n_comp > 0L) {
        k <- min(n_comp, length(ri))
        if (k > 0L) comp_mat[i, seq_len(k)] <- ri[seq_len(k)]
      }
      cost[i] <- as.numeric(r$rec_int_cost)
      est[i] <- as.numeric(r$est_outcome_goal)
      if (!is.null(r$effective_outcome_goal)) effective[i] <- as.numeric(r$effective_outcome_goal)
      shrunk[i] <- isTRUE(r$shrinking_method_used)
      status[i] <- "ok"
    } else {
      status[i] <- "error"
    }
  }

  df <- data.frame(value = values, stringsAsFactors = FALSE)
  if (n_comp > 0L) {
    comp_df <- as.data.frame(comp_mat, stringsAsFactors = FALSE)
    names(comp_df) <- component_names
    df <- cbind(df, comp_df)
  }
  df$rec_int_cost <- cost
  df$est_outcome_goal <- est
  df$status <- status
  rownames(df) <- NULL

  # --- baseline run (multiplier 1, or the value supplied in `...`) ----------
  baseline <- NULL
  baseline_value <- if (cost_mode) 1 else dots[[parameter]]
  if ((labels_ok || (period_mode && is.atomic(baseline_value) &&
    isTRUE(is.na(baseline_value)))) && length(baseline_value) == 1L) {
    # a period label matches only exactly, and NA matches NA
    baseline_label <- as.character(in_period_zone(baseline_value))
    idx <- which(as.character(values) %in% baseline_label & ok)
    if (length(idx) >= 1L) baseline <- runs[[idx[1]]]
  } else if (!is.null(baseline_value) && is.numeric(baseline_value) &&
    length(baseline_value) == 1L) {
    # within rounding relative to the baseline, so a value built with seq()
    # still matches, and a baseline of 0 matches only 0. Of the values within
    # that tolerance, the closest one is the baseline.
    gap <- abs(values - baseline_value)
    idx <- which(gap <= sqrt(.Machine$double.eps) * abs(baseline_value) & ok)
    if (length(idx) >= 1L) baseline <- runs[[idx[which.min(gap[idx])]]]
  }

  attr(df, "parameter") <- parameter
  attr(df, "component_names") <- component_names
  # the baseline arguments, for lago_code()
  attr(df, "lago_call_args") <- dots
  attr(df, "baseline") <- baseline
  attr(df, "effective_outcome_goal") <- effective
  attr(df, "shrinking_method_used") <- shrunk
  if (any(!ok)) {
    attr(df, "error_messages") <- stats::setNames(
      errors[!ok], as.character(values[!ok])
    )
    attr(df, "error_codes") <- stats::setNames(
      error_codes[!ok], as.character(values[!ok])
    )
  }
  class(df) <- c("lago_sensitivity", "data.frame")

  # --- one warning naming the failed values ---------------------------------
  if (any(!ok)) {
    warning(
      sprintf(
        paste0(
          "%d of %d %s run(s) failed (values: %s); their outputs are NA in ",
          "the result. See attr(x, \"error_messages\") for the messages."
        ),
        sum(!ok), n,
        if (cost_mode) "cost_multiplier" else parameter,
        paste(values[!ok], collapse = ", ")
      ),
      call. = FALSE
    )
  }

  df
}

#' Print a LAGO sensitivity analysis
#'
#' @description Prints a short header naming the varied parameter, the number
#' of runs and how many failed, then the sensitivity `data.frame`, then a
#' one-line summary of how `rec_int_cost` ranges over the sweep, from the
#' smallest to the largest value, or from the first to the last value of a
#' sweep of period labels or dates. The table and the summary round the numbers
#' to 7 significant digits and write them out without e notation, except a
#' number below 1e-6 or of 1e21 or more in size. The estimated outcome of a run
#' that reached its goal is rounded as [print.lago()] rounds it, so a goal of
#' 0.75 met by an estimate of 0.7499995 shows as 0.75. When the goal of some
#' runs could not be reached, so the shrinking method gave their
#' recommendation, a line after the table lists their values.
#'
#' @param x A `"lago_sensitivity"` object from [lago_sensitivity()].
#' @param ... Ignored.
#'
#' @return `x`, invisibly.
#'
#' @examples
#' \donttest{
#' sens <- lago_sensitivity(
#'   data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
#'   glm_family = "gaussian", link = "identity",
#'   intervention_components = c("gear", "qsec"),
#'   intervention_lower_bounds = c(0, 0),
#'   intervention_upper_bounds = c(10, 350),
#'   cost_list_of_vectors = list(c(0, 4), c(4, 6)),
#'   outcome_goal_intention = "maximize",
#'   parameter = "outcome_goal", values = c(30, 35, 40)
#' )
#' print(sens)
#' }
#'
#' @exportS3Method print lago_sensitivity
print.lago_sensitivity <- function(x, ...) {
  param <- attr(x, "parameter")
  n <- nrow(x)
  n_fail <- sum(x$status != "ok")

  cli::cli_h2("LAGO sensitivity analysis")
  cli::cli_text(
    "Varied {.field {param}} across {n} run{?s}; {n_fail} failed."
  )

  # print the plain data.frame body (not this method, to avoid recursion),
  # with each number rounded to 7 significant digits and written out without e
  # notation
  tab <- x
  class(tab) <- "data.frame"
  num <- vapply(tab, is.numeric, logical(1))
  tab[num] <- lapply(tab[num], function(v) {
    out <- .lago_num_text(signif(v, 7))
    out[is.na(out)] <- "NA"
    out
  })
  # the cost is rounded as print.lago() rounds it, so a large fixed cost does
  # not hide the part that changes
  if (is.numeric(x$rec_int_cost)) {
    cost_txt <- .lago_num_text(.lago_fmt_cost(x$rec_int_cost))
    cost_txt[is.na(cost_txt)] <- "NA"
    tab$rec_int_cost <- cost_txt
  }
  # a run that reached its goal shows its estimated outcome rounded as
  # print.lago() shows it, so a goal of 0.75 met by 0.7499995 shows as 0.75
  shrunk <- .lago_sens_shrunk(x)
  reached <- x$status == "ok" & !shrunk & is.finite(x$est_outcome_goal)
  if (any(reached)) {
    tab$est_outcome_goal[reached] <- .lago_num_text(
      .lago_fmt_interval(x$est_outcome_goal[reached])
    )
  }
  print.data.frame(tab)

  # the runs whose goal was out of reach, where the shrinking method gave the
  # recommendation, written as the table writes the values
  value_text <- function(v) {
    if (is.numeric(v)) .lago_num_text(signif(v, 7)) else as.character(v)
  }
  if (any(shrunk)) {
    cli::cli_text(sprintf(
      paste(
        "The goal could not be reached at %s = %s, so the shrinking method",
        "gave the recommendation there."
      ),
      param, paste(value_text(x$value[shrunk]), collapse = ", ")
    ))
  }

  ok <- x$status == "ok" & is.finite(x$rec_int_cost)
  if (any(ok)) {
    # each cost is paired with its own value, in increasing order of a numeric
    # value. Period labels and dates keep the order of the sweep, as the plot
    # does.
    numeric_value <- is.numeric(x$value)
    ord <- if (numeric_value) order(x$value[ok]) else seq_len(sum(ok))
    # rounded as in the table above, written out without e notation
    cost <- .lago_num_text(.lago_fmt_cost(x$rec_int_cost[ok][ord]))
    vals <- value_text(x$value[ok][ord])
    # pre-format so there are no glue braces in the interpolated string.
    msg <- sprintf("rec_int_cost is %s at %s = %s", cost[1], param, vals[1])
    # a single successful run has no second end to report
    if (length(cost) > 1L) {
      msg <- paste(msg, sprintf(
        "and %s at %s = %s", cost[length(cost)], param, vals[length(vals)]
      ))
    }
    msg <- paste0(msg, ".")
    cli::cli_text(msg)
  }

  invisible(x)
}

#' Plot a LAGO sensitivity analysis
#'
#' @description Draws the sensitivity curve with [ggplot2][ggplot2::ggplot].
#' By default (`show = "cost"`) it plots the recommended cost against the swept
#' value as a line with points: for an `"outcome_goal"` sweep this is the
#' cost-of-stringency curve, and for a `"cost_multiplier"` sweep it is a
#' straight line. With `show = "components"` it instead plots the recommended
#' value of each intervention component against the swept value, one coloured
#' line per component. Rows with `NA` outputs are dropped with a message. The
#' runs whose goal could not be reached, so the shrinking method gave their
#' recommendation, are drawn as triangles, and a caption says so. A
#' sweep of period labels or dates is drawn on a discrete axis, in the order of
#' `values`.
#'
#' @param x A `"lago_sensitivity"` object from [lago_sensitivity()].
#' @param show One of `"cost"` (default, plot `rec_int_cost`) or
#' `"components"` (plot the per-component recommended values).
#' @param ... Ignored.
#'
#' @return A [ggplot2][ggplot2::ggplot] object, or `NULL` invisibly when
#' `show = "components"` and no components are recorded.
#'
#' @examples
#' \donttest{
#' sens <- lago_sensitivity(
#'   data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
#'   glm_family = "gaussian", link = "identity",
#'   intervention_components = c("gear", "qsec"),
#'   intervention_lower_bounds = c(0, 0),
#'   intervention_upper_bounds = c(10, 350),
#'   cost_list_of_vectors = list(c(0, 4), c(4, 6)),
#'   outcome_goal_intention = "maximize",
#'   parameter = "outcome_goal", values = c(30, 35, 40)
#' )
#' plot(sens)
#' plot(sens, show = "components")
#' }
#'
#' @import ggplot2
#' @importFrom ggplot2 .data
#' @exportS3Method plot lago_sensitivity
plot.lago_sensitivity <- function(x, show = c("cost", "components"), ...) {
  show <- match.arg(show)
  param <- attr(x, "parameter")
  comps <- attr(x, "component_names")
  # period labels or dates have no numeric scale, so they go on a discrete
  # axis in the order of the sweep, and the line joins them in that order
  discrete <- !is.numeric(x$value)
  # a period sweep can hold NA, which selects the explicit NA level of the
  # period column, so a run is kept by its status and not by its value
  value_ok <- if (discrete) x$status == "ok" else is.finite(x$value)
  # the runs whose goal was out of reach are drawn as triangles, with a note
  shrunk <- .lago_sens_shrunk(x)
  point_kind <- ifelse(shrunk, "goal out of reach", "goal reached")
  shrunk_marks <- function(kept) {
    if (!any(shrunk[kept])) {
      return(NULL)
    }
    list(
      ggplot2::scale_shape_manual(
        values = c(`goal reached` = 16, `goal out of reach` = 17), name = NULL
      ),
      ggplot2::labs(caption = paste(
        "Triangles mark runs whose goal could not be reached, so the",
        "shrinking method gave the recommendation."
      ))
    )
  }
  as_axis <- function(v) {
    if (!discrete) {
      return(v)
    }
    labels <- as.character(v)
    factor(labels, levels = unique(as.character(x$value)), exclude = NULL)
  }

  if (identical(show, "cost")) {
    keep <- value_ok & is.finite(x$rec_int_cost)
    n_drop <- sum(!keep)
    if (n_drop > 0L) {
      message(n_drop, " row(s) with NA cost dropped from the plot.")
    }
    d <- data.frame(
      value = as_axis(x$value[keep]), rec_int_cost = x$rec_int_cost[keep],
      kind = point_kind[keep]
    )
    marks <- shrunk_marks(keep)
    p <- ggplot2::ggplot(
      d, ggplot2::aes(
        x = .data[["value"]], y = .data[["rec_int_cost"]], group = 1
      )
    ) +
      # a single point has no line to draw
      (if (nrow(d) > 1L) ggplot2::geom_line(color = "#0066cc")) +
      (if (is.null(marks)) {
        ggplot2::geom_point(color = "#0066cc", size = 2)
      } else {
        ggplot2::geom_point(ggplot2::aes(shape = .data[["kind"]]), color = "#0066cc", size = 2)
      }) +
      ggplot2::labs(
        title = "LAGO sensitivity: recommended cost",
        x = param, y = "recommended cost"
      ) +
      marks +
      ggplot2::theme_minimal(base_size = 14)
    return(p)
  }

  # show == "components"
  if (length(comps) == 0L) {
    message("No intervention components recorded; nothing to plot.")
    return(invisible(NULL))
  }
  # build the long data.frame with base R (tidyr is not a dependency).
  long <- do.call(rbind, lapply(comps, function(cn) {
    data.frame(
      value = as_axis(x$value),
      component = cn,
      rec_value = x[[cn]],
      kind = point_kind,
      stringsAsFactors = FALSE
    )
  }))
  keep <- rep(value_ok, length(comps)) & is.finite(long$rec_value)
  # the rows of the sweep that keep a point
  marks <- shrunk_marks(rowSums(matrix(keep, ncol = length(comps))) > 0)
  # count the rows of the sweep that lose a point, not the points
  n_drop <- sum(rowSums(matrix(!keep, ncol = length(comps))) > 0)
  if (n_drop > 0L) {
    message(n_drop, " row(s) with NA component value dropped from the plot.")
  }
  long <- long[keep, , drop = FALSE]

  p <- ggplot2::ggplot(
    long,
    ggplot2::aes(
      x = .data[["value"]], y = .data[["rec_value"]],
      color = .data[["component"]], group = .data[["component"]]
    )
  ) +
    # a component with a single point has no line to draw
    (if (anyDuplicated(long$component)) ggplot2::geom_line()) +
    (if (is.null(marks)) {
      ggplot2::geom_point(size = 2)
    } else {
      ggplot2::geom_point(ggplot2::aes(shape = .data[["kind"]]), size = 2)
    }) +
    ggplot2::labs(
      title = "LAGO sensitivity: recommended intervention",
      x = param, y = "recommended value", color = "component"
    ) +
    marks +
    ggplot2::theme_minimal(base_size = 14)
  p
}

# Whether each run of a sensitivity result used the shrinking method, FALSE for
# a failed run and for a result that does not record it.
.lago_sens_shrunk <- function(x) {
  shrunk <- attr(x, "shrinking_method_used")
  if (length(shrunk) != nrow(x)) {
    return(rep(FALSE, nrow(x)))
  }
  shrunk %in% TRUE
}

# The call arguments stored on a lago result, with a clear error for anything
# else. A data frame here is most likely the data of a copied
# lago_optimization() call given first and unnamed.
stored_call_args <- function(object) {
  if (is.data.frame(object)) {
    lago_abort("object_is_data_frame", paste(
      "The first argument is a data frame, but it is read as `object`, which",
      "must be a `lago` result from lago_optimization(). Name the data, as in",
      "data = my_data."
    ), argument = "object", fix = "Name the data argument, as in data = my_data.")
  }
  if (!inherits(object, "lago")) {
    lago_abort("not_a_lago_result", paste(
      "`object` must be a `lago` result from lago_optimization(). Pass the",
      "lago_optimization() arguments directly if you do not have one."
    ), argument = "object", fix = "Pass a result of lago_optimization() or pass its arguments directly.")
  }
  stored <- attr(object, "lago_call_args")
  if (is.null(stored)) {
    lago_abort("object_without_call_args", paste(
      "`object` does not carry its call arguments (it was created by an",
      "older version of lago_optimization()). Refit with the current version",
      "of the package, or pass the lago_optimization() arguments directly."
    ), argument = "object", fix = "Refit with the current version or pass the lago_optimization() arguments directly.")
  }
  stored
}

# The stored call arguments of a result with the overrides applied. An override
# of the unit cost settings drops a stored cost_list_of_vectors, which
# lago_optimization() would otherwise use in their place. A result from version
# 1.1.0 or older, which has no unit_cost_doses argument, stored FALSE for
# include_center_effects as its default, which center level data turned into
# TRUE. That FALSE is read as the default, so it is resolved again for the data.
merge_call_args <- function(stored, overrides) {
  # an unnamed argument has no stored argument to override, so it would be lost
  if (length(overrides) && (is.null(names(overrides)) || any(names(overrides) == ""))) {
    lago_abort("dots_unnamed", paste(
      "Every argument in `...` must be named when `object` is given, such as",
      "outcome_goal = 30, since it overrides the argument of that name stored",
      "on `object`. An unnamed argument would be dropped."
    ), argument = "...", fix = "Name every argument in the call, as in outcome_goal = 30.")
  }
  merged <- stored
  older <- !"unit_cost_doses" %in% names(stored)
  if (older && identical(stored$include_center_effects, FALSE)) {
    merged["include_center_effects"] <- list(NULL)
  }
  for (nm in names(overrides)) merged[[nm]] <- overrides[[nm]]
  unit_settings <- c("unit_costs", "default_cost_fxn_type", "unit_cost_doses")
  if (any(unit_settings %in% names(overrides)) &&
    !"cost_list_of_vectors" %in% names(overrides) && !is.null(merged$unit_costs)) {
    merged$cost_list_of_vectors <- NULL
  }
  merged
}

# Return a handler that shows each distinct input note or input warning once
# and hides later copies of the same text. A warning from fitting the outcome
# model is handled the same way, since the runs of a sweep share one fit and
# each run raises its warnings again. Every other condition, such as a note
# about one run's power goal or the cli progress lines, is shown for every run.
show_each_input_note_once <- function() {
  seen <- character(0)
  function(m) {
    if (!inherits(m, c("lago_input_note", "lago_input_warning")) &&
      !(inherits(m, "warning") && raised_by_model_fit())) {
      return(invisible(NULL))
    }
    # with warnings made errors, every run must stop as a single run would
    if (inherits(m, "warning") && getOption("warn") >= 2) {
      return(invisible(NULL))
    }
    text <- conditionMessage(m)
    if (text %in% seen) {
      invokeRestart(if (inherits(m, "warning")) "muffleWarning" else "muffleMessage")
    }
    seen <<- c(seen, text)
  }
}

# Whether the condition being handled was raised while the outcome model was
# fitted, or while a cached fit raised its warnings again. A calling handler
# runs on top of the frames that signaled the condition, so the fit is on the
# call stack exactly then.
raised_by_model_fit <- function() {
  any(vapply(sys.calls(), function(cl) {
    is.call(cl) && identical(cl[[1]], quote(cached_outcome_model_fitting))
  }, logical(1)))
}

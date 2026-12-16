# Starting settings for a LAGO optimization, read from the data, for programs
# such as AI agents that do not know good values yet.

# the columns the package reads by their names
.lago_role_columns <- c("center", "period", "group", "center_sample_size", "proportion")

#' Suggest starting settings for a LAGO optimization
#'
#' `lago_suggest_settings()` reads the data and proposes arguments for
#' [lago_optimization()]: the outcome type, the intervention components, their
#' bounds and grid steps, and the range of outcomes a goal can take. It is
#' meant for programs, such as AI agents, that need a reasonable start. Every
#' suggestion is only a start: the bounds should be what the next stage can
#' deliver, and the costs and the goal must come from the people who run the
#' trial, so the result lists what is still needed.
#'
#' The suggestions are:
#' * the outcome type: binary when the outcome holds only 0 and 1, or TRUE and
#'   FALSE, and continuous otherwise, unless `outcome_type` is given.
#' * the components: the numeric columns other than the outcome and the
#'   columns the package reads by name (center, period, group,
#'   center_sample_size and proportion), unless `intervention_components` is
#'   given.
#' * the bounds: the range of each component on the rows with an observed
#'   outcome, with a lower bound of at least 0, since a bound outside the
#'   data asks the model to extrapolate.
#' * the grid steps: a twentieth of each range.
#' * the goal range: the observed mean of the outcome, and the lowest and
#'   highest outcome the fitted model gives at the corners of the bounds, so a
#'   goal can be picked inside what is reachable. It needs the model to fit,
#'   and is `NULL` when it does not.
#' * the columns the package would use for fixed center or time effects, a
#'   group or center level data, when the data has them.
#'
#' @param data A data frame.
#' @param outcome_name The name of the outcome column.
#' @param outcome_type `"binary"` or `"continuous"`, or `NULL` to read it from
#'   the outcome.
#' @param intervention_components The names of the component columns, or
#'   `NULL` to suggest them.
#' @return A list of class `"lago_suggestion"` with:
#' \describe{
#'   \item{arguments}{The suggested arguments of [lago_optimization()], as a
#'     named list, without the costs and the goal.}
#'   \item{goal_range}{`NULL`, or a list with `observed_mean`,
#'     `lowest_reachable` and `highest_reachable`.}
#'   \item{special_columns}{The columns the package reads by name that the data
#'     has.}
#'   \item{needed}{What is still needed before a run, as text.}
#'   \item{notes}{How each suggestion was made, as text.}
#' }
#' [lago_as_list()], [lago_to_json()] and [lago_summary_text()] also take it.
#' @examples
#' s <- lago_suggest_settings(mtcars, "mpg", intervention_components = c("gear", "qsec"))
#' s$arguments$intervention_upper_bounds
#' s$goal_range
#' lago_summary_text(s)
#' @export
lago_suggest_settings <- function(data, outcome_name, outcome_type = NULL,
                                  intervention_components = NULL) {
  if (!is.data.frame(data) || nrow(data) == 0) {
    lago_abort("data_not_data_frame",
      "The argument 'data' must be a data frame with at least one row.",
      argument = "data",
      fix = "Pass the trial data as a data frame."
    )
  }
  if (!is.character(outcome_name) || length(outcome_name) != 1 || !outcome_name %in% names(data)) {
    lago_abort("column_not_found",
      "'outcome_name' must name one column of 'data'.",
      argument = "outcome_name",
      fix = "Set outcome_name to the name of the outcome column."
    )
  }
  y <- data[[outcome_name]]
  observed <- !is.na(y)
  notes <- character(0)
  if (is.null(outcome_type)) {
    values <- unique(stats::na.omit(y))
    binary <- is.logical(y) || (is.numeric(y) && length(values) > 0 && all(values %in% c(0, 1)))
    outcome_type <- if (binary) "binary" else "continuous"
    notes <- c(notes, paste0(
      "The outcome is read as ", outcome_type, ", since it ",
      if (binary) "holds only 0 and 1, or TRUE and FALSE." else "holds other values."
    ))
  }
  if (!outcome_type %in% c("binary", "continuous")) {
    lago_abort("outcome_type_invalid",
      "'outcome_type' must be \"binary\" or \"continuous\".",
      argument = "outcome_type",
      fix = "Set outcome_type to \"binary\" or \"continuous\", or leave it NULL."
    )
  }
  special <- intersect(.lago_role_columns, names(data))
  if (is.null(intervention_components)) {
    numeric_cols <- names(data)[vapply(data, is.numeric, logical(1))]
    intervention_components <- setdiff(numeric_cols, c(outcome_name, special))
    notes <- c(notes, paste0(
      "The components are the numeric columns other than the outcome and the ",
      "columns the package reads by name. Keep only those the next stage can set."
    ))
  }
  missing_cols <- setdiff(intervention_components, names(data))
  if (length(missing_cols) > 0) {
    lago_abort("column_not_found",
      paste0(
        "The intervention component(s) ", paste0("'", missing_cols, "'", collapse = ", "),
        " are not columns of 'data'."
      ),
      argument = "intervention_components",
      fix = "Name columns of the data as the intervention components."
    )
  }
  if (length(intervention_components) == 0) {
    lago_abort("length_mismatch",
      "The data has no numeric column that could be an intervention component.",
      argument = "intervention_components",
      fix = "Add the component columns to the data, or name them in intervention_components."
    )
  }
  ranges <- lapply(intervention_components, function(comp) {
    v <- suppressWarnings(as.numeric(data[[comp]][observed]))
    v <- v[is.finite(v)]
    if (length(v) == 0) c(NA_real_, NA_real_) else range(v)
  })
  lower <- vapply(ranges, function(r) max(0, r[1]), numeric(1))
  upper <- vapply(ranges, function(r) r[2], numeric(1))
  names(lower) <- names(upper) <- intervention_components
  if (any(ranges_cut <- vapply(ranges, function(r) isTRUE(r[1] < 0), logical(1)))) {
    notes <- c(notes, paste0(
      "The lower bound of ", paste0("'", intervention_components[ranges_cut], "'", collapse = ", "),
      " is 0, since the package takes bounds of 0 or more."
    ))
  }
  notes <- c(notes, "The bounds are the range of each component on the rows with an observed outcome.")
  step <- ifelse(upper > lower, (upper - lower) / 20, 1)
  arguments <- list(
    outcome_name = outcome_name,
    outcome_type = outcome_type,
    intervention_components = intervention_components,
    intervention_lower_bounds = lower,
    intervention_upper_bounds = upper,
    confidence_set_grid_step_size = step
  )
  if ("center" %in% special) {
    notes <- c(notes, "The data has a 'center' column, so center effects can be included.")
  }
  if ("period" %in% special) {
    notes <- c(notes, "The data has a 'period' column, so time effects can be included.")
  }
  goal_range <- .lago_goal_range(data, arguments)
  if (!is.null(attr(goal_range, "problem"))) {
    notes <- c(notes, paste0(
      "There is no goal range, since the outcome model with these components ",
      "does not fit: ", attr(goal_range, "problem")
    ))
    goal_range <- NULL
  }
  needed <- c(
    "The costs: unit_costs or cost_list_of_vectors, one per component.",
    "The goal: outcome_goal, or power_goal with the next stage sizes."
  )
  if (anyNA(c(lower, upper))) {
    needed <- c(needed, "Bounds for the components that have no observed values.")
  }
  structure(
    list(
      arguments = arguments,
      goal_range = goal_range,
      special_columns = special,
      needed = needed,
      notes = notes
    ),
    class = "lago_suggestion"
  )
}

# the observed mean of the outcome, and the lowest and highest outcome of the
# fitted model at the corners of the bounds, or NULL when it cannot be fitted
.lago_goal_range <- function(data, arguments) {
  lower <- arguments$intervention_lower_bounds
  upper <- arguments$intervention_upper_bounds
  if (anyNA(c(lower, upper))) return(NULL)
  check <- lago_check_settings(
    data = data, outcome_name = arguments$outcome_name,
    outcome_type = arguments$outcome_type,
    intervention_components = arguments$intervention_components,
    intervention_lower_bounds = unname(lower), intervention_upper_bounds = unname(upper),
    unit_costs = rep(1, length(lower)), default_cost_fxn_type = "linear",
    outcome_goal = mean(data[[arguments$outcome_name]], na.rm = TRUE)
  )
  if (!isTRUE(check$ok)) return(structure(list(), problem = check$problem$message))
  # the linear predictor is lowest and highest at a corner of the bounds, where
  # each component sits at the bound its coefficient favors
  b <- check$settings$coefficients
  slope <- b[arguments$intervention_components]
  ends <- cbind(slope * lower, slope * upper)
  eta <- b[["(Intercept)"]] + c(sum(apply(ends, 1, min)), sum(apply(ends, 1, max)))
  reach <- if (identical(check$settings$link, "logit")) stats::plogis(eta) else eta
  list(
    observed_mean = mean(as.numeric(data[[arguments$outcome_name]]), na.rm = TRUE),
    lowest_reachable = min(reach),
    highest_reachable = max(reach)
  )
}

#' @export
print.lago_suggestion <- function(x, ...) {
  cat(lago_summary_text(x), "\n", sep = "")
  invisible(x)
}

#' @export
lago_summary_text.lago_suggestion <- function(x) {
  a <- x$arguments
  bounds <- paste0(
    a$intervention_components, " from ",
    .lago_num_text(.lago_fmt_value(a$intervention_lower_bounds)), " to ",
    .lago_num_text(.lago_fmt_value(a$intervention_upper_bounds)),
    collapse = ", "
  )
  goal <- if (!is.null(x$goal_range)) {
    paste0(
      " The outcome averages ", .lago_num_text(.lago_fmt_interval(x$goal_range$observed_mean)),
      ", and within these bounds the model reaches ",
      .lago_num_text(.lago_fmt_interval(x$goal_range$lowest_reachable)), " to ",
      .lago_num_text(.lago_fmt_interval(x$goal_range$highest_reachable)),
      ", so a goal should lie in that range."
    )
  } else {
    ""
  }
  paste0(
    "Suggested start: a ", a$outcome_type, " outcome '", a$outcome_name,
    "', with ", bounds, ".", goal, " Still needed: the costs and the goal."
  )
}

#' @export
lago_as_list.lago_suggestion <- function(x, ...) {
  a <- x$arguments
  a$intervention_components <- as.list(a$intervention_components)
  a$intervention_lower_bounds <- as.list(a$intervention_lower_bounds)
  a$intervention_upper_bounds <- as.list(a$intervention_upper_bounds)
  a$confidence_set_grid_step_size <- as.list(stats::setNames(
    a$confidence_set_grid_step_size, unlist(a$intervention_components)
  ))
  list(
    schema_version = .lago_json_schema_version,
    kind = "lago_suggestion",
    summary = lago_summary_text(x),
    arguments = a,
    goal_range = x$goal_range,
    special_columns = as.list(x$special_columns),
    needed = as.list(x$needed),
    notes = as.list(x$notes),
    about = .lago_about()
  )
}

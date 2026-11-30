#' Calculate the confidence set for a recommended intervention
#'
#' @description Calculates the confidence set for the recommended
#' intervention. lago_optimization() calls it when include_confidence_set is
#' TRUE, and it can also be called directly.
#'
#' @param predictors_data A data.frame. The input data containing
#' the intervention components and center characteristics. For a continuous
#' outcome its rows must be the rows fitted_model was fitted on (drop the rows
#' in stats::na.action(fitted_model)).
#' @param include_center_effects A boolean. Specifies whether the fixed effects
#' should be included in the outcome model.
#' @param center_weights_for_outcome_goal A numeric vector. Specifies the
#' weights that will be used for calculating recommended interventions that
#' satisfy the outcome goal for an (weighted) average center.
#' There is one weight per center the fitted model has, in the order of its
#' center levels (\code{fitted_model$xlevels$center}), so the first weight is
#' for the reference center. Named weights are matched to those centers by
#' name instead, and their names must be the centers, each once.
#' The weights need to sum up to 1, and must all be non-negative and finite.
#' A weight of 0 is allowed and excludes that center from the average. Only
#' used, and only checked, when include_center_effects is TRUE. A vector whose
#' sum is not 1 is refused here rather than renormalised: the interval is
#' computed AT the weights the optimization ran with, so rescaling them would
#' report an interval for a different weighting than the point estimate beside
#' it. lago_optimization() refuses the same vectors, and normalises within the
#' tolerance the ones it accepts, so weights arriving from it always sum to 1.
#' @param include_time_effects A boolean. Specifies whether the fixed time
#' effects should be included in the outcome model.
#' @param time_effect_optimization_value The period the confidence set is
#' computed at, as the value of the "period" column that identifies it. The
#' recommended intervention and the estimated outcome reported alongside the
#' confidence set are computed at this period, so the interval is computed at
#' it too. Required when include_time_effects is TRUE.
#' @param additional_covariates A character vector. The names of the columns in
#' the dataset that represent additional covariates that need to be included
#' in the outcome model. This includes interaction terms or any other additional
#' covariates.
#' @param intervention_components A character vector. The names of the columns
#' in the dataset that represent the intervention components.
#' @param include_interaction_terms A boolean. Specifies whether there are
#' interaction terms in the intervention components.
#' @param main_components A character vector. Specifies the main intervention
#' components in the presence of interaction terms.
#' @param outcome_data A vector. The input data containing the outcome
#' of interest, one value per fitted row for a continuous outcome.
#' @param fitted_model A glm(). The fitted glm() outcome model. Continuous
#' covariance uses its actual prior.weights in fitted row order, not the
#' working weights or the original weights argument. A NULL prior.weights
#' field falls back to unit weights for direct calls. Otherwise it must be a
#' finite nonnegative numeric vector with one entry per fitted row.
#' Every factor, character and logical predictor must be treatment coded with
#' its first level as the reference and each coefficient named after its level,
#' as lago_optimization() fits it. A model
#' fitted with another coding, such as \code{contr.sum} or an ordered
#' factor's \code{contr.poly}, is refused.
#' @param link A character string. The link function the interval is computed
#' on, either "logit" or "identity". These are the only links the outcome
#' machinery implements, see supported_outcome_links().
#' @param outcome_goal A numeric value. Specifies the outcome goal, a desired
#' probability or mean value.
#' @param outcome_type A character string. Specifies the type of the outcome.
#' Must be either "continuous" for continuous outcomes or "binary" for binary
#' outcomes.
#' @param intervention_lower_bounds A numeric vector. Specifies the lower bounds
#' of the intervention components.
#' @param intervention_upper_bounds A numeric vector. Specifies the upper bounds
#' of the intervention components.
#' @param confidence_set_grid_step_size A numeric vector. Specifies the step
#' size of the grid search algorithm used in the confidence set calculation.
#' @param center_characteristics A character vector. The names of the columns in
#' the dataset that represent the center characteristics.
#' @param center_characteristics_optimization_values A numeric vector. The
#' fixed values of the center characteristics at which the confidence set is
#' computed, so the confidence set is specific to a center with these
#' characteristic values. Must have the same length and order as
#' center_characteristics.
#' @param confidence_set_alpha A numeric value. The type I error considered in
#' the confidence set calculations.
#' @param cluster_id A list of one or two vectors, a single vector, or NULL.
#' The cluster vectors themselves, not column names, each with one entry per
#' fitted row, used for a clustered variance when the "outcome_type" is
#' continuous. An empty list is the same as NULL. [lago_optimization()] leaves
#' it NULL, since its fixed center and time effects already model the centers
#' and periods.
#' @param cost_list_of_vectors A list of numeric vectors. The cost vectors
#' used in the LAGO optimization. Each must hold at least one finite number.
#' @param rec_int A numeric vector, the recommended interventions calculated
#' from the optimization step.
#'
#' Named values of rec_int, the bounds, the grid steps, the cost list and the
#' center characteristic values are matched to the components (or the center
#' characteristics) by name, with the rule lago_optimization() uses. The names
#' are read when one of them is an expected name, or when there are two or more
#' values and each has a name, and then they must be the expected names, each
#' once. Other names, such as the "50%" that quantile() gives one value, are
#' ignored.
#'
#' @return List(
#'   confidence_set_size_percentage = <number, the size of the confidence set
#'     as a fraction of the grid. Both the count of qualifying interventions
#'     and the size of the grid count grid interventions only, so rec_int is
#'     excluded from each>,
#'   rec_int_ci = <named numeric c(lower, upper), each bound rounded to 3
#'     decimal places, or to 4 significant digits when it is below 0.1 in
#'     absolute value,
#'     the confidence interval at rec_int. Computed whether or not it covers
#'     the outcome goal, so callers never have to look for rec_int inside cs.
#'     For a binary outcome on the logit link both bounds are confined to
#'     \[0, 1\], where the estimate is a probability by construction and the
#'     interval around it therefore belongs in that range; the interval is
#'     still the delta-method one and a bound at exactly 0 or 1 is one that has
#'     been truncated to the range. Not confined on the identity link, where the
#'     estimate is the linear predictor and is itself unbounded, so confining
#'     the interval would report one that excludes its own estimate. That
#'     estimate leaving \[0, 1\] is a defect in its own right and not this one;
#'     lago_optimization() now warns when it does, so it is flagged rather than
#'     silent, and the interval is still reported as computed for the same
#'     reason as before. Not confined for a continuous outcome either, whose
#'     range is not knowable here. The exception, for both outcome types, is
#'     the weighted average center on the logit link, whose estimate is the
#'     weighted mean of the centers' probabilities: its interval is the delta
#'     method interval of that mean and is confined to \[0, 1\]. NULL when that
#'     interval is not computable>,
#'   cs = <data.frame of the grid interventions whose confidence interval
#'     covers the outcome goal, with their interval bounds and cost. rec_int is
#'     never one of its rows, and need not be a grid intervention at all.
#'     NULL when no grid intervention qualifies>
#' )
#'
#' @details
#' Continuous covariance treats fitted prior weights as relative observation
#' weights. Scaling all weights by the same positive constant leaves the
#' covariance unchanged for a fixed fit. Zero weight rows contribute nothing,
#' but fitted row and cluster validation still includes them. Singular weighted
#' bread is refused without regularization.
#'
#' For the identity link without clusters, the bread is the inverse of
#' \eqn{X^T W X}. The residual scale is \eqn{\sum_i w_i (y_i - \mu_i)^2}
#' divided by the positive weight row count minus the design column count.
#' This denominator must be positive. For a full rank Gaussian identity fit,
#' this is the usual estimated dispersion covariance. With clusters, the
#' score for each row is \eqn{w_i x_i (y_i - \mu_i)}.
#'
#' For the logit link, the existing Gauss Newton sandwich is retained. Set
#' \eqn{d_i = \mu_i (1 - \mu_i) x_i}. The bread is the inverse of
#' \eqn{\sum_i w_i d_i d_i^T} and the row score is
#' \eqn{w_i d_i (y_i - \mu_i)}. Without clusters the meat is the sum of row
#' score outer products (HC0). With clusters, for either link, the meat is the
#' sum of cluster score outer products (CR0). Two clustering dimensions use
#' the first covariance plus the second minus the intersection covariance,
#' where the intersection is each pair of clusters that occurs in the data.
#' That sum need not be positive semidefinite. When it is not, its negative
#' eigenvalues are set to 0, as Cameron, Gelbach and Miller (2011) suggest,
#' and a warning says so. They are the eigenvalues of the covariance of the
#' fitted coefficients. No finite sample correction is added.
#'
#' On the identity link with a family other than gaussian, such as
#' quasipoisson, the unclustered covariance is the model based one of
#' stats::vcov(fitted_model). With clusters, \eqn{w_i} above is then the IRLS
#' working weight of the fit (\code{fitted_model$weights}), the prior weight
#' divided by the family's variance function, so the clustered covariance is
#' the sandwich form of the same fit.
#'
#' These formulas extend the existing continuous covariance definition. They
#' are not a frequency weight or survey design variance. In particular, the
#' existing continuous quasibinomial covariance on the logit link does not use
#' that family's variance function: it is the Gauss-Newton sandwich of a least
#' squares fit of the logit curve, for gaussian and quasibinomial fits alike,
#' and not the sandwich of the quasibinomial estimating equation. This weight
#' extension does not make it a general GLM covariance. Binary outcomes continue to use stats::vcov(fitted_model).
#' Center weights for the outcome goal are separate from observation weights.
#'
#' @import stats
#' @importFrom rje expit logit
#'
#' @examples
#' # Normally reached through lago_optimization(include_confidence_set = TRUE).
#' # Called directly it needs the fitted outcome model and the recommended
#' # intervention from the optimization step, so both are taken from a run of
#' # the optimizer rather than refitting the model by hand. get_confidence_set()
#' # binds its prediction matrix to the coefficient vector by name, so a
#' # hand-fitted model may list its terms in any order. It must be fitted on
#' # exactly the predictors passed here, though: the intercept, the fixed
#' # center effects, the fixed time effects, the intervention components, the
#' # additional covariates and the center characteristics. Any other set of
#' # coefficients is an error naming what did not match.
#' # The lower bounds start at 1 while the data also contains 0s, so the
#' # optimizer warns about that; the warning is expected here.
#' opt <- lago_optimization(
#'   data = BB_data,
#'   outcome_name = "pp3_oxytocin_mother",
#'   outcome_type = "binary",
#'   glm_family = "binomial",
#'   intervention_components = c("coaching_updt", "launch_duration"),
#'   center_characteristics = c("birth_volume_100"),
#'   center_characteristics_optimization_values = 1.75,
#'   intervention_lower_bounds = c(1, 1),
#'   intervention_upper_bounds = c(40, 5),
#'   cost_list_of_vectors = list(c(0, 1700), c(0, 8000)),
#'   outcome_goal = 0.85,
#'   outcome_goal_intention = "maximize",
#'   include_confidence_set = FALSE,
#'   quiet = TRUE
#' )
#'
#' intervention_components <- c("coaching_updt", "launch_duration")
#' predictors <- c(intervention_components, "birth_volume_100")
#'
#' cs <- get_confidence_set(
#'   predictors_data = BB_data[, predictors, drop = FALSE],
#'   intervention_components = intervention_components,
#'   outcome_data = BB_data$pp3_oxytocin_mother,
#'   fitted_model = opt$model,
#'   link = "logit",
#'   outcome_goal = 0.85,
#'   outcome_type = "binary",
#'   intervention_lower_bounds = c(1, 1),
#'   intervention_upper_bounds = c(40, 5),
#'   confidence_set_grid_step_size = c(1, 1),
#'   center_characteristics = "birth_volume_100",
#'   center_characteristics_optimization_values = 1.75,
#'   cost_list_of_vectors = list(c(0, 1700), c(0, 8000)),
#'   rec_int = opt$rec_int
#' )
#'
#' # Fraction of the grid inside the 95% confidence set: 18 of the 200 grid
#' # interventions qualify here (40 coaching values by 5 launch durations), so
#' # 0.09. print() shows the same number as a percentage.
#' cs$confidence_set_size_percentage
#'
#' # The confidence interval at the recommended intervention, reported in its
#' # own field as c(lower, upper). It is computed whether or not it covers the
#' # outcome goal, so it is available even when no grid intervention qualifies.
#' # lago_optimization() reports this interval as $est_outcome_ci.
#' cs$rec_int_ci
#'
#' # rec_int need not be one of the grid interventions, and here it is not:
#' # its launch_duration is about 2.78 while the grid steps through whole
#' # days. It is never a row of cs either, which holds the 18 qualifying grid
#' # interventions and nothing else.
#' opt$rec_int
#' head(cs$cs)
#'
#' @keywords internal
#' @family LAGO functions
#' @seealso [lago_optimization()]
#' @export
#'
get_confidence_set <- function(
    predictors_data,
    include_center_effects = FALSE,
    center_weights_for_outcome_goal = 1,
    include_time_effects = FALSE,
    time_effect_optimization_value = NULL,
    additional_covariates = NULL,
    intervention_components,
    include_interaction_terms = FALSE,
    main_components = NULL,
    outcome_data,
    fitted_model,
    link,
    outcome_goal,
    outcome_type,
    intervention_lower_bounds,
    intervention_upper_bounds,
    confidence_set_grid_step_size,
    center_characteristics = NULL,
    center_characteristics_optimization_values = 0,
    confidence_set_alpha = 0.05,
    cluster_id = NULL,
    cost_list_of_vectors,
    rec_int) {
  # lago_optimization() checks these in validate_inputs(), and a direct call
  # gets the same checks, as a wrong value gives a wrong set with no error
  n_components <- length(
    if (include_interaction_terms) main_components else intervention_components
  )
  component_names <- gsub("`", "", if (include_interaction_terms) main_components else intervention_components)
  if (!is.numeric(rec_int) || length(rec_int) != n_components ||
    !all(is.finite(rec_int))) {
    lago_abort("rec_int_invalid", paste0(
      "rec_int must be the recommended intervention, ", n_components,
      " finite number(s), one per ",
      if (include_interaction_terms) "main component" else "intervention component",
      "."
    ),
      argument = "rec_int",
      fix = "Give rec_int one finite number per component, such as the rec_int that lago_optimization() returns."
    )
  }
  # Named values are matched to the components by name, with the rule
  # lago_optimization() uses, see match_by_names(). A single value with a
  # name of another kind, such as the "50%" quantile() gives, keeps its value.
  component_what <- if (include_interaction_terms) "main components" else "intervention components"
  rec_int <- match_by_names(drop_1d_array(rec_int), component_names, "rec_int", component_what)
  # one cost function, and one bound and grid step each, per component
  if (!is.list(cost_list_of_vectors) || length(cost_list_of_vectors) != n_components) {
    lago_abort("cost_vectors_length", paste0(
      "cost_list_of_vectors must be a list with one cost vector per component, ",
      n_components, " in all."
    ),
      argument = "cost_list_of_vectors",
      fix = "Give cost_list_of_vectors as a list with one cost vector per component."
    )
  }
  usable_costs <- vapply(cost_list_of_vectors, function(coefficients) {
    is.numeric(coefficients) && length(coefficients) > 0 && all(is.finite(coefficients))
  }, logical(1))
  if (!all(usable_costs)) {
    lago_abort("cost_vectors_not_finite", paste0(
      "Each vector in cost_list_of_vectors must hold at least one ",
      "coefficient, and each coefficient must be a finite number, but the ",
      "vector(s) at position(s) ", paste(which(!usable_costs), collapse = ", "),
      " do not. NA, NaN, Inf, -Inf and text are not coefficients."
    ),
      argument = "cost_list_of_vectors",
      fix = "Give each cost vector at least one coefficient and make every coefficient a finite number."
    )
  }
  cost_list_of_vectors <- match_by_names(
    cost_list_of_vectors, component_names, "cost_list_of_vectors", component_what
  )
  sizes <- list(
    intervention_lower_bounds = intervention_lower_bounds,
    intervention_upper_bounds = intervention_upper_bounds,
    confidence_set_grid_step_size = confidence_set_grid_step_size
  )
  for (size_name in names(sizes)) {
    v <- drop_1d_array(sizes[[size_name]])
    if (!is.numeric(v) || length(v) != n_components || !all(is.finite(v))) {
      lago_abort("component_values_invalid",
        paste0(size_name, " must be ", n_components, " finite number(s), one per component."),
        argument = size_name,
        fix = "Give one finite number per component."
      )
    }
    sizes[[size_name]] <- match_by_names(v, component_names, size_name, component_what)
  }
  intervention_lower_bounds <- sizes$intervention_lower_bounds
  intervention_upper_bounds <- sizes$intervention_upper_bounds
  confidence_set_grid_step_size <- sizes$confidence_set_grid_step_size
  if (any(intervention_lower_bounds > intervention_upper_bounds)) {
    lago_abort("bounds_order",
      "Each intervention_lower_bounds must not be above its intervention_upper_bounds.",
      argument = "intervention_lower_bounds",
      fix = "Give each lower bound at or below its upper bound."
    )
  }
  if (any(confidence_set_grid_step_size <= 0)) {
    lago_abort("grid_step_not_positive",
      "confidence_set_grid_step_size must be above 0 for each component.",
      argument = "confidence_set_grid_step_size",
      fix = "Give each component a grid step size above 0."
    )
  }
  if (!is.numeric(confidence_set_alpha) || length(confidence_set_alpha) != 1 ||
    !is.finite(confidence_set_alpha) || confidence_set_alpha <= 0 ||
    confidence_set_alpha >= 1) {
    lago_abort("alpha_out_of_range",
      "confidence_set_alpha must be a single number between 0 and 1.",
      argument = "confidence_set_alpha",
      fix = "Give confidence_set_alpha as a single number between 0 and 1, such as 0.05."
    )
  }
  if (!is.numeric(outcome_goal) || length(outcome_goal) != 1 ||
    !is.finite(outcome_goal)) {
    lago_abort("outcome_goal_invalid",
      "outcome_goal must be a single finite number.",
      argument = "outcome_goal",
      fix = "Give outcome_goal as a single finite number."
    )
  }
  # one center weight per center the model was fitted with, and the center
  # and period columns as factors on the model's levels, as
  # lago_optimization() passes them
  if (inherits(fitted_model, "glm")) {
    levels_of <- function(term) fitted_model$xlevels[[term]]
    if (include_center_effects && !is.null(levels_of("center")) &&
      length(center_weights_for_outcome_goal) != length(levels_of("center"))) {
      lago_abort("center_weights_length", paste0(
        "center_weights_for_outcome_goal must have one weight per center of ",
        "'fitted_model', ", length(levels_of("center")), " in all (",
        paste0("'", levels_of("center"), "'", collapse = ", "), "), but it has ",
        length(center_weights_for_outcome_goal), ". Its default of 1 is for a ",
        "model without center effects."
      ),
        argument = "center_weights_for_outcome_goal",
        fix = "Give one weight per center of the fitted model."
      )
    }
    # named weights are matched to the model's centers by name, with the rule
    # validate_inputs() uses
    weight_names <- names(center_weights_for_outcome_goal)
    if (include_center_effects && !is.null(levels_of("center")) && !is.null(weight_names)) {
      center_levels <- levels_of("center")
      level_keys <- ifelse(is.na(center_levels), "NA", center_levels)
      name_keys <- ifelse(is.na(weight_names), "NA", weight_names)
      if (anyDuplicated(name_keys) > 0 || !setequal(name_keys, level_keys)) {
        lago_abort("center_weights_names", paste0(
          "The names of center_weights_for_outcome_goal must be the centers ",
          "of 'fitted_model', each once: ",
          paste0("'", center_levels, "'", collapse = ", "),
          ". Fix the names, or remove them with unname() to match the ",
          "weights to the centers in this order."
        ),
          argument = "center_weights_for_outcome_goal",
          fix = "Name each weight after one center of the fitted model, or remove the names with unname()."
        )
      }
      center_weights_for_outcome_goal <-
        unname(center_weights_for_outcome_goal[match(level_keys, name_keys)])
    }
    for (term in c(if (include_center_effects) "center", if (include_time_effects) "period")) {
      if (term %in% names(predictors_data) && !is.factor(predictors_data[[term]]) &&
        !is.null(levels_of(term))) {
        predictors_data[[term]] <- factor(predictors_data[[term]], levels = levels_of(term))
      }
    }
  }
  if (identical(outcome_type, "continuous") && is.data.frame(predictors_data)) {
    refuse_continuous_na_level(predictors_data, names(predictors_data),
      include_center_effects, include_time_effects,
      way_out = "skip the confidence set"
    )
  }
  # Called directly, it checks the center characteristic values against the
  # rows the given model was fitted on, as lago_optimization() does for its
  # own fit. lago_optimization() calls the implementation below, so it warns
  # once and not twice.
  # one finite value per center characteristic, matched to them by name as
  # validate_inputs() does
  if (length(center_characteristics) > 0) {
    center_characteristics_optimization_values <-
      drop_1d_array(center_characteristics_optimization_values)
    if (!(is.vector(center_characteristics_optimization_values) &&
      is.numeric(center_characteristics_optimization_values))) {
      lago_abort("center_characteristic_values_invalid",
        "center_characteristics_optimization_values must be a numeric vector.",
        argument = "center_characteristics_optimization_values",
        fix = "Give one finite number per center characteristic."
      )
    }
    if (length(center_characteristics_optimization_values) != length(center_characteristics) ||
      !all(is.finite(center_characteristics_optimization_values))) {
      lago_abort("center_characteristic_values_invalid", paste0(
        "center_characteristics_optimization_values must be finite numbers, ",
        "one per center characteristic, ", length(center_characteristics),
        " in all. NA, NaN, Inf and -Inf name no center."
      ),
        argument = "center_characteristics_optimization_values",
        fix = "Give one finite number per center characteristic."
      )
    }
    center_characteristics_optimization_values <- match_by_names(
      center_characteristics_optimization_values, center_characteristics,
      "center_characteristics_optimization_values", "center characteristics"
    )
  }
  if (!is.null(center_characteristics) && inherits(fitted_model, "glm")) {
    frame <- stats::model.frame(fitted_model)
    # the prior weights, as glm() keeps them, one per fitted row, and a row it
    # fits has one above 0. stats::weights() pads them to the data rows under
    # na.exclude, so the field is read directly.
    w <- fitted_model$prior.weights %||% rep(1, nrow(frame))
    fitted <- !is.na(w) & w > 0
    # a characteristic the model does not have gives NULL, and is skipped
    columns <- lapply(center_characteristics, function(cc) frame[[cc]][fitted])
    warn_outside_centers(center_characteristics, center_characteristics_optimization_values, columns)
  }
  # called by name, so an error inside names the arguments rather than carry
  # their values, which can be a whole data set
  arg_names <- names(formals(get_confidence_set))
  impl_call <- as.call(c(
    list(quote(.get_confidence_set_impl)),
    stats::setNames(lapply(arg_names, as.name), arg_names)
  ))
  eval(impl_call)
}

# The confidence set itself, without the check above. lago_optimization()
# calls this, as validate_inputs() already checked its values.
.get_confidence_set_impl <- function(
    predictors_data,
    include_center_effects = FALSE,
    center_weights_for_outcome_goal = 1,
    include_time_effects = FALSE,
    time_effect_optimization_value = NULL,
    additional_covariates = NULL,
    intervention_components,
    include_interaction_terms = FALSE,
    main_components = NULL,
    outcome_data,
    fitted_model,
    link,
    outcome_goal,
    outcome_type,
    intervention_lower_bounds,
    intervention_upper_bounds,
    confidence_set_grid_step_size,
    center_characteristics = NULL,
    center_characteristics_optimization_values = 0,
    confidence_set_alpha = 0.05,
    cluster_id = NULL,
    cost_list_of_vectors,
    rec_int) {
  # the interval is built on the outcome scale of ONE of the links the package
  # implements, and both branches below assume it is one of those two: the
  # continuous branch applies expit() to anything that is not "identity", and
  # the binary branch applies it unconditionally. So any other link silently
  # produced a logit-scale interval regardless of what was asked for. This
  # function is exported and so reachable with any link at all, not only
  # through lago_optimization(), which is why the link is checked here as well
  # as in validate_inputs().
  if (!link %in% supported_outcome_links()) {
    lago_abort("link_unsupported",
      unsupported_link_message(link),
      argument = "link",
      fix = "Use one of the supported links, logit or identity."
    )
  }
  # and for the same reason the weights are checked here too, whenever they are
  # used at all. They average the per-center outcomes, so a negative one puts
  # the interval outside the range of the intervals it averages: a weight of
  # -8 beside 8.5 and 0.5 sums to 1, passed every check this function made, and
  # reported a CI_upper_bound of 1.014 for a BINARY outcome, i.e. a
  # "probability" above 1. lago_optimization() refuses that in
  # validate_inputs(), which this function does not go through, so the guard
  # would not otherwise cover a direct caller -- and the @param text saying the
  # weights must be non-negative and finite would be true of one entry point
  # and not the other. The same guard, so both name the same reason.
  #
  # The SUM is the other way to the same wrong number. Every weight
  # can be non-negative and finite while the vector is still not a set of
  # weights: the reported outcome is sum(weight_i * outcome_i), so it is a
  # weighted MEAN only when the weights sum to 1, and 16 weights of 12/16 scale
  # every reported outcome by 12 -- an interval of 1.406 to 2.147 for an outcome
  # that is a proportion. Refused rather than renormalised, unlike
  # validate_inputs(), which owns the weights and normalises them before any
  # consumer (align_center_weights_to_fit() renormalises when it drops a
  # center); this function is handed the weights an optimization has
  # already run with and reports the interval AT them, so rescaling them here
  # would report an interval for a different weighting than the point estimate
  # printed beside it. Both entry points refuse the same vectors in the same
  # words, which is the property that matters. See
  # refuse_non_unit_weight_sum().
  if (include_center_effects) {
    refuse_invalid_center_weights(center_weights_for_outcome_goal)
    refuse_non_unit_weight_sum(center_weights_for_outcome_goal)
  }
  # a direct caller's model may code a factor another way, which the blocks below misread
  refuse_non_treatment_coding(fitted_model, c(
    if (include_center_effects) "center",
    if (include_time_effects) "period",
    additional_covariates, center_characteristics
  ))
  # Create a list to store sequences for each component
  sequences <- list()
  # Generate sequences for each intervention component
  # each grid includes its upper bound, even when the step does not divide the
  # range, as the optimizer's grid does. The gap is measured against the step,
  # so the rule does not depend on the units of the component.
  for (i in seq_along(intervention_lower_bounds)) {
    grid <- seq(
      from = intervention_lower_bounds[i],
      to = intervention_upper_bounds[i],
      by = confidence_set_grid_step_size[i]
    )
    up <- intervention_upper_bounds[i]
    if (up - grid[length(grid)] > 1e-8 * confidence_set_grid_step_size[i]) grid <- c(grid, up)
    sequences[[i]] <- grid
  }
  # expand grid
  grid_x <- expand.grid(sequences)
  # the number of grid interventions, before the recommended intervention is
  # prepended. The confidence set and its size are reported over these
  # interventions only, so this is the denominator of the percentage.
  n_grid_rows <- nrow(grid_x)
  # add the rec_int values to the grid so that
  # the CI can be calculated for the recommended interventions.
  # rec_int is row 1 from here on, and the grid interventions are rows
  # 2 to n_rows. rec_int need not be one of the grid interventions.
  grid_x <- rbind(rec_int, grid_x)
  n_rows <- nrow(grid_x)

  # create a new grid based on the full grid if there are
  # interaction terms. The full grid should only include
  # main effects, and the new grid should account for
  # the interaction terms properly.
  if (include_interaction_terms) {
    colnames(grid_x) <- main_components

    new_grid <- data.frame(
      matrix(
        nrow = n_rows,
        ncol = length(intervention_components)
      )
    )
    colnames(new_grid) <- intervention_components

    # Fill in the new grid
    for (i in seq_along(intervention_components)) {
      # Split the component string by ":"
      components <- strsplit(
        gsub("`", "", intervention_components[i]), ":"
      )[[1]]

      if (length(components) == 1) {
        # Single component - just copy the column
        new_grid[, i] <- grid_x[, (components)]
      } else {
        # Multiple components - multiply the corresponding columns
        # Initialize with first component
        result <- grid_x[, (components[1])]
        # Multiply by remaining components
        for (j in 2:length(components)) {
          result <- result * grid_x[, (components[j])]
        }
        new_grid[, i] <- result
      }
    }
  } else {
    colnames(grid_x) <- intervention_components
    new_grid <- grid_x
  }

  # the coefficient names glm gave each term of the fitted model, so every
  # block below can be labelled with the coefficients it actually stands for.
  # glm expands a factor term into one dummy coefficient per non-reference
  # level and names the dummies after the levels, so a term's own name is in
  # general not one of its coefficient names: a column 'arm' with levels
  # post/pre is a coefficient named 'armpre'. NULL when the mapping cannot be
  # established, in which case every term is taken to carry a coefficient of
  # its own name, which is what the checks below then report as unmatched.
  coef_mapping <- term_coef_names(fitted_model)
  model_coef_names <- names(coef(fitted_model))
  # every COEFFICIENT name the assembly below can supply for itself, set aside
  # so the fallback in fixed_effect_coef_names() does not take a covariate
  # whose own name begins with "center" or "period" for a fixed-effect dummy.
  # Coefficient names and not column names: a factor covariate's coefficient is
  # named after its level, so center_grp on its own never held back
  # center_grpb. See claimed_coef_names().
  named_predictors <- claimed_coef_names(fitted_model, coef_mapping, c(
    "(Intercept)", intervention_components, additional_covariates,
    center_characteristics
  ))

  # the names the assembled columns of one block carry. A block whose width and
  # number of coefficient names disagree cannot be matched at all, so it is
  # named unmatchably and reported by the coefficient check below instead of
  # failing here.
  block_names <- function(coef_names, n_cols, label) {
    if (length(coef_names) == n_cols) {
      coef_names
    } else {
      paste0(label, seq_len(n_cols))
    }
  }

  # add center effects (if specified) to the data that
  # will be used for predictions
  if (include_center_effects) {
    n_centers <- length(center_weights_for_outcome_goal) - 1
    repeated_center_effects <- rep(
      center_weights_for_outcome_goal[-1],
      length.out = n_rows * n_centers
    )
    repeated_center_effects_mat <- matrix(
      repeated_center_effects,
      nrow = n_rows,
      ncol = n_centers,
      byrow = TRUE
    )
    # center_weights_for_outcome_goal is in center level order, so column i
    # above is the i-th non-reference center, which is the i-th center dummy.
    center_effect_names <- block_names(
      fixed_effect_coef_names(
        "center", coef_mapping, model_coef_names, named_predictors
      ),
      n_centers,
      "unmatched center effect "
    )
  }

  # add time effects (if specified) to the data that
  # will be used for predictions
  if (include_time_effects) {
    # one column per time dummy, in period level order
    time_effect_names <- fixed_effect_coef_names(
      "period", coef_mapping, model_coef_names, named_predictors
    )
    n_periods <- length(time_effect_names)
    if (n_periods == 0) {
      lago_abort("time_effect_missing", paste0(
        "'include_time_effects' is TRUE but no fixed time effect coefficient ",
        "could be identified in 'fitted_model'. The model must be fitted with ",
        "a 'period' term, as outcome_model_fitting() builds it, so the ",
        "confidence set can be computed at a single period."
      ),
        argument = "include_time_effects",
        fix = "Fit the model with a period term, or set include_time_effects to FALSE."
      )
    }
    # the confidence set is computed at ONE period, the same one the
    # recommended intervention and the reported estimated outcome are computed
    # at, so the interval and the point estimate refer to the same quantity.
    # It used to be hardcoded to the last period, so with any other requested
    # period the reported interval was the interval of a different period than
    # the reported point estimate, and could exclude it outright. The reference
    # period has no dummy of its own and is all-zero columns.
    indicators <- time_effect_indicator(
      fitted_model, time_effect_names, time_effect_optimization_value
    )
    repeated_time_effects <- rep(
      indicators,
      length.out = n_rows * n_periods
    )
    repeated_time_effects_mat <- matrix(
      repeated_time_effects,
      nrow = n_rows,
      ncol = n_periods,
      byrow = TRUE
    )
  }

  # add additional covariates (if specified) to the data that
  # will be used for predictions
  if (length(additional_covariates) > 0) {
    # the covariates are held at 0 for the prediction (see below). A numeric
    # covariate whose observed values never reach 0 is then predicted at a
    # value that does not occur in the data, so the reported outcome and
    # interval are an extrapolation. Warn about that, once, naming each such
    # covariate and its range. Diagnostic only: no assembled value is changed.
    # a covariate glm() could not estimate at all is left out of the
    # prediction, so it is not held at any value
    model_coef_values <- coef(fitted_model)
    names(model_coef_values) <- gsub("`", "", names(model_coef_values))
    estimated <- Filter(function(covariate) {
      covariate_coefs <- gsub("`", "", predictor_coef_names(covariate, coef_mapping))
      !all(is.na(model_coef_values[covariate_coefs]))
    }, additional_covariates)
    warn_covariates_held_off_support(estimated, predictors_data)
    # one column per coefficient a covariate expands into, not one column per
    # covariate: a factor or character covariate is one coefficient per
    # non-reference level, so it needs that many columns. Every column is 0,
    # which is the value a numeric covariate has always been held at and, for
    # a factor, is its reference level, so the same "held at 0" convention
    # carries over one level down without any choice of level being made here.
    additional_names <- unlist(
      lapply(additional_covariates, predictor_coef_names, coef_mapping),
      use.names = FALSE
    )
    n_additional <- length(additional_names)
    repeated_additional <- rep(
      0,
      length.out = n_rows * n_additional
    )
    repeated_additional_mat <- matrix(
      repeated_additional,
      nrow = n_rows,
      ncol = n_additional,
      byrow = TRUE
    )
  }

  # add center characteristics (if specified) to the data that
  # will be used for predictions
  if (length(center_characteristics) > 0) {
    n_center_cha <- length(center_characteristics_optimization_values)
    repeated_center_cha <- rep(
      center_characteristics_optimization_values,
      length.out = n_rows * n_center_cha
    )
    repeated_center_cha_mat <- matrix(
      repeated_center_cha,
      nrow = n_rows,
      ncol = n_center_cha,
      byrow = TRUE
    )
  }

  # assemble the new data for prediction. Each block is labelled with the
  # coefficient names its columns actually stand for, so the coefficients can
  # be matched to the columns by name below.
  components <- list()
  assembled_names <- character(0)
  if (include_center_effects) {
    components$center_effects <- repeated_center_effects_mat
    assembled_names <- c(assembled_names, center_effect_names)
  }
  if (include_time_effects) {
    components$time_effects <- repeated_time_effects_mat
    assembled_names <- c(assembled_names, time_effect_names)
  }
  components$new_grid <- new_grid
  assembled_names <- c(assembled_names, colnames(new_grid))
  if (length(additional_covariates) > 0) {
    # n_additional is length(additional_names), so the coefficient names the
    # covariates expand into already line up with the columns one for one
    components$additional <- repeated_additional_mat
    assembled_names <- c(assembled_names, additional_names)
  }
  if (length(center_characteristics) > 0) {
    # this block is as wide as center_characteristics_optimization_values,
    # which validate_inputs() requires to match center_characteristics in
    # length and order, so one value per characteristic. A characteristic that
    # is a factor with more than two levels expands to more coefficients than
    # that, and which of its dummies the single value belongs to is not
    # knowable, so the helper raises rather than guessing.
    center_cha_names <- center_characteristic_coef_names(
      center_characteristics, coef_mapping
    )
    components$center_cha <- repeated_center_cha_mat
    assembled_names <- c(assembled_names, block_names(
      center_cha_names,
      n_center_cha,
      "unmatched center characteristic "
    ))
  }
  new_data <- as.data.frame(do.call(cbind, components))
  new_data <- cbind(Intercept = 1, new_data)
  # "(Intercept)" is the name glm() gives the intercept coefficient
  colnames(new_data) <- c("(Intercept)", assembled_names)

  # pair the coefficients with the columns they belong to BY NAME. The columns
  # above are assembled in the order outcome_model_fitting() builds the model
  # formula in, so a model fitted with its terms in some other order has its
  # coefficients in that other order too, and pairing them by position would
  # silently multiply every column by the wrong coefficient. Reordering the
  # coefficients rather than the columns also keeps new_data lined up with the
  # var-cov matrix the continuous branch builds from predictors_data.
  # Backticks are stripped from both sides before matching, since an
  # interaction term is named `a:b` in the model formula and glm keeps the
  # backticks in the coefficient name, while a caller may pass it either way.
  model_coefs <- coef(fitted_model)
  coef_keys <- gsub("`", "", names(model_coefs))
  column_keys <- gsub("`", "", colnames(new_data))
  coef_positions <- match(column_keys, coef_keys)
  # the match has to be one to one in both directions. A coefficient with no
  # column would otherwise be dropped silently, and a duplicated name on
  # either side would make the pairing ambiguous.
  if (anyNA(coef_positions) ||
    length(coef_keys) != length(column_keys) ||
    anyDuplicated(coef_keys) > 0 || anyDuplicated(column_keys) > 0) {
    # only the causes that actually apply are listed, so the message always
    # names what went wrong instead of reporting empty lists for the causes
    # that did not. A duplicated name on either side is a cause of its own and
    # is reported as such, since it can be the sole trigger.
    reason <- function(label, x) {
      if (length(x) > 0) {
        paste0("  ", label, ": ", paste(x, collapse = ", "), "\n")
      } else {
        ""
      }
    }
    reasons <- paste0(
      reason(
        "coefficient(s) with no matching predictor",
        names(model_coefs)[!coef_keys %in% column_keys]
      ),
      reason(
        "predictor(s) with no matching coefficient",
        colnames(new_data)[!column_keys %in% coef_keys]
      ),
      reason(
        "coefficient(s) named more than once",
        unique(coef_keys[duplicated(coef_keys)])
      ),
      reason(
        "predictor(s) named more than once",
        unique(column_keys[duplicated(column_keys)])
      )
    )
    lago_abort("model_predictor_mismatch", paste0(
      "The coefficients of 'fitted_model' do not match the predictors the ",
      "confidence set is computed over.\n",
      "  ", length(model_coefs), " coefficient(s), ", ncol(new_data),
      " predictor(s)\n",
      reasons,
      "'fitted_model' must be fitted on exactly the intercept, the fixed ",
      "center and time effects, the intervention components, the additional ",
      "covariates and the center characteristics passed here. Its factor and ",
      "character terms may expand to several coefficients each. The order of ",
      "its terms does not matter."
    ),
      argument = "fitted_model",
      fix = "Fit the model on exactly the predictors passed here, as lago_optimization() does."
    )
  }
  model_coefs <- model_coefs[coef_positions]
  # an additional covariate glm() could not estimate (NA) adds nothing to the
  # fit, so its column is left out, as predict() leaves it out. Any other NA
  # coefficient is kept here and refused below, since it makes every interval NA.
  covariate_keys <- gsub("`", "", unlist(lapply(
    additional_covariates, predictor_coef_names, coef_mapping = coef_mapping
  )))
  aliased <- is.na(model_coefs) & column_keys %in% covariate_keys
  aliased_keys <- column_keys[aliased]
  if (any(aliased)) {
    new_data <- new_data[, !aliased, drop = FALSE]
    model_coefs <- model_coefs[!aliased]
    coef_positions <- coef_positions[!aliased]
    column_keys <- column_keys[!aliased]
  }
  # any other NA coefficient makes every interval NA, so it is refused
  if (anyNA(model_coefs)) {
    lago_abort("model_coef_na", paste0(
      "The coefficient(s) ", paste0("'", names(model_coefs)[is.na(model_coefs)], "'", collapse = ", "),
      " of 'fitted_model' could not be estimated by glm() (they are NA), so no ",
      "interval can be computed. They are usually collinear with other ",
      "predictors. Refit the model without the collinear term."
    ),
      argument = "fitted_model",
      fix = "Refit the model without the collinear term."
    )
  }

  # get critical value based on the given alpha value
  critical_value <- qnorm(1 - confidence_set_alpha / 2)

  # On the logit link the reported outcome of a weighted average center is the
  # weighted mean of each center's probability, see get_outcome(). That is not
  # expit() of the weighted mean linear predictor, so the interval is built for
  # the reported quantity itself. A single named center has weight 1 and keeps
  # the usual interval.
  averaged_centers <- link == "logit" && include_center_effects &&
    sum(center_weights_for_outcome_goal > 0) > 1
  center_columns <- if (averaged_centers) {
    match(center_effect_names, colnames(new_data))
  }

  if (outcome_type == "binary") {
    # vcov() is indexed by the same coefficient names, so reorder it the same
    # way the coefficients were
    model_vcov <- vcov(fitted_model)[
      coef_positions, coef_positions,
      drop = FALSE
    ]
    new_data <- as.matrix(new_data)
    # the linear predictor and its standard error, which are what the model is
    # fitted on whatever the link, and are mapped onto the outcome scale by the
    # link below. Computed once so the two link branches can differ ONLY in
    # that map, the way get_outcome() is written.
    linear_predictor <- new_data %*% model_coefs
    # the diagonal of X V X' without forming that n by n matrix
    se_linear_predictor <- sqrt(rowSums((new_data %*% model_vcov) * new_data))

    # link is either "logit" or "identity", the only links the outcome
    # machinery implements, see supported_outcome_links(). Both this and the
    # continuous branch below key on it, because the scale the interval belongs
    # on is a property of the LINK the model was fitted on and not of the
    # outcome's type. This branch used to apply expit() and the logit
    # delta-method factor unconditionally, keyed on outcome_type alone, so a
    # binomial fit with link = "identity" -- which lago_optimization() accepts
    # -- was reported on the logit scale: an interval of 0.636 to 0.655 where
    # the identity-scale interval is 1.040 to 1.072, not even containing the
    # point estimate the same run reported. The point estimate was always right,
    # since get_outcome() has keyed on the link all along; only the interval
    # was on the wrong scale.
    if (averaged_centers) {
      averaged <- weighted_center_probability(
        new_data, model_coefs, model_vcov, center_columns,
        center_weights_for_outcome_goal
      )
      pred_all <- averaged$estimate
      se_pred_all <- averaged$se
    } else if (link == "identity") {
      # the outcome IS the linear predictor, so the interval is already on the
      # outcome scale and the delta-method factor is the derivative of the
      # identity map, i.e. 1.
      pred_all <- linear_predictor
      se_pred_all <- se_linear_predictor
    } else {
      # the outcome is expit() of the linear predictor, and the delta method
      # carries the standard error across by the derivative of that map,
      # d expit(eta) / d eta = p * (1 - p).
      pred_all <- expit(linear_predictor)
      se_pred_all <- se_linear_predictor * pred_all * (1 - pred_all)
    }

    # lower and upper bounds of predictions
    lb_prob_all <- pred_all - critical_value * se_pred_all
    ub_prob_all <- pred_all + critical_value * se_pred_all
    # the shared code below turns these bounds into the confidence set and
    # its size, for both outcome types
    ci_prob_all <- cbind(lb_prob_all, ub_prob_all)
    # a binary outcome fitted on the logit link is reported as a probability, so
    # a REPORTED bound of -0.106 or 1.049 is not one and cannot be: the point
    # estimate is expit(eta) and is inside [0, 1] by construction, while
    # pred +- z*se is symmetric on the outcome scale and so is free to leave it.
    # A small noisy logit fit reported CI_lower_bound -0.106 and CI_upper_bound
    # 1.049 in the same returned set. Confining the bounds brings the interval
    # into agreement with the estimate it belongs to.
    #
    # NOT done on the identity link, where the same operation would do the
    # opposite. There the model is a linear probability model and the point
    # estimate is the linear predictor itself, which extrapolates outside [0, 1]
    # and is already reported that way: an estimated outcome of 1.0588 is
    # printed as it stands. Confining only the interval around it would report
    # an interval that excludes its own estimate, and where the whole interval
    # is above 1 a zero-width one. The estimate leaving the range is a defect in
    # its own right and is not this one, so this branch reports what it computed
    # and leaves that alone rather than papering over half of it.
    #
    # That estimate is no longer silent about it: lago_optimization() warns
    # when a binary outcome's estimate leaves [0, 1], naming the extrapolation
    # that causes it, and counts these bounds in what it says is affected. The
    # two decisions are the same statement from two sides -- neither alters a
    # number, and the user is told the report is not a probability -- so this
    # branch is unchanged by it. The warning triggers on the ESTIMATE and not on
    # a bound, precisely so that it does not re-open the choice made here.
    #
    # This is a CLAMP: the interval is still the delta-method interval, and
    # clamping only bounds what is reported of it. It is not a different
    # interval and does not have that interval's coverage; a bound sitting at
    # exactly 0 or 1 means the delta-method bound was outside the range and has
    # been truncated to it, not that the interval ends there.
    #
    # The alternative was to build the interval on the logit scale and map it
    # back through expit(), which cannot leave [0, 1] at all and is the textbook
    # fix. Rejected here: it is a different interval, so it would move EVERY
    # reported binary number, including every one that is already a probability
    # and already right, and the binary branch reports the delta-method interval
    # deliberately -- it is what glm()'s own binary machinery reports and what
    # this package has always reported. The comment on the continuous branch
    # below records that choice. Changing the interval is a larger decision than
    # this defect, which is that a number reported as a probability is not one;
    # the smaller change fixes exactly that and nothing else.
    #
    # Both bounds are clamped in ONE step so the pair cannot cross. Clamping
    # only the upper bound would turn [1.02, 1.30] into [1.02, 1], an inverted
    # interval, and findInterval() does not reject that, it silently reports
    # against a vector it was told is sorted. pmin/pmax preserve the matrix's
    # shape and leave an NA bound NA, so the complete.cases() filter below is
    # unaffected.
    #
    # Clamped SEPARATELY from the interval membership is decided on, which is
    # the unclamped one. findInterval() treats the interval as right-open, so
    # for an outcome goal of exactly 1 a bound clamped from 1.049 down to 1 puts
    # the goal at the closed end and the row falls out of the set: an
    # intervention whose delta-method interval covers the goal would stop
    # qualifying because of how its bound is REPORTED. Clamping is a statement
    # about the report, so it is applied to what is reported and to nothing
    # else.
    #
    # Gating on the link also removes the case of an interval lying WHOLLY
    # outside the range, which has no part inside it to report and which
    # clamping would report as the non-empty [1, 1]. On the logit link the
    # estimate is inside [0, 1], so an interval centred on it always has a part
    # inside too, and at most one of its bounds is ever confined.
    reported_ci_prob_all <- if (link == "logit") {
      pmin(pmax(ci_prob_all, 0), 1)
    } else {
      ci_prob_all
    }
  } else if (outcome_type == "continuous") {
    # link is either "logit" or "identity", the only links the outcome
    # machinery implements, see supported_outcome_links().
    # If link == "logit", use the logistic-like approach
    # If link == "identity", use linear approach.
    #
    # This branch was already keyed on the link, which is why only the binary
    # branch above needed correcting. The two are NOT merged into one, and the
    # difference is deliberate rather than drift: this branch builds its own
    # variance-covariance matrix from predictors_data -- sandwich-form,
    # optionally clustered on up to two dimensions -- because a continuous
    # outcome's clustering is not what glm()'s vcov() assumes, while the binary
    # branch takes vcov(fitted_model) directly. So the two differ in the
    # VARIANCE they use, and only agree on how a variance becomes an interval.
    # What they must not differ on is the SCALE, which is the link's business,
    # and that is now the same decision on both sides: transform the bounds for
    # "logit", leave them alone for "identity".
    #
    # The order of the two steps differs too, and both are correct. Here the
    # interval is built on the linear-predictor scale and its BOUNDS are
    # transformed, which cannot leave [0, 1] because expit() cannot. The binary
    # branch transforms the POINT and carries the standard error across by the
    # delta method, which is the interval glm()'s own binary machinery reports
    # and is what this package has always reported for a binary outcome.
    # Changing that would move every binary logit number, which is not what is
    # wrong with either branch.
    #
    # The weighted average center on the logit link is the exception. Its
    # interval is the delta method interval of the weighted mean probability,
    # built by weighted_center_probability() and confined to [0, 1].

    # define the function to manually calculate var-cov matrix
    get_vcov <- function(predictors_data,
                         model,
                         outcome_data,
                         cluster_ids = NULL,
                         link) {
      # First prepare the full design matrix
      # (including fixed effects dummies if any)
      prepare_design_matrix <- function(data) {
        # Start with intercept column
        X <- matrix(1, nrow = nrow(data), ncol = 1)
        colnames(X) <- "(Intercept)"

        # For each column in predictors_data
        for (col in names(data)) {
          if (is.factor(data[[col]]) || is.character(data[[col]])) {
            # Create dummies for categorical variables, using the same
            # reference level and the same dummy order glm() uses, so this
            # matrix's columns pair with the model's coefficients. glm() drops
            # the FIRST LEVEL, not the first value it happens to meet, and
            # numbers the rest in level order, so unique() is wrong on both
            # counts: it can pick a different reference level and order the
            # dummies by first appearance. That made the variance estimate
            # depend on the row order of the input data.
            levels <- model_factor_levels(data[[col]])
            for (lev in levels[-1]) {
              dummy <- as.numeric(data[[col]] == lev)
              X <- cbind(X, dummy)
              colnames(X)[ncol(X)] <- paste0(col, lev)
            }
          } else if (is.logical(data[[col]])) {
            # glm() treats a logical column as a two-level factor whose only
            # dummy is TRUE, and names the coefficient accordingly
            X <- cbind(X, as.numeric(data[[col]]))
            colnames(X)[ncol(X)] <- paste0(col, "TRUE")
          } else {
            # Numeric columns added as is
            X <- cbind(X, data[[col]])
            colnames(X)[ncol(X)] <- col
          }
        }
        return(X)
      }

      # logistic link single cluster vcov helper function
      get_single_cluster_vcov <- function(X,
                                          cluster_id,
                                          n_params,
                                          fitted_values,
                                          outcome) {
        clusters <- unique(cluster_id)
        n_clusters <- length(clusters)

        # 0-based cluster index in unique()/first-appearance order, so the C++
        # kernel sums clusters in exactly the order the old R loop did. Within a
        # cluster it visits observations in increasing index order, matching
        # which(cluster_id == c), so the floating-point accumulation order is
        # preserved and the result is numerically identical to the R original.
        cluster_index <- match(cluster_id, clusters) - 1L

        # The compiled kernel does ONLY the per-observation accumulation into the
        # bread matrix J = sum_c (sum_i ddb_i ddb_i^T)/n_clusters and the meat
        # matrix V = sum_c (s_c s_c^T)/n_clusters. solve() and the final
        # bread %*% V %*% t(bread) stay in R, so the inversion is byte-for-byte
        # identical and a singular J still errors here exactly as before (no
        # silent regularization).
        acc <- sandwich_cluster_logit_accumulate(
          X, cluster_index, n_clusters, fitted_values, outcome,
          prior_weights = if (unit_weights) NULL else prior_weights
        )

        bread <- solve(acc$J)
        return(bread %*% acc$V %*% t(bread) / n_clusters)
      }

      # Identity link single cluster vcov helper function
      get_single_cluster_vcov_identity <- function(X,
                                                   cluster_id,
                                                   outcome,
                                                   fitted_values) {
        if (identity_unit_weights) {
          residuals <- outcome - fitted_values
          bread <- xtx_inverse(X)
        } else {
          positive <- identity_weights > 0
          X_positive <- X[positive, , drop = FALSE]
          residuals <- numeric(nrow(X))
          residuals[positive] <- identity_weights[positive] *
            (outcome[positive] - fitted_values[positive])
          bread <- xtx_inverse(X_positive, identity_weights[positive])
        }

        # Initialize cluster sum
        n_params <- ncol(X)
        cluster_sum <- matrix(0, nrow = n_params, ncol = n_params)

        clusters <- unique(cluster_id)

        for (c in clusters) {
          cluster_idx <- which(cluster_id == c)
          if (!identity_unit_weights) cluster_idx <- cluster_idx[identity_weights[cluster_idx] > 0]
          X_c <- X[cluster_idx, , drop = FALSE]
          e_c <- residuals[cluster_idx]

          # Cluster score S_c = X_c'e_c
          cluster_score <- t(X_c) %*% e_c

          # Add S_c S_c' to cluster_sum
          cluster_sum <- cluster_sum + (cluster_score %*% t(cluster_score))
        }
        return(bread %*% cluster_sum %*% bread)
      }

      X <- prepare_design_matrix(predictors_data)
      X <- X[, !gsub("`", "", colnames(X)) %in% aliased_keys, drop = FALSE]
      n <- nrow(X)
      n_params <- ncol(X)
      fitted_values <- model$fitted.values
      # the rows must be the fitted ones (glm() drops a row with a missing value)
      if (n != length(fitted_values) || NROW(outcome_data) != length(fitted_values)) {
        lago_abort("fitted_rows_mismatch", paste0(
          "predictors_data and outcome_data must hold the ", length(fitted_values),
          " rows the model was fitted on, but they have ", n, " and ",
          NROW(outcome_data), " rows. Drop the rows listed in ",
          "stats::na.action(fitted_model) first."
        ),
          argument = "predictors_data",
          fix = "Pass only the rows the model was fitted on."
        )
      }

      # An NA cluster id has no defined cluster to fold its rows into, so it is
      # refused here rather than silently mishandled. The logit path builds
      # cluster_index <- match(cluster_id, unique(cluster_id)) - 1L, and
      # unique() makes NA its OWN level, so an NA-cluster row would be folded
      # into a real cluster of the compiled kernel (a wrong number), whereas the
      # old which(cluster_id == c) loop dropped those rows, itself ill-defined.
      # In the two-way case the intersection is built by paste(cluster_id1,
      # cluster_id2), and paste(NA, x) yields the STRING "NA_x", not NA, so a
      # check made after the paste would not see the missingness at all. The
      # ORIGINAL cluster vectors are therefore checked here, before any match()
      # or paste(), and for both links -- this is the single point both the
      # one-way and the two-way paths pass through. The non-clustered path has
      # no cluster_id and is not reached (cluster_ids is NULL there).
      # an empty list holds no clustering vector, so it is no clustering
      if (is.list(cluster_ids) && length(cluster_ids) == 0) cluster_ids <- NULL
      if (!is.null(cluster_ids)) {
        # one clustering vector may be given on its own, and at most two are
        # supported
        if (!is.list(cluster_ids)) cluster_ids <- list(cluster_ids)
        if (length(cluster_ids) > 2) {
          lago_abort("cluster_id_too_many", paste0(
            "cluster_id can hold at most two clustering vectors, but it has ",
            length(cluster_ids), "."
          ),
            argument = "cluster_id",
            fix = "Give cluster_id at most two clustering vectors."
          )
        }
        cluster_vectors <- cluster_ids
        for (cid in cluster_vectors) {
          if (anyNA(cid)) {
            lago_abort("cluster_id_missing", paste0(
              "cluster_id contains NA. Every observation must belong to a ",
              "known cluster for the clustered variance, since a missing ",
              "cluster id has no cluster to fold its rows into. Drop the rows ",
              "with a missing cluster id, or assign them a cluster, before ",
              "computing the confidence set."
            ),
              argument = "cluster_id",
              fix = "Drop the rows with a missing cluster id, or give them a cluster."
            )
          }
          if (length(cid) != length(fitted_values)) {
            lago_abort("cluster_id_length", paste0(
              "cluster_id must have one entry per fitted row (", length(fitted_values),
              "), but has ", length(cid), ". Drop the rows listed in ",
              "stats::na.action(fitted_model) first."
            ),
              argument = "cluster_id",
              fix = "Give cluster_id one entry per row the model was fitted on."
            )
          }
        }
      }

      prior_weights <- model$prior.weights
      if (is.null(prior_weights)) prior_weights <- rep(1, n)
      if (!is.numeric(prior_weights) || is.complex(prior_weights) ||
        !is.null(dim(prior_weights)) || length(prior_weights) != n ||
        any(!is.finite(prior_weights)) || any(prior_weights < 0)) {
        lago_abort("model_weights_invalid", paste0(
          "fitted_model$prior.weights must be a finite nonnegative numeric ",
          "vector with one entry per fitted row."
        ),
          argument = "fitted_model",
          fix = "Fit the model with finite weights of 0 or more, one per row."
        )
      }
      unit_weights <- all(prior_weights == 1)
      # On the identity link a family other than gaussian weights each row by
      # its variance function, and the unclustered path uses glm()'s own model
      # based variance for it. The IRLS working weights model$weights are the
      # prior weight over that variance, so the clustered bread and score use
      # them, and the clustered variance is the sandwich form of the same fit.
      # For a gaussian family they equal the prior weights.
      identity_weights <- prior_weights
      if (link == "identity" && !identical(model$family$family, "gaussian")) {
        identity_weights <- model$weights
        if (!is.numeric(identity_weights) || length(identity_weights) != n ||
          any(!is.finite(identity_weights)) || any(identity_weights < 0)) {
          lago_abort("model_weights_invalid", paste0(
            "fitted_model$weights, the working weights of the fit, must be a ",
            "finite nonnegative numeric vector with one entry per fitted row."
          ),
            argument = "fitted_model",
            fix = "Fit the model with finite weights of 0 or more, one per row."
          )
        }
      }
      identity_unit_weights <- all(identity_weights == 1)

      # The variance is computed on a centered and scaled copy of X and turned
      # back at the end. A component far from 0, such as values near 100000,
      # otherwise loses the precision of the variance to cancellation, in the
      # clustered and logit forms as in the identity one.
      # (continuous_vcov() does it itself for the unclustered form)
      design_names <- colnames(X)
      conditioned <- if (is.null(cluster_ids)) {
        list(Z = X, M = diag(ncol(X)))
      } else {
        conditioned_design(X, prior_weights)
      }
      X <- conditioned$Z

      if (is.null(cluster_ids)) {
        # Non-clustered case, shared with the coefficient table
        vcov_matrix <- continuous_vcov(X, model, outcome_data, link)
      } else if (length(cluster_ids) == 1) {
        # Single clustering
        cluster_id <- if (is.list(cluster_ids)) cluster_ids[[1]] else cluster_ids

        if (link == "identity") {
          vcov_matrix <- get_single_cluster_vcov_identity(
            X,
            cluster_id,
            outcome_data,
            fitted_values
          )
        } else {
          vcov_matrix <- get_single_cluster_vcov(
            X,
            cluster_id,
            n_params,
            fitted_values,
            outcome_data
          )
        }
      } else if (length(cluster_ids) == 2) {
        # Two-way clustering
        cluster_id1 <- cluster_ids[[1]]
        cluster_id2 <- cluster_ids[[2]]
        # The intersection cell of each row, from the index of its cluster in
        # each dimension. Pasting the labels would merge cells whose labels
        # paste alike, such as "A_1" with "x" and "A" with "1_x".
        index1 <- match(cluster_id1, unique(cluster_id1))
        index2 <- match(cluster_id2, unique(cluster_id2))
        intersection_id <- (index1 - 1) * length(unique(cluster_id2)) + index2

        if (link == "identity") {
          vcov1 <- get_single_cluster_vcov_identity(
            X,
            cluster_id1,
            outcome_data,
            fitted_values
          )
          vcov2 <- get_single_cluster_vcov_identity(
            X,
            cluster_id2,
            outcome_data,
            fitted_values
          )
          vcov12 <- get_single_cluster_vcov_identity(
            X,
            intersection_id,
            outcome_data,
            fitted_values
          )
        } else {
          vcov1 <- get_single_cluster_vcov(
            X,
            cluster_id1,
            n_params,
            fitted_values,
            outcome_data
          )
          vcov2 <- get_single_cluster_vcov(
            X,
            cluster_id2,
            n_params,
            fitted_values,
            outcome_data
          )
          vcov12 <- get_single_cluster_vcov(
            X,
            intersection_id,
            n_params,
            fitted_values,
            outcome_data
          )
        }

        # Cameron-Gelbach-Miller (2011) two-way clustering
        vcov_matrix <- vcov1 + vcov2 - vcov12
      }

      # Whether a two-way variance is positive semidefinite is read on the
      # centered and scaled design, where its eigenvalues are on one scale.
      # The answer is the same in the original units, as M is invertible.
      clip <- length(cluster_ids) == 2 && !is_psd(vcov_matrix)
      vcov_matrix <- conditioned$M %*% vcov_matrix %*% t(conditioned$M)
      if (clip) vcov_matrix <- clip_two_way_vcov(vcov_matrix)
      rownames(vcov_matrix) <- design_names
      colnames(vcov_matrix) <- design_names
      return(vcov_matrix)
    }

    # calculate the var-cov matrix
    vcov_matrix <- get_vcov(
      predictors_data,
      fitted_model,
      outcome_data,
      cluster_id,
      link = link
    )

    # vcov_matrix is not built from the fitted model but from predictors_data,
    # so its rows and columns are in the column order of predictors_data, which
    # a caller need not supply in the assembly order. Pair them with the
    # assembled columns BY NAME, the same way the coefficients are, rather than
    # trusting the two orders to agree: a mismatch would multiply every column
    # by another column's variance and there would be nothing to show it.
    vcov_keys <- gsub("`", "", colnames(vcov_matrix))
    vcov_positions <- match(column_keys, vcov_keys)
    # The pairing must be one to one in BOTH directions. Matching only the
    # assembled columns would let an EXTRA column of predictors_data through:
    # it widens the matrix built from them, the extra row and column are
    # dropped by the subset below, and every remaining variance is silently
    # taken from the wrong fit.
    extra_vcov_keys <- setdiff(vcov_keys, column_keys)
    if (anyNA(vcov_positions) || anyDuplicated(vcov_keys) > 0 ||
      length(extra_vcov_keys) > 0) {
      lago_abort("predictors_data_columns", paste0(
        "The columns of 'predictors_data' do not match the predictors the ",
        "confidence set is computed over, so the variance-covariance matrix ",
        "built from them cannot be paired with them.\n",
        "  predictor(s) with no matching column of 'predictors_data': ",
        paste(
          if (anyNA(vcov_positions)) {
            colnames(new_data)[is.na(vcov_positions)]
          } else {
            "none"
          },
          collapse = ", "
        ), "\n",
        "  column(s) of 'predictors_data' matching no predictor: ",
        paste(
          if (length(extra_vcov_keys) > 0) extra_vcov_keys else "none",
          collapse = ", "
        ), "\n",
        "'predictors_data' must hold exactly the columns the model was ",
        "fitted on, i.e. 'center' and 'period' where the fixed effects are ",
        "included, the intervention components, the additional covariates and ",
        "the center characteristics. Their order does not matter."
      ),
        argument = "predictors_data",
        fix = "Give predictors_data exactly the columns the model was fitted on."
      )
    }
    vcov_matrix <- vcov_matrix[vcov_positions, vcov_positions, drop = FALSE]

    # get predicted values
    new_data <- as.matrix(new_data)
    pred_all <- (new_data %*% as.matrix(model_coefs))

    # Calculate standard errors for all rows
    std_er_all <- suppressWarnings({
      sqrt(rowSums((new_data %*% vcov_matrix) * new_data))
    })
    averaged <- if (averaged_centers) {
      weighted_center_probability(
        new_data, as.matrix(model_coefs), vcov_matrix, center_columns,
        center_weights_for_outcome_goal
      )
    }
    # warn about the standard errors the interval actually uses
    if (any(is.nan(if (averaged_centers) averaged$se else std_er_all))) {
      warning(paste0(
        "Warning: High uncertainty for the confidence set,",
        " please consider checking for multicollinearity or",
        " dropping predictors."
      ))
    }

    # Calculate lower and upper bounds for predicted values
    lb_prob_all <- pred_all - critical_value * std_er_all
    ub_prob_all <- pred_all + critical_value * std_er_all

    if (averaged_centers) {
      # the delta method interval of the weighted mean probability, confined
      # to [0, 1] in what is reported as the binary branch does
      ci_prob_all <- cbind(
        averaged$estimate - critical_value * averaged$se,
        averaged$estimate + critical_value * averaged$se
      )
    } else if (link == "identity") {
      # For identity link, predictions are on the correct scale already.
      #
      # NOT clamped to [0, 1], unlike the binary branch above, because for a
      # continuous outcome there is no range to clamp to. The outcome is a mean
      # on whatever scale the caller's data is on, and nothing here knows what
      # that scale is: "continuous" with a proportion in [0, 1] is supported and
      # is what BB_proportions is, but so is a count, a duration or a
      # difference, and the goal is only numeric. So an out-of-[0, 1] bound
      # here is not knowably wrong -- for BB_proportions it would be, and for a
      # blood pressure it plainly would not -- and clamping on the chance the
      # outcome happens to be a proportion would corrupt every other continuous
      # outcome. The binary branch can clamp precisely because "binary" fixes
      # the range.
      ci_prob_all <- cbind(lb_prob_all, ub_prob_all)
    } else {
      # For "logit" (or other logistic-like) link, apply expit.
      # This one is already confined to [0, 1] without any clamp, since it
      # transforms the BOUNDS and expit() maps onto (0, 1). That is the same
      # property the note above describes, arrived at by construction.
      ci_prob_all <- expit(cbind(lb_prob_all, ub_prob_all))
    }
    # a continuous outcome has no range to confine a bound to, so what is
    # reported is what was computed. See the note above. The averaged logit
    # interval is of a probability, so it is confined like the binary one.
    reported_ci_prob_all <- if (averaged_centers) {
      pmin(pmax(ci_prob_all, 0), 1)
    } else {
      ci_prob_all
    }
  } else {
    # ci_prob_all is assigned in the two branches above and read by the shared
    # code below, so an unrecognised outcome type would reach that code with it
    # undefined and fail on "object 'ci_prob_all' not found" instead of saying
    # what is wrong. lago_optimization() validates outcome_type, so this is
    # reachable only through a direct call. reported_ci_prob_all is defaulted
    # below for the same reason: only the binary branch narrows what it reports.
    lago_abort("outcome_type_invalid", paste0(
      "'outcome_type' must be either \"binary\" or \"continuous\", not \"",
      outcome_type, "\"."
    ),
      argument = "outcome_type",
      fix = "Set outcome_type to binary or continuous."
    )
  }

  # rows whose interval could not be computed (an NA bound) cannot be tested
  # against the outcome goal, so they are dropped. Rows are identified by their
  # position in grid_x throughout, so keep the original row numbers rather than
  # renumbering the kept rows: ci_prob_all keeps its full length and only the
  # dropped rows are marked as not covering the goal.
  valid_rows <- complete.cases(ci_prob_all) # Identify rows without NA values

  # rows whose interval covers the outcome goal, i.e. lower <= goal <= upper.
  # findInterval() returns 1 exactly for that case. Indices are grid_x row
  # numbers, so row 1 is rec_int and rows 2+ are the grid interventions.
  covers_goal <- logical(n_rows)
  covers_goal[valid_rows] <- apply(
    ci_prob_all[valid_rows, , drop = FALSE],
    1,
    function(y) findInterval(x = outcome_goal, vec = y)
  ) == 1

  # the confidence interval at the recommended intervention, reported whether
  # or not it covers the outcome goal, so callers do not have to look for
  # rec_int inside the confidence set. NULL when it could not be computed.
  rec_int_ci <- if (valid_rows[1]) {
    c(
      lower = round_interval_bound(unname(reported_ci_prob_all[1, 1])),
      upper = round_interval_bound(unname(reported_ci_prob_all[1, 2]))
    )
  } else {
    NULL
  }

  # the confidence set is the set of GRID interventions whose interval covers
  # the outcome goal. Row 1 (rec_int) is excluded: it is reported through
  # rec_int_ci, and it is not necessarily a grid intervention.
  cs_row_indices <- which(covers_goal[-1]) + 1

  # the size of the confidence set as a fraction of the grid. Both the
  # numerator and the denominator count grid interventions only.
  confidence_set_size_percentage <- length(cs_row_indices) / n_grid_rows

  # no grid intervention's confidence interval covers the outcome goal, so
  # there is no confidence set to report. rec_int_ci is still returned, since
  # it does not depend on the confidence set being non-empty.
  if (length(cs_row_indices) == 0) {
    return(list(
      confidence_set_size_percentage = confidence_set_size_percentage,
      rec_int_ci = rec_int_ci,
      cs = NULL
    ))
  }

  cs <- grid_x[cs_row_indices, c(
    if (include_interaction_terms) {
      main_components
    } else {
      intervention_components
    }
  ), drop = FALSE]

  create_cost_function <- function(coeffs) {
    function(x) {
      sum(sapply(seq_along(coeffs), function(i) coeffs[i] * x^(i - 1)))
    }
  }
  cost_functions <- lapply(cost_list_of_vectors, create_cost_function)
  row_costs <- data.frame(
    row.names = rownames(cs),
    total_cost = apply(cs, 1, function(row) {
      sum(mapply(
        function(cost_fn, value) cost_fn(value),
        cost_functions,
        row
      ))
    })
  )

  if (length(center_characteristics) > 0) {
    # one column per center characteristic, each holding that
    # characteristic's own optimization value down every row: the confidence
    # set is computed for a single center, so every row of it shares the same
    # characteristic values. cbind()ing the value vector itself added ONE
    # recycled column rather than one per characteristic, which errored on the
    # name assignment below, or, when nrow(cs) was a multiple of the number of
    # characteristics, silently produced a single column cycling through the
    # values down the rows. validate_inputs() requires one value per
    # characteristic, in the same order, so the two line up here.
    original_cs_name <- names(cs)
    cs <- cbind(cs, matrix(
      rep(center_characteristics_optimization_values, each = nrow(cs)),
      nrow = nrow(cs)
    ))
    names(cs) <- c(original_cs_name, center_characteristics)
  }

  # cs_row_indices are grid_x row numbers, and ci_prob_all is indexed by the
  # same row numbers, so the bounds line up with the cs rows they belong to.
  cs_output_names <- names(cs)
  ci_lower_bound <- round_interval_bound(reported_ci_prob_all[cs_row_indices, 1])
  ci_upper_bound <- round_interval_bound(reported_ci_prob_all[cs_row_indices, 2])

  cs <- cbind(
    cs,
    ci_lower_bound,
    ci_upper_bound
  )
  # 2 decimals, or 6 significant digits when that keeps more, so a cost in
  # small units keeps its precision
  cost <- row_costs$total_cost
  row_costs$total_cost <- ifelse(abs(cost) >= 1e4, round(cost, 2), signif(cost, 6))
  cs <- cbind(
    cs,
    row_costs
  )
  names(cs) <- c(
    cs_output_names,
    "CI_lower_bound",
    "CI_upper_bound",
    "cost"
  )

  return(list(
    confidence_set_size_percentage = confidence_set_size_percentage,
    rec_int_ci = rec_int_ci,
    cs = cs
  ))
}

# Whether a symmetric variance matrix is positive semidefinite, up to round
# off: no eigenvalue below -1e-12 times the largest in absolute value.
is_psd <- function(v) {
  values <- eigen((v + t(v)) / 2, symmetric = TRUE, only.values = TRUE)$values
  min(values) >= -1e-12 * max(abs(values))
}

# The two-way clustered variance V1 + V2 - V12 need not be positive
# semidefinite, and then a standard error can be the square root of a negative
# number. As Cameron, Gelbach and Miller (2011) suggest, its negative
# eigenvalues are set to 0, in the units of the coefficients, with a warning.
clip_two_way_vcov <- function(v) {
  warning(paste0(
    "The two-way clustered variance is not positive semidefinite, so its ",
    "negative eigenvalues were set to 0 (Cameron, Gelbach and Miller, 2011). ",
    "This can happen with few clusters in a dimension. The confidence set ",
    "uses the corrected variance."
  ), call. = FALSE)
  e <- eigen((v + t(v)) / 2, symmetric = TRUE)
  out <- e$vectors %*% (pmax(e$values, 0) * t(e$vectors))
  dimnames(out) <- dimnames(v)
  out
}

# An interval bound to 3 decimals, or to 4 significant digits when it is below
# 0.1, so a rare outcome or one in small units keeps its digits. It rounds
# with the rule the printed estimate uses, .lago_fmt_interval(), so an
# estimate never prints outside a zero width interval.
round_interval_bound <- function(x) {
  .lago_fmt_interval(x)
}

# the coefficient names glm() gave each term of a fitted model, as a list whose
# names are the term labels of the model formula and whose elements are the
# coefficient names that term expands into. A term's own name is in general
# NOT one of its coefficient names: glm expands a factor term into one dummy
# per non-reference level and names each dummy after its level, so a column
# 'arm' with levels post/pre becomes a coefficient named 'armpre'.
# The mapping is read off the model matrix's "assign" attribute, which records
# the term each of its columns came from and is what R itself pairs
# coefficients with terms by. No name prefixes are compared, so a covariate
# whose name is a prefix of another term's name, e.g. dose beside dose2, can
# never be resolved to the other term's coefficients.
# Returns NULL when the mapping cannot be rebuilt or does not account for
# every coefficient, e.g. the data the model was fitted on is gone. A partial
# mapping is discarded rather than used to label some blocks and not others.
term_coef_names <- function(model) {
  mapping <- tryCatch(
    {
      design <- model.matrix(model)
      term_labels <- attr(terms(model), "term.labels")
      assign_idx <- attr(design, "assign")
      if (is.null(assign_idx) || length(term_labels) == 0) {
        NULL
      } else {
        setNames(
          lapply(
            seq_along(term_labels),
            function(i) colnames(design)[assign_idx == i]
          ),
          gsub("`", "", term_labels)
        )
      }
    },
    error = function(e) NULL
  )
  if (!is.null(mapping)) {
    covered <- c("(Intercept)", unlist(mapping, use.names = FALSE))
    if (!all(names(coef(model)) %in% covered)) {
      mapping <- NULL
    }
  }
  mapping
}

# the coefficient names one named predictor column stands for in the fitted
# model. Looked up in the term-to-coefficient mapping, which is exact. A
# predictor the mapping does not know, including the case of no mapping at
# all, is taken to carry a single coefficient of its own name, so it is
# reported as unmatched by the check in get_confidence_set() rather than
# paired with a coefficient that merely looks like it.
predictor_coef_names <- function(predictor, coef_mapping) {
  matched <- coef_mapping[[gsub("`", "", predictor)]]
  if (length(matched) == 0) predictor else matched
}

# the coefficient names of the fixed center or time effects, whose term is
# "center" or "period": outcome_model_fitting() always puts them in the model
# formula under those names, so the mapping names their dummies exactly.
# The fallback for a model whose mapping could not be rebuilt is the prefix
# search this used to do, restricted to the coefficients no other block can
# claim so that a covariate named like center_size or period_flag is not
# taken for a dummy.
#
# named_predictors is the COEFFICIENT names the callers claim, not the column
# names, which is what claimed_coef_names() builds for them. Excluding by
# column name only excluded a numeric predictor, whose single coefficient is
# named after the column; a factor or character predictor is one coefficient
# per non-reference level, named after the LEVEL, so center_grp in the list
# never excluded its coefficient center_grpb and the anchored search below
# claimed it as a center dummy.
fixed_effect_coef_names <- function(term,
                                    coef_mapping,
                                    model_coef_names,
                                    named_predictors) {
  mapped <- coef_mapping[[term]]
  if (length(mapped) > 0) {
    return(mapped)
  }
  unclaimed <- model_coef_names[
    !gsub("`", "", model_coef_names) %in% named_predictors
  ]
  grep(paste0("^", term), unclaimed, value = TRUE, ignore.case = TRUE)
}

# every coefficient name the caller's own named predictors account for, which
# is what fixed_effect_coef_names() must not claim as a fixed center or time
# effect. Both callers hold the same thing back: the intercept, the
# intervention components, the additional covariates and the center
# characteristics.
#
# A predictor's coefficient names are NOT in general its column name. A column
# the model contrast-codes carries one coefficient per contrast column, named
# after that contrast column and not after the term, so a column center_grp
# with levels a/b is a coefficient named center_grpb. Passing the column names
# alone therefore held back nothing for such a column, and its coefficient was
# claimed as a center dummy: all_center_lvl_effects came back one entry too
# long, the weights recycled against it, and the reported outcome was wrong by
# 5% with no indication. That is #68's defect on a factor covariate, and it is
# the reason this expansion exists rather than the raw names being passed.
#
# The expansion is done in two ways because the two apply in disjoint cases.
# predictor_coef_names() is exact and is used whenever the term mapping is
# available. It cannot help when the mapping is NULL, since it then returns the
# column name unchanged -- and NULL is exactly when fixed_effect_coef_names()
# consults this list at all. So for that case the coding the model was fitted
# under is used instead, via contrast_coef_names() below, which reads it off
# model$contrasts and model$xlevels. Both survive a fit made with
# model = FALSE whose data= name has since left scope, which is one way a
# mapping goes missing: model = FALSE alone leaves the mapping intact, since
# model.matrix() re-derives the frame from the data that is still reachable.
#
# Both expansions are unioned with the raw column names rather than replacing
# them: a numeric column IS its own coefficient name, so it is not
# contrast-coded and has no $contrasts entry to expand.
claimed_coef_names <- function(model, coef_mapping, named_predictors,
                               fixed_effect_terms = c("center", "period")) {
  columns <- gsub("`", "", named_predictors)
  # A column named exactly like a fixed-effect term is dropped rather than
  # resolved. Its dummies would be named paste0("center", level), which is how
  # the real center dummies are named, so nothing distinguishes them once the
  # term mapping is gone: holding them back would take every genuine dummy with
  # them and leave the fixed effects empty, which is worse than the
  # over-claiming this list prevents. Leaving such a column out means the search
  # below over-claims by exactly its coefficients, which the caller's
  # coefficient count check then refuses, so the collision is reported instead
  # of silently resolved either way.
  columns <- setdiff(columns, fixed_effect_terms)
  contrast_names <- unlist(
    lapply(columns, contrast_coef_names, model),
    use.names = FALSE
  )
  mapped_names <- unlist(
    lapply(columns, predictor_coef_names, coef_mapping),
    use.names = FALSE
  )
  unique(c(columns, contrast_names, mapped_names))
}

# the coefficient names one column of the fitted model was contrast-coded into,
# derived from the coding the model itself records rather than from a naming
# convention. Empty for a column the model did not contrast-code at all, e.g. a
# numeric one, whose single coefficient is its own column name.
#
# The names are not reconstructed from the levels. glm() names a dummy
# paste0(column, level) only under contr.treatment, and three supported column
# types are coded some other way:
#   - an ordered factor defaults to contr.poly, giving center_ord.L and
#     center_ord.Q rather than one dummy per level;
#   - a logical column is contrast-coded as a two-level factor FALSE/TRUE
#     (center_flagTRUE) but gets NO $xlevels entry, so a levels-driven
#     expansion saw fewer than two levels and held nothing back at all;
#   - a caller may set any coding through options(contrasts=) or the per-column
#     contrasts= argument of glm(), and contr.sum, contr.helmert and an unnamed
#     contrast matrix all name their dummies by POSITION: center_grp1,
#     center_grp2.
# Each of those was a name the model has and this function did not report, so
# the anchored search in fixed_effect_coef_names() claimed it as a center or
# period dummy: the #68 recycling shape, silently wrong by 10.5% on the
# ordered case.
#
# model$contrasts is the slot R records the coding in. It names every
# contrast-coded column, logicals included, and holds either the name of the
# contrast function or the contrast matrix itself. stats::contrasts() resolves
# either to the matrix, and its colnames() are the suffixes glm() appends --
# NULL colnames meaning the columns are numbered from 1, which is what
# model.matrix() does with them. The factor is rebuilt from the model's own
# levels with the recorded coding attached, so the answer depends on the fit
# and not on the caller's current options(contrasts=). The levels have to be
# carried over rather than left to factor(), which would sort them: under the
# default coding the suffixes ARE the levels, so a re-sorted rebuild names a
# dummy the model does not have.
#
# What this cannot do is tell whose coefficient a name belongs to. It appends a
# suffix to a column name, and the resulting string can be spelled the same as
# a coefficient of another term: a column "cent" with a level "erKakiri HC III"
# gives "centerKakiri HC III", the name of a real center dummy, and on the
# fallback that dummy is then held back from the center effects. The case that
# is actually reachable, a column named exactly like a fixed-effect term, is
# handled by claimed_coef_names() above. The rest is the residual ambiguity of
# looking coefficients up by name at all, which is why this path exists only
# for models whose own term mapping is gone.
contrast_coef_names <- function(column, model) {
  contrast <- model$contrasts[[column]]
  if (is.null(contrast)) {
    return(character(0))
  }
  # a logical column is coded as the two-level factor factor(x, c(FALSE, TRUE))
  # and so has no $xlevels entry of its own to read
  levels <- model$xlevels[[column]]
  if (is.null(levels)) {
    levels <- c("FALSE", "TRUE")
  }
  matrix <- tryCatch(
    {
      rebuilt <- factor(levels, levels = levels)
      attr(rebuilt, "contrasts") <- contrast
      stats::contrasts(rebuilt)
    },
    error = function(e) NULL
  )
  if (!is.matrix(matrix) || ncol(matrix) == 0) {
    return(character(0))
  }
  suffixes <- colnames(matrix)
  if (is.null(suffixes)) {
    suffixes <- as.character(seq_len(ncol(matrix)))
  }
  paste0(column, suffixes)
}

# Refuse a fitted model with a categorical predictor that is not treatment
# coded with the first level as the reference and each coefficient named after
# its level. The center and period blocks,
# the held at 0 covariates, the center characteristic values and the continuous
# design matrix all read the coefficients that way. outcome_model_fitting()
# always fits that coding, so this only stops a direct caller's model. Only the
# columns read here are checked, since the coefficient check reports any other.
refuse_non_treatment_coding <- function(model, read_columns) {
  columns <- intersect(names(model$contrasts), gsub("`", "", read_columns))
  coding <- vapply(columns, function(column) {
    contrast <- model$contrasts[[column]]
    # a logical column is coded as the two-level factor FALSE/TRUE
    levels <- model$xlevels[[column]]
    if (is.null(levels)) levels <- c("FALSE", "TRUE")
    rebuilt <- tryCatch(
      {
        # exclude = NULL keeps an explicit NA level, as from addNA()
        x <- factor(levels, levels = levels, exclude = NULL)
        attr(x, "contrasts") <- contrast
        stats::contrasts(x)
      },
      error = function(e) NULL
    )
    treatment <- stats::contr.treatment(length(levels))
    is_treatment <- is.matrix(rebuilt) &&
      identical(dim(rebuilt), dim(treatment)) &&
      all(unname(rebuilt) == unname(treatment))
    # the period dummy is looked up by name, so each must be named after its level
    if (is_treatment && identical(colnames(rebuilt), levels[-1])) {
      ""
    } else if (is.character(contrast) && length(contrast) == 1) {
      contrast
    } else if (is_treatment) {
      "a treatment matrix whose columns are not named after the levels"
    } else {
      "a custom contrast matrix"
    }
  }, character(1))
  wrong <- columns[nzchar(coding)]
  if (length(wrong) == 0) {
    return(invisible(NULL))
  }
  # backticks keep the refit hint valid R for a name such as `my grp`
  hint_names <- ifelse(make.names(wrong) == wrong, wrong, paste0("`", wrong, "`"))
  lago_abort("model_contrasts", paste0(
    "The fitted model does not code ",
    paste0(wrong, " (", coding[wrong], ")", collapse = ", "),
    " the way get_confidence_set() reads every factor, character and logical ",
    "predictor, which is treatment contrasts with the first level as the ",
    "reference and each coefficient named after its level, so its result ",
    "would be wrong. Refit the model with ",
    "contrasts = list(",
    paste0(hint_names, ' = "contr.treatment"', collapse = ", "),
    "), as lago_optimization() does."
  ),
    argument = "fitted_model",
    fix = "Refit the model with treatment contrasts, as lago_optimization() does."
  )
}

# the coefficient name each center characteristic stands for, one per
# characteristic and in the order they were given. A characteristic that is a
# factor or character column with more than two levels expands to more than one
# coefficient, and only one value per characteristic is supplied in
# center_characteristics_optimization_values, so nothing says which of its
# levels that value belongs to: say so rather than pick one, which would ignore
# the value the caller supplied or hold the characteristic at a level it did not
# ask for.
center_characteristic_coef_names <- function(center_characteristics,
                                            coef_mapping) {
  resolved <- lapply(
    center_characteristics, predictor_coef_names, coef_mapping
  )
  ambiguous <- center_characteristics[lengths(resolved) > 1]
  if (length(ambiguous) > 0) {
    lago_abort("center_characteristic_levels", paste0(
      "The center characteristic(s) ", paste(ambiguous, collapse = ", "),
      " expand to more than one coefficient each in the outcome model, which ",
      "means they are factor or character columns with more than two ",
      "levels. Only one value per center characteristic is supplied, in ",
      "'center_characteristics_optimization_values', so there is no way to ",
      "say which of the levels the optimization should be computed at. ",
      "Center characteristics with more than two levels are not supported: ",
      "please recode them as numeric columns, or as one two-level column per ",
      "level, and pass a value for each."
    ),
      argument = "center_characteristics",
      fix = "Recode each center characteristic with more than two levels as a numeric column."
    )
  }
  unlist(resolved, use.names = FALSE)
}

#' warn_covariates_held_off_support
#'
#' @description Internal diagnostic. The confidence set prediction holds every
#' additional covariate at 0. Warns, once, when a NUMERIC additional covariate
#' is held there outside the range it was observed over, since the reported
#' outcome and interval are then an extrapolation to a covariate value that
#' never occurs in the data.
#'
#' @details Only a numeric covariate can be held off its support this way. A
#' factor, character or logical covariate held at 0 sits at its reference level
#' (all dummies 0, or FALSE for a logical), which is an OBSERVED level and so
#' not an extrapolation, so those are left alone. A numeric covariate whose
#' observed range CONTAINS 0 -- lower <= 0 <= upper -- takes the value 0
#' somewhere in the data and is likewise not extrapolated, so it does not warn
#' either. Only a numeric covariate whose observed range excludes 0 warrants
#' the warning.
#'
#' Fires once per call, listing every offending covariate with its observed
#' range, rather than once per grid row. Changes no value the caller assembles:
#' the covariates are still held at 0. A covariate name is matched to its
#' column in predictors_data with backticks stripped, and a covariate with no
#' such column is skipped, since its support cannot be read.
#'
#' @param additional_covariates A character vector, the names of the additional
#' covariate columns held at 0 for the prediction.
#' @param predictors_data A data.frame, the input data whose columns hold the
#' observed values of those covariates.
#'
#' @return Invisibly NULL. Raises a warning as a side effect when at least one
#' numeric covariate is held at 0 outside its observed range.
#'
#' @noRd
warn_covariates_held_off_support <- function(additional_covariates,
                                             predictors_data) {
  offenders <- character(0)
  for (cov in additional_covariates) {
    column <- gsub("`", "", cov)
    if (!column %in% names(predictors_data)) {
      next
    }
    values <- predictors_data[[column]]
    # a factor, character or logical covariate held at 0 is at its reference
    # level, an observed level, so it is not an extrapolation
    if (!is.numeric(values)) {
      next
    }
    # finite values only, and taken before range() rather than with na.rm: an
    # all-NA column makes range(na.rm = TRUE) itself warn ("no non-missing
    # arguments to min") before the is.finite check below could skip it, which
    # would be a second, unrelated warning from a diagnostic that is meant to
    # emit one clear one.
    finite_values <- values[is.finite(values)]
    if (length(finite_values) == 0) {
      next
    }
    observed <- range(finite_values)
    # 0 inside the observed range is a value the covariate takes, so holding
    # it there is not an extrapolation
    if (observed[1] <= 0 && observed[2] >= 0) {
      next
    }
    offenders <- c(offenders, paste0(
      column, " (observed range [", signif(observed[1], 6), ", ",
      signif(observed[2], 6), "])"
    ))
  }
  if (length(offenders) == 0) {
    return(invisible(NULL))
  }
  warning(paste0(
    "The additional covariate(s) ", paste(offenders, collapse = ", "),
    " are held at 0 to compute the confidence set, but 0 is outside their ",
    "observed range, so the reported estimated outcome and its interval are ",
    "an extrapolation to a covariate value that never occurs in the data. No ",
    "reported value has been altered: the covariate is still held at 0. To ",
    "report the outcome at an observed covariate value, center the covariate ",
    "so that 0 falls within its range, or drop it from the outcome model."
  ))
  invisible(NULL)
}

# the levels of a column in the order glm() builds its dummies from, i.e. with
# the reference level first. glm() uses the factor's levels, dropping any that
# no row takes, and orders an unclassed character column's levels by sorting it,
# which is what factor() does.
model_factor_levels <- function(x) {
  if (is.factor(x)) {
    levels(droplevels(x))
  } else {
    levels(factor(x))
  }
}

# a 0/1 indicator over the fixed time effect dummies of the model that selects
# ONE period: 1 on the dummy of the requested period, 0 on the rest. The
# reference period has no dummy of its own, so it is all zeros, which is a
# legitimate answer rather than a failure to match.
# The period the caller asked for is resolved against the period levels the
# model was fitted on, which is the authoritative set, so it is never confused
# with a coefficient that merely looks like it and a value that is not a period
# at all raises rather than silently standing for the reference period.
# The names are matched exactly, not by prefix: glm() names a period dummy with
# the term name followed by the level, so the dummy of level "1" is exactly
# "period1" and never "period10".
time_effect_indicator <- function(model, time_effect_names, period_value) {
  # an explicit NA period level, from addNA(), is chosen with NA_character_
  na_level <- length(period_value) == 1 && is.na(period_value) &&
    anyNA(model$xlevels[["period"]])
  if (length(period_value) != 1 || (is.na(period_value) && !na_level)) {
    lago_abort("time_effect_value_invalid", paste0(
      "'time_effect_optimization_value' must be a single non-missing value ",
      "identifying the period to compute at when 'include_time_effects' is ",
      "TRUE."
    ),
      argument = "time_effect_optimization_value",
      fix = "Give time_effect_optimization_value as a single period of the data."
    )
  }
  period_levels <- model$xlevels[["period"]]
  wanted <- as.character(period_value)
  # a number such as 4 also names the period labelled "04" or "4.0"
  if (is.numeric(period_value) && length(period_levels) > 0 &&
    !wanted %in% period_levels) {
    same <- which(suppressWarnings(as.numeric(period_levels)) == period_value)
    if (length(same) == 1) {
      wanted <- period_levels[same]
    }
  }
  if (length(period_levels) > 0 && !wanted %in% period_levels) {
    # an explicit NA level is shown apart from a period labeled with the text NA
    shown <- ifelse(is.na(period_levels),
      "NA (an explicit NA level, chosen with NA_character_)", period_levels
    )
    lago_abort("time_effect_value_unknown", paste0(
      "'time_effect_optimization_value' (", wanted, ") is not one of the ",
      "periods the outcome model was fitted on, which are ",
      paste(shown, collapse = ", "),
      ". It must be a period with a row the outcome model could use (one with ",
      "every model variable observed and a positive glm weight). Pick another ",
      "period, or fill in the missing values."
    ),
      argument = "time_effect_optimization_value",
      fix = "Pick a period the outcome model was fitted on."
    )
  }
  indicator <- rep(0, length(time_effect_names))
  hits <- which(time_effect_names == paste0("period", wanted))
  if (length(hits) == 1) {
    indicator[hits] <- 1
    return(indicator)
  }
  if (length(hits) == 0 && length(period_levels) > 0 &&
    identical(wanted, period_levels[1])) {
    # the reference period, which glm() left out of the dummies on purpose
    return(indicator)
  }
  lago_abort("time_effect_not_identified", paste0(
    "'time_effect_optimization_value' (", wanted, ") does not identify ",
    "exactly one fixed time effect of the outcome model. Its time effect ",
    "coefficient(s) are ", paste(time_effect_names, collapse = ", "),
    ", plus the reference period, which has no coefficient of its own."
  ),
    argument = "time_effect_optimization_value",
    fix = "Pick a period the outcome model was fitted on, and fit the model with a period term."
  )
}

# The weighted mean over centers of the probability at each row of new_data, and
# its delta method standard error. Each center's row has its own center dummy
# set to 1 (none for the reference center) and the other center dummies set to
# 0. The gradient of sum(w * p) is sum(w * p * (1 - p) * x).
weighted_center_probability <- function(new_data, coefs, vcov_matrix,
                                        center_columns, weights) {
  design <- as.matrix(new_data)
  design[, center_columns] <- 0
  estimate <- numeric(nrow(design))
  gradient <- matrix(0, nrow(design), ncol(design))
  for (center in seq_along(weights)) {
    if (weights[center] == 0) next
    center_design <- design
    if (center > 1) center_design[, center_columns[center - 1]] <- 1
    p <- rje::expit(drop(center_design %*% coefs))
    estimate <- estimate + weights[center] * p
    gradient <- gradient + weights[center] * p * (1 - p) * center_design
  }
  # a negative variance, possible with two way clustering, gives NaN so the row is dropped
  list(
    estimate = estimate,
    se = suppressWarnings(sqrt(rowSums((gradient %*% vcov_matrix) * gradient)))
  )
}

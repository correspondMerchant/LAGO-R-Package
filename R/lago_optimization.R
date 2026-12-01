#' Run a LAGO optimization
#'
#' @description Fits the outcome model, calculates the recommended
#' interventions based on an outcome goal and/or a power goal, calculates
#' the confidence set for the recommended interventions, and prints the output.
#' This is the main entry point of the package.
#'
#' Categorical predictors in the outcome model always use treatment contrasts.
#' This includes factors, ordered factors, character columns and logical columns.
#' This coding overrides global contrast options and contrast attributes supplied
#' on the input columns, without changing the input data or global options.
#' The reference is the first retained factor level, the first sorted character
#' value, or FALSE for a logical column. Ordered covariates keep their level order
#' but do not use polynomial contrasts. Numeric predictors keep their values.
#'
#' @param data A data.frame. The input dataset containing the variables of
#' interest.
#' @param outcome_name A character string. The name of the column in the dataset
#' that represents the outcome of interest.
#' @param outcome_type A character string. Specifies the type of the outcome.
#' Must be either "continuous" for continuous outcomes or "binary" for binary
#' outcomes.
#' @param intervention_components A character vector. The names of the columns
#' in the dataset that represent the intervention components.
#' For example: c("component1", "component2").
#' Each column can be given only once, and a column cannot also be the outcome,
#' a center characteristic or an additional covariate.
#' An interaction term such as "component1:component2" must also be a column
#' of the dataset with that name, and that column must hold the product of its
#' components, for example
#' \code{data[["component1:component2"]] <- data$component1 * data$component2}.
#' A column that is not that product is refused. A column saved with 4
#' significant digits still counts as that product. So does a column saved
#' with 3 decimals, on the rows where the product, or the median product of
#' the column, is 0.5 or more.
#' A component cannot be named "cost", "CI_lower_bound" or "CI_upper_bound",
#' the names of the other columns of the confidence set.
#' @param intervention_lower_bounds A numeric vector. Specifies the lower bounds
#' of the intervention components.
#' For example: for a two-component intervention package, lower bounds could be
#' c(0,0).
#' @param intervention_upper_bounds A numeric vector. Specifies the upper bounds
#' of the intervention components.
#' For example: for a two-component intervention package, upper bounds could be
#' c(10,20).
#' The bounds, `unit_costs`, `unit_cost_doses`, `cost_list_of_vectors`,
#' `prev_recommended_interventions` and the step sizes hold one value per
#' intervention component, or per main component with interaction terms. An
#' unnamed vector is matched to the components by position. A named one is
#' matched by name when a name is one of the components, or when it has two
#' or more values that all have names. Its names must then be those
#' components, each once. Other names, such as the "95%" that
#' \code{quantile()} gives one value, are ignored and the values are matched
#' by position.
#' @param outcome_goal A numeric value. Specifies the outcome goal, a desired
#' probability or mean value.
#' Default value without user specification: NULL.
#' At least one of outcome_goal or power_goal must be provided. If only a
#' power goal is provided, the optimization target is the outcome level needed
#' to achieve the power goal. If both are provided, the effective outcome goal
#' is the higher of the two (see power_goal).
#' @param outcome_goal_intention A character string. Specifies the direction in
#' which the interventions are expected to move the outcome, relative to the
#' outcome without any intervention. Must be either "maximize" or "minimize".
#' Set it to "maximize" when a larger outcome is desired and the interventions
#' are meant to increase the outcome up to the outcome goal (for example,
#' increasing the probability that a treatment is administered). Set it to
#' "minimize" when a smaller outcome is desired and the interventions are meant
#' to decrease the outcome down to the outcome goal (for example, reducing a
#' mortality rate). This argument only controls the optimization direction; the
#' outcome goal itself is always given as the target outcome value, regardless
#' of the intention.
#' Default value without user specification: "maximize".
#' Note: "minimize" cannot be combined with a power goal, because achieving a
#' power goal requires increasing the outcome.
#'
#' @param unit_costs A numeric vector. Specifies the unit costs for each
#' intervention component.
#' Default value without user specification: NULL.
#' @param unit_cost_doses A numeric vector or NULL. The dose of each
#' intervention component at which its unit cost in `unit_costs` was measured,
#' one per unit cost and within the bounds. The cubic cost is then pinned there,
#' so the cost per unit at that dose is the unit cost, and the curve does not
#' depend on the units of the cost or of the dose. Without it the cubic cost
#' only matches each unit cost on average over the bounds, and a warning says
#' so. The linear cost is the unit cost at every dose, so it does not use this.
#' Default value without user specification: NULL.
#' @param default_cost_fxn_type A character string. Specifies the shape of the
#' default cost function. Must be either "linear" or "cubic".
#' Default value without user specification: "cubic".
#' @param cost_list_of_vectors A list of numeric vectors. Specifies the cost
#' functions for each intervention component. Each numeric vector in the list
#' contains coefficients of the cost function for one intervention component.
#' For example:
#' list(c(1, 2, 3, 4), c(4, 6), c(5, 4, 3)) represents:
#' - First component: cost = 1 + 2x_1 + 3x_1^2 + 4x_1^3
#' - Second component: cost = 4 + 6x_2
#' - Third component: cost = 5 + 4x_3 + 3x_3^2
#'
#' list(c(0, 2), c(0, 6), c(0, 4)) represents:
#' - First component: cost = 2x_1
#' - Second component: cost = 6x_2
#' - Third component: cost = 4x_3
#'
#' Default value without user specification: NULL.
#' Please note that either the unit_costs or cost_list_of_vectors must be
#' specified. If both are specified, the cost_list_of_vectors will be used.
#' @param input_data_structure A character string. The data structure of the
#' input data. Must be either "individual_level" or "center_level".
#' Default value without user specification: "individual_level".
#' @param glm_family A character string. The family of the glm() outcome model.
#' Default value without user specification:
#' "gaussian" for continuous outcomes, "binomial" for binary outcomes.
#' @param link A character string. The link function of the glm() outcome model.
#' Must be either "logit" or "identity": those are the links whose inverse the
#' estimated outcome and the confidence set are computed with, so they are the
#' only ones that can be reported on the outcome scale the goal is stated on.
#' Default value without user specification:
#' "logit" for binary outcomes and for the "quasibinomial" family, and
#' "identity" otherwise.
#' @param weights A numeric vector. The weights argument of the glm()
#' outcome model. Continuous confidence covariance uses the actual fitted
#' prior weights as relative observation weights, with zero weights excluded
#' from covariance contributions and the identity residual degrees of freedom.
#' See get_confidence_set() for the covariance formulas and family limits.
#' Weights must not be negative or infinite. A row with a weight of 0 or NA
#' is left out of the fit.
#' A data column named weights does not replace this argument. For center
#' level data it is ignored with a warning, since each row is weighted by its
#' center_sample_size.
#' @param center_characteristics A character vector. The names of the columns in
#' the dataset that represent the center characteristics.
#' Note, include_center_effects and center_characteristics cannot be used
#' together at the same time.
#' For example: c("characteristic1")
#' A center characteristic cannot be named "cost", "CI_lower_bound" or
#' "CI_upper_bound", the names of the other columns of the confidence set.
#' @param center_characteristics_optimization_values A numeric vector. The
#' fixed values of the center characteristics at which the recommended
#' intervention is computed. Because the outcome model can depend on center
#' characteristics, the recommendation is specific to a center with these
#' characteristic values, i.e. the optimization answers "what is the optimal
#' intervention for a center whose characteristics equal these values?". Must
#' be provided when center_characteristics is used, must be numeric, and must
#' have the same length and order as center_characteristics. Named values are
#' matched to the characteristics by name instead, under the same rule as the
#' bounds, and the names must then be the center characteristics, each once.
#' For a categorical characteristic with two levels, use 0 for the reference
#' level and 1 for the other level. For a logical characteristic, these values
#' select FALSE and TRUE. Categorical characteristics with more than two levels
#' are not supported. Recode them as separate numeric indicator columns.
#' For example, with center_characteristics = c("birth_volume_100"), setting
#' center_characteristics_optimization_values = c(1.75) computes the
#' recommended intervention for a center with birth_volume_100 = 1.75.
#' @param include_center_effects A boolean. Specifies whether the fixed effects
#' should be included in the outcome model. If set to TRUE, please make sure
#' that the input data has a 'center' column to identify the centers. An
#' ordered factor is converted to an unordered one, so each center gets its own
#' effect, and at least two centers need a row the outcome model can use.
#' Note, include_center_effects and center_characteristics cannot be used
#' together at the same time.
#' Default value without user specification (NULL): FALSE for individual level
#' data, TRUE for center level data. For center level data with
#' center_characteristics the default is FALSE, so the characteristics are
#' used.
#' @param center_effects_optimization_values A character string. The name of
#' the center of interest (one of the values of the 'center' column) that will
#' be used for center-specific LAGO optimization. This is only used when
#' include_center_effects is set to TRUE. If not specified, the LAGO
#' optimization will be carried out for a weighted average of the centers the
#' model fitted (see center_weights_for_outcome_goal). The
#' center must have a row where every model variable and the row's glm weight
#' (center_sample_size for center level data) are observed. To select an
#' explicit NA center level (as from \code{addNA()}), pass
#' \code{NA_character_}. The string \code{"NA"} selects only a center whose
#' label is the text NA. A center labeled with the text NA and an explicit NA
#' level cannot be used together, since the model gives both the same
#' coefficient name, so rename one of them.
#' @param include_time_effects A boolean. Specifies whether the fixed time
#' effects should be included in the outcome model. If set to TRUE, please
#' make sure that the input data has a 'period' column to identify the time
#' periods. An ordered factor is converted to an unordered one, so each period
#' gets its own effect, and at least two periods need a row the outcome model
#' can use.
#' Default value without user specification: FALSE.
#' @param include_interaction_terms A boolean. Specifies whether there are
#' interaction terms in the intervention components. Please make sure the
#' interaction terms are included in "intervention_components", and they
#' follow the correct naming scheme: "component1:component3".
#' The dataset must have a column with that exact name that holds the product
#' of the components, for example
#' \code{data[["component1:component3"]] <- data$component1 * data$component3}.
#' The model is fitted on that column and the recommendation computes the
#' product, so a column that is not the product, within a small relative
#' tolerance on the rows the model uses, is refused. The main components must
#' be numeric columns of the dataset too.
#' Default value without user specification: FALSE.
#' @param main_components A character vector. Specifies the main intervention
#' components in the presence of interaction terms.
#' For example: c("component1", "component2").
#' The names "cost", "CI_lower_bound" and "CI_upper_bound" are refused, as
#' they are for intervention components.
#' @param time_effect_optimization_value The period used for LAGO
#' optimization, as a number or as the label of a period in the 'period'
#' column (for example "2024-Q1", or a Date for a Date column). To select the
#' rows with a missing period, make them an explicit level of a factor period
#' column with \code{addNA()} and pass \code{NA_character_}. A value given
#' while include_time_effects is FALSE is ignored with a warning.
#' @param  center_weights_for_outcome_goal A numeric vector. Specifies the
#' weights that will be used for calculating recommended interventions that
#' satisfy the outcome goal for an (weighted) average center.
#' The weights need to sum up to 1, and must all be non-negative and finite.
#' A weight of 0 is allowed and excludes that center from the average. A center
#' with no row where every model variable and the row's glm weight
#' (center_sample_size for center level data) are observed is left out of the
#' fit, so its weight must be 0. Named weights are matched to the centers by
#' name (an explicit NA level is named "NA"), and names that are not the
#' centers are refused. Unnamed weights follow the order of the centers:
#' the levels of a factor column once unused levels are dropped (an explicit NA
#' level included), and the sorted values otherwise.
#' Default value without user specification:
#' For each center the model fitted, calculate what percentage its sample size
#' (all of its rows, or the sum of its center_sample_size for center level data) is of the
#' total over those centers, and use that percentage as the center's weight. A
#' center the model could not fit is left out, with a warning. For center level
#' data, a center with no center_sample_size at all is refused instead.
#' @param additional_covariates A character vector. The names of the columns in
#' the dataset that represent additional covariates that need to be included
#' in the outcome model. This includes interaction terms or any other additional
#' covariates. For recommendations and confidence output, numeric covariates
#' are held at 0 and categorical covariates are held at their reference level.
#' Set a factor's level order before calling this function to choose its
#' reference level. Categorical additional covariates can have more than two
#' levels.
#' For example: c("component2xcomponent4").
#' @param optimization_method A character string. Specifies the method used for
#' LAGO optimization. Must be either "numerical" or "grid_search".
#' Default value without user specification: "numerical".
#' - Use "grid_search" if you want to exhaustively test every possible
#' intervention package compositions in LAGO optimization.
#' - Use "numerical" if you want to use gradient-based technique in LAGO
#' optimization.
#'
#' Note: if optimization_grid_search_step_size is provided while this is
#' "numerical", it is automatically switched to "grid_search" (with a message).
#' @param optimization_grid_search_step_size A numeric vector. Specifies the
#' step size of the grid search algorithm used in LAGO optimization. This
#' argument is only used by the "grid_search" method; if it is provided while
#' optimization_method is "numerical", optimization_method is automatically
#' switched to "grid_search" (with a message).
#' Default value without user specification:
#' 1/20 of the range for each intervention component.
#' @param include_confidence_set A boolean. Specifies whether the confidence set
#' should be calculated along with the recommended interventions.
#' Default value without user specification: TRUE.
#' @param confidence_set_grid_step_size A numeric vector. Specifies the step
#' size of the grid search algorithm used in the confidence set calculation.
#' Default value without user specification:
#' 1/20 of the range for each intervention component.
#' @param confidence_set_alpha A numeric value. The type I error considered in
#' the confidence set calculations.
#' Default value without user specification: 0.05.
#' @param prev_recommended_interventions A numeric vector. The recommended
#' interventions from a previous stage of the LAGO optimization. If provided,
#' this will be used in the shrinking method (see Section 5.1 of the
#' Supplementary material of Nevo et al. (2021) for details).
#' @param shrinkage_threshold A numeric value between 0 and 1. Not used, and
#' kept so that existing calls still run. When the outcome goal is not
#' estimated to be reachable within the bounds, the shrinking method is always
#' applied, whatever this value is. Without interaction terms it is the method
#' of Section 5.1 of the Supplementary Materials of Nevo et al. (2021). That
#' method solves for the coefficient each component would need at its upper
#' bound, so its recommendation depends on where the component's 0 is: a
#' component recorded with an offset, such as a dose with a floor, gets a
#' different shrunk recommendation than the same component measured from 0.
#' With
#' interaction terms, where that method reads one component at a time, the
#' package moves from the stage 1 intervention towards the best reachable
#' point instead, and recommends the first point on that line that reaches an
#' outcome between the stage 1 outcome and the best one. The closer the goal
#' is to the best outcome, the closer that outcome is to the best one.
#' Default value without user specification: 0.25.
#' @param quiet A boolean. If TRUE, suppresses the progress messages, the paced
#' delays between them, and the final printed output, which speeds up the call
#' substantially (the default paced output adds about two seconds of artificial
#' delay). The returned value is identical either way. Genuine warnings about
#' the data or model fit are still shown. Useful for programmatic or repeated
#' calls (for example, simulations).
#' Default value without user specification: FALSE.
#' @param power_goal A numeric value. Specifies the power goal, a desired power
#' value (between 0 and 1). Only supported for binary outcomes, and requires a
#' 'group' column (values "treatment"/"control", with both arms present and at
#' least one observed outcome in each) along with
#' num_centers_in_next_stage and patients_per_center_in_next_stage.
#' At least one of outcome_goal or power_goal must be provided. The power goal
#' is converted into the outcome level needed to achieve that power; the
#' effective outcome goal used for optimization is
#' max(power-implied outcome, outcome_goal). When only a power goal is
#' provided, the power-implied outcome is used directly.
#' Default value without user specification: NULL.
#' @param power_goal_approach A character string. Specifies the approach to
#' achieve the power goal. Must be either "unconditional" or "conditional".
#' Default value without user specification: "unconditional".
#' @param num_centers_in_next_stage A numeric value. Specifies the number of
#' total centers (treatment + control) in the next stage of the trial.
#' The power calculation splits them evenly between the two arms, so it must
#' be at least 2. An odd number gives a warning, and each arm is planned with
#' half the centers, such as 2.5 for 5.
#' Default value without user specification: NULL.
#' @param patients_per_center_in_next_stage A numeric value. Specifies
#' the number of patients per center in the next stage of the trial.
#' Default value without user specification: NULL.
#' @param icc A numeric value in [0, 1), or a length-2 numeric vector
#' c(control, treatment), matched by name when it is named
#' c(control = , treatment = ). One value is shared by both arms, so it
#' cannot be named. Specifies the intra-cluster correlation used to
#' inflate the variance of the power-calculation test statistic by a design
#' effect, so that the power goal accounts for within-center clustering.
#' Only used when a power_goal is provided (ignored otherwise). When NULL, the
#' power calculation assumes independent observations (the original behavior);
#' icc = 0 gives the identical result. A larger icc raises the outcome level
#' needed to meet the power goal, so it recommends a stronger intervention. A
#' non-zero icc requires power_goal_cluster_id.
#' Default value without user specification: NULL.
#' @param power_goal_cluster_id A character string. The name of a column in the
#' data identifying the stage-1 centers (clusters), used to compute the stage-1
#' design effect for the power calculation. Required when icc is non-zero. The
#' stage-1 cluster size is the variance-appropriate (size-biased) mean
#' sum(m_i^2) / sum(m_i) over that arm's centers, where m_i counts the center's
#' rows with an observed outcome (its patients, the sum of center_sample_size,
#' for center level data), and each arm must have at least two centers with an
#' observed outcome.
#' Default value without user specification: NULL.
#'
#' @return List(
#' recommended interventions,
#' associated cost for the interventions,
#' estimated outcome mean/probability for the intervention group,
#' confidence set percentage (at level 1 - confidence_set_alpha),
#' confidence set,
#' overall intervention test results (test_results), a list with the test
#' statistic and p-value; NULL unless a valid 'group' column is supplied.
#' shrinking_method_used, TRUE when the outcome goal could not be reached and
#' the shrinking method gave the recommendation, in which case no confidence set
#' is computed.
#' The confidence set fields are only present when include_confidence_set = TRUE.)
#' The result also carries its own call arguments in the attribute
#' `"lago_call_args"` (not a `$`-accessible field), so it can be passed directly
#' to [lago_sensitivity()] to sweep one input without retyping the call.
#'
#' @examples
#' # Basic case with the built-in mtcars data. Treat the number of gears and
#' # the quarter mile time as two intervention components, and find the least
#' # costly values within the observed ranges that raise the expected miles per
#' # gallon to 25. The confidence set uses a coarse grid of whole numbers, so
#' # this example stays fast.
#' lago_optimization(
#'   data = mtcars,
#'   outcome_name = "mpg",
#'   outcome_type = "continuous",
#'   glm_family = "gaussian",
#'   link = "identity",
#'   intervention_components = c("gear", "qsec"),
#'   intervention_lower_bounds = c(3, 14),
#'   intervention_upper_bounds = c(5, 23),
#'   cost_list_of_vectors = list(c(0, 4), c(4, 6)),
#'   outcome_goal = 25,
#'   outcome_goal_intention = "maximize",
#'   confidence_set_grid_step_size = c(1, 1)
#' )
#'
#' # Fuller examples, including the confidence-set grid search, which is
#' # inherently slower. Wrapped in \donttest{} so they are still checkable
#' # but do not run on every automated check.
#' \donttest{
#' lago_optimization(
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
#'   confidence_set_grid_step_size = c(1, 1)
#' )
#'
#' # This goal of 0.85 is above what the data reach at the bounds, so it warns
#' # that the goal is not achievable and uses the shrinking method, with no
#' # confidence set.
#' lago_optimization(
#'   data = BB_proportions,
#'   outcome_name = "EBP_proportions",
#'   outcome_type = "continuous",
#'   glm_family = "quasibinomial",
#'   link = "logit",
#'   intervention_components = c("coaching_updt", "launch_duration"),
#'   center_characteristics = c("birth_volume_100"),
#'   center_characteristics_optimization_values = 1.75,
#'   intervention_lower_bounds = c(1, 1),
#'   intervention_upper_bounds = c(40, 5),
#'   cost_list_of_vectors = list(c(0, 1700), c(0, 8000)),
#'   outcome_goal = 0.85,
#'   outcome_goal_intention = "maximize",
#'   confidence_set_grid_step_size = c(1, 1)
#' )
#' }
#'
#' @family LAGO functions
#' @seealso [get_confidence_set()], [visualize_cost()], [lago_report()]
#' @export
#' @importFrom utils head
#' @import cli
#'
lago_optimization <- function(
    data,
    input_data_structure = "individual_level",
    outcome_name,
    outcome_type,
    intervention_components,
    intervention_lower_bounds,
    intervention_upper_bounds,
    outcome_goal = NULL,
    outcome_goal_intention = "maximize",
    power_goal = NULL,
    power_goal_approach = "unconditional",
    num_centers_in_next_stage = NULL,
    patients_per_center_in_next_stage = NULL,
    icc = NULL,
    power_goal_cluster_id = NULL,
    unit_costs = NULL,
    unit_cost_doses = NULL,
    default_cost_fxn_type = "cubic",
    cost_list_of_vectors = NULL,
    glm_family = "default",
    link = "default",
    optimization_method = "numerical",
    confidence_set_alpha = 0.05,
    weights = NULL,
    center_characteristics = NULL,
    center_characteristics_optimization_values = NULL,
    main_components = NULL,
    time_effect_optimization_value = NULL,
    additional_covariates = NULL,
    center_weights_for_outcome_goal = NULL,
    optimization_grid_search_step_size = NULL,
    confidence_set_grid_step_size = NULL,
    include_confidence_set = TRUE,
    include_center_effects = NULL,
    center_effects_optimization_values = NULL,
    include_time_effects = FALSE,
    include_interaction_terms = FALSE,
    prev_recommended_interventions = NULL,
    shrinkage_threshold = 0.25,
    quiet = FALSE) {
  # Capture the evaluated arguments the user effectively called with, before any
  # of them are reassigned below (e.g. the glm_family/link "default" resolution
  # inside validate_inputs, unpacked by list2env). There is no `...`, so this
  # records every formal, with defaults filled in. It is attached to the result
  # as an attribute at the end (see the return) rather than a list element, so
  # it does not disturb the printed output, the documented $-accessible fields,
  # or the list's named-element set, and lets lago_sensitivity() reuse the call.
  captured_args <- mget(names(formals()))
  # a cost type the caller did not set is not stored, so a rerun from the
  # result does not show the note that a cost list overrides it
  if (missing(default_cost_fxn_type) && !is.null(cost_list_of_vectors)) {
    captured_args$default_cost_fxn_type <- NULL
  }

  if (!is.logical(quiet) || length(quiet) != 1 || is.na(quiet)) {
    lago_abort("quiet_invalid",
      "'quiet' must be TRUE or FALSE.",
      argument = "quiet",
      fix = "Set quiet to TRUE or FALSE."
    )
  }
  if (!quiet) cli::cli_alert_info("Starting LAGO Optimization")

  if (!quiet) cli::cli_alert_info("Validating inputs...")
  # validate and preapre inputs. captured_args is a local we added above for the
  # returned attribute, not a validate_inputs() formal, so drop it from the
  # environment snapshot; otherwise it is passed as an unused argument and errors.
  validation_args <- as.list(environment())
  validation_args$captured_args <- NULL
  # the note that a cost list overrides default_cost_fxn_type is only for a
  # caller who set it
  cost_type_given <- !missing(default_cost_fxn_type)
  validation_args$cost_type_given <- cost_type_given
  # called with the argument names, so an error names them rather than carry
  # their values, which include the whole data set
  # by name, so a warning from it is headed "In validate_inputs(...)" rather
  # than by the whole function
  inputs <- do.call(
    "validate_inputs",
    sapply(names(validation_args), as.name, simplify = FALSE)
  )
  if (!quiet) Sys.sleep(0.25)
  if (!quiet) cli::cli_alert_success("Done")

  # unpack the inputs to the environment
  list2env(inputs, envir = environment())

  if (!quiet) cli::cli_alert_info("Assessing the cost function...")
  # if the user did not specify cost_list_of_vectors, we
  # calculate it based on the unit_costs and default_cost_fxn_type
  if (is.null(cost_list_of_vectors)) {
    cost_list_of_vectors <- cost_fxn_calculator(
      intervention_lower_bounds = intervention_lower_bounds,
      intervention_upper_bounds = intervention_upper_bounds,
      unit_costs = unit_costs,
      default_cost_fxn_type = default_cost_fxn_type,
      unit_cost_doses = unit_cost_doses
    )
  }
  if (!quiet) Sys.sleep(0.25)
  if (!quiet) cli::cli_alert_success("Done")
  # lago_check_settings() stops here when it is not to fit the model
  if (identical(.lago_state$check_only, "inputs")) {
    return(.lago_checked_settings(environment(), model = NULL))
  }

  if (!quiet) cli::cli_alert_info("Fitting the outcome model...")
  # fit the outcome model
  # a sweep reuses an identical earlier fit, see cached_outcome_model_fitting()
  outcome_model <- cached_outcome_model_fitting(
    data = data,
    input_data_structure = input_data_structure,
    outcome_name = outcome_name,
    family_object = family_object,
    intervention_components = intervention_components,
    weights = weights,
    center_characteristics = center_characteristics,
    additional_covariates = additional_covariates,
    include_center_effects = include_center_effects,
    include_time_effects = include_time_effects,
    include_interaction_terms = include_interaction_terms
  )
  if (!quiet) Sys.sleep(0.25)
  if (!quiet) cli::cli_alert_success("Done")

  # unpack the outcome model to the environment
  list2env(outcome_model, envir = environment())
  # a center glm() could not fit gets no weight (the user's own inputs decide how)
  if (include_center_effects) {
    center_weights_for_outcome_goal <- align_center_weights_to_fit(
      center_weights = center_weights_for_outcome_goal,
      data = data,
      model = model,
      user_weights = captured_args$center_weights_for_outcome_goal,
      center_name = captured_args$center_effects_optimization_values
    )
  }
  # lago_check_settings() stops here, after the fit and before the search
  if (identical(.lago_state$check_only, "model")) {
    return(.lago_checked_settings(environment(), model = model))
  }

  if (!quiet) cli::cli_alert_info("Calculating the recommended intervention...")
  # the "minimize" direction is implemented by negating the fitted
  # coefficients, which turns "reach an outcome at most as large as the goal"
  # into the maximization problem the optimizers already solve. The outcome
  # goal has to be moved onto the same flipped scale, using the same map, or
  # the two are not comparable and the goal constraint is meaningless. That map
  # is flip_outcome_scale(), which is a negation on a linear link but a
  # reflection about 1/2 on the logit link, where the outcome is a probability.
  # It is applied inside get_recommended_interventions(), which is the function
  # that works on the flipped scale, so the goal handed over here is the
  # caller's own value and comes back out unchanged rather than as a value
  # recovered by flipping a flipped copy.
  if (lower_outcome_goal) {
    new_model <- model
    new_model$coefficients <- -1 * (model$coefficients)
  }
  # calculate the recommended interventions
  rec_int_results <- rec_int_processor(
    data = data,
    model = if (lower_outcome_goal) new_model else model,
    center_characteristics = center_characteristics,
    additional_covariates = additional_covariates,
    include_center_effects = include_center_effects,
    include_time_effects = include_time_effects,
    include_interaction_terms = include_interaction_terms,
    main_components = main_components,
    intervention_components = intervention_components,
    optimization_method = optimization_method,
    optimization_grid_search_step_size = optimization_grid_search_step_size,
    link = link,
    center_weights_for_outcome_goal = center_weights_for_outcome_goal,
    cost_list_of_vectors = cost_list_of_vectors,
    intervention_lower_bounds = intervention_lower_bounds,
    intervention_upper_bounds = intervention_upper_bounds,
    outcome_goal = outcome_goal,
    center_characteristics_optimization_values =
      center_characteristics_optimization_values,
    time_effect_optimization_value = time_effect_optimization_value,
    lower_outcome_goal = lower_outcome_goal,
    prev_recommended_interventions = prev_recommended_interventions,
    shrinkage_threshold = shrinkage_threshold,
    power_goal = power_goal,
    power_goal_approach = power_goal_approach,
    num_centers_in_next_stage = num_centers_in_next_stage,
    patients_per_center_in_next_stage = patients_per_center_in_next_stage,
    outcome_name = outcome_name,
    icc = icc,
    power_goal_cluster_id = power_goal_cluster_id,
    input_data_structure = input_data_structure,
    row_weights = weights
  )
  if (!quiet) Sys.sleep(0.25)
  if (!quiet) cli::cli_alert_success("Done")

  # unpack the recommended intervention results to the environment
  list2env(rec_int_results, envir = environment())

  if (rec_int_results$shrinking_method_used) {
    include_confidence_set <- FALSE
  }
  # calculate the confidence set
  if (include_confidence_set) {
    if (!quiet) cli::cli_alert_info("Calculating the confidence set...")
    # the confidence set is built around the outcome goal the recommendation
    # actually targets, i.e. the effective goal max(power-implied, outcome_goal).
    # effective_outcome_goal is reported on the original outcome scale (already
    # re-negated for the "minimize" case), and the confidence set uses the
    # original, un-negated model, so it can be used directly here. This keeps
    # the confidence set, the recommended intervention, and the reported
    # estimated outcome goal all consistent with the same target.
    confidence_set_outcome_goal <- effective_outcome_goal
    cs_results <- confidence_set_processor(
      data = data,
      confidence_set_grid_step_size = confidence_set_grid_step_size,
      step_size_results = step_size_results,
      include_center_effects = include_center_effects,
      include_time_effects = include_time_effects,
      # the confidence set is computed at the same period the recommended
      # intervention was, so the reported interval is the interval of the
      # reported estimated outcome and not of some other period
      time_effect_optimization_value = time_effect_optimization_value,
      intervention_components = intervention_components,
      additional_covariates = additional_covariates,
      center_characteristics = center_characteristics,
      center_weights_for_outcome_goal = center_weights_for_outcome_goal,
      include_interaction_terms = include_interaction_terms,
      main_components = main_components,
      outcome_name = outcome_name,
      model = model,
      family_object = family_object,
      outcome_goal = confidence_set_outcome_goal,
      outcome_type = outcome_type,
      intervention_lower_bounds = intervention_lower_bounds,
      intervention_upper_bounds = intervention_upper_bounds,
      center_characteristics_optimization_values =
        center_characteristics_optimization_values,
      confidence_set_alpha = confidence_set_alpha,
      cost_list_of_vectors = cost_list_of_vectors,
      rec_int = rec_int,
      quiet = quiet
    )

    # unpack the confidence set results to the environment
    list2env(cs_results, envir = environment())
    if (!quiet) Sys.sleep(0.25)
    if (!quiet) cli::cli_alert_success("Done")
  }

  # carry out the overall intervention test
  if ("group" %in% names(data)) {
    test_results <- test_processor(
      data = data,
      outcome_type = outcome_type,
      outcome_name = outcome_name,
      # a center level row is a proportion of center_sample_size patients
      row_sizes = if (input_data_structure == "center_level") data$center_sample_size
    )
  } else {
    test_results <- NULL
  }

  if (!quiet) cli::cli_alert("{symbol$heart} LAGO optimization complete {symbol$heart}")
  if (!quiet) Sys.sleep(0.5)
  if (!quiet) cli::cli_alert_info("Printing the output...")

  if (!quiet) Sys.sleep(0.25)

  # Metadata carried on the result so the print/summary/plot methods can render
  # it (rec_int is an unnamed numeric, and these are not otherwise stored).
  # display_components are the labels that line up with rec_int and the cs
  # columns: with interaction terms those are the main components (rec_int / cs
  # hold main effects only, not the interaction columns), otherwise the
  # intervention components themselves. Using this instead of
  # intervention_components keeps the methods correct for interaction models.
  display_components <- if (include_interaction_terms) {
    main_components
  } else {
    intervention_components
  }
  # The fitted outcome model is carried on the result so the print/summary
  # methods can show its coefficient table (lago_coef_table()) and users can
  # access it via $model. It is the same model object the optimization and
  # confidence set were computed from. The remaining fields echo the key user
  # inputs so the console output can reproduce the full picture the old output
  # showed (input recap + model fit), which R users often read straight from the
  # command line.
  result_meta <- list(
    # an unreachable goal is shrunk, and then no confidence set is computed
    shrinking_method_used = isTRUE(rec_int_results$shrinking_method_used),
    intervention_components = intervention_components,
    display_components = display_components,
    outcome_type = outcome_type,
    outcome_goal = outcome_goal,
    outcome_goal_intention = outcome_goal_intention,
    power_goal = power_goal,
    model = model,
    # inputs recap
    input_nrow = nrow(data),
    input_ncol = ncol(data),
    outcome_name = outcome_name,
    family = family_object$family,
    link = family_object$link,
    include_center_effects = include_center_effects,
    include_time_effects = include_time_effects,
    include_interaction_terms = include_interaction_terms,
    main_components = main_components,
    center_characteristics = center_characteristics,
    effective_outcome_goal = if (!is.null(power_goal)) {
      effective_outcome_goal
    } else {
      NULL
    },
    cost_list_of_vectors = cost_list_of_vectors,
    intervention_lower_bounds = intervention_lower_bounds,
    intervention_upper_bounds = intervention_upper_bounds
  )

  # The confidence interval for the estimated outcome at the recommended
  # intervention. get_confidence_set() reports it as its own field, computed at
  # the recommended intervention whether or not that interval covers the
  # outcome goal, so it is available even when the confidence set is empty.
  est_outcome_ci <- if (include_confidence_set) {
    cs$rec_int_ci
  } else {
    NULL
  }

  # a binary outcome's estimate is a probability, and this is the one place it
  # exists as the value that will be REPORTED: on the caller's own outcome
  # scale, with outcome_type in scope, once per run. Both matter. get_outcome()
  # produces the estimate but is evaluated on the flipped scale under
  # outcome_goal_intention = "minimize", where the identity-link flip is a
  # negation, so a check there would fire on every value of a "minimize" run
  # whose reported outcome is a perfectly good probability; and it is called
  # once per grid point, so it could not warn once per run. outcome_type does
  # not reach it either. Nothing here alters a value: the estimate is what the
  # optimizers were driven by and what is reported, and clamping either would
  # change which intervention is recommended or make the two disagree.
  warn_if_outcome_outside_range(
    est_outcome = est_outcome_goal,
    outcome_type = outcome_type,
    link = link,
    reported_ci = est_outcome_ci,
    cs_rows = if (include_confidence_set) cs$cs else NULL
  )

  result <- if (!include_confidence_set) {
    c(
      list(
        rec_int = rec_int,
        rec_int_cost = rec_int_cost,
        est_outcome_goal = est_outcome_goal,
        # test_results is NULL unless a valid 'group' column was supplied
        test_results = test_results
      ),
      result_meta
    )
  } else {
    c(
      list(
        rec_int = rec_int,
        rec_int_cost = rec_int_cost,
        est_outcome_goal = est_outcome_goal,
        est_outcome_ci = est_outcome_ci,
        confidence_set_size_percentage = cs$confidence_set_size_percentage,
        # cs$cs already holds the grid interventions in the confidence set, and
        # is NULL when no grid intervention qualifies for the goal
        cs = cs$cs,
        # test_results is NULL unless a valid 'group' column was supplied
        test_results = test_results
      ),
      result_meta
    )
  }

  # S3 class so print()/summary()/plot() dispatch. The object is still a plain
  # list, so existing $/[[/names access is unchanged.
  class(result) <- "lago"

  # Carry the captured call arguments so the result can be passed straight to
  # lago_sensitivity() without retyping the call. An attribute keeps them off
  # the printed output and out of the documented $-accessible fields.
  attr(result, "lago_call_args") <- captured_args

  # Non-quiet in-run summary renders through the SAME formatter as print.lago,
  # so the in-run output and an explicit print(result) are byte-identical. The
  # quiet path produces no output.
  if (!quiet) print(result)

  # Return INVISIBLY. An unassigned top-level call, e.g. lago_optimization(...),
  # auto-prints a *visible* return value, which combined with the in-run print()
  # above would render the summary box twice. Returning invisibly renders it
  # exactly once (the in-run print) while assigned calls, r <- ..., are
  # unaffected. Visibility, not the value, is what drives the duplicate render.
  return(invisible(result))
}

# Every refusal of the input checks is a lago_error with a code, the argument
# to change and a fix.

codes_inputs_args <- function(...) {
  args <- list(
    data = mtcars,
    outcome_name = "mpg",
    outcome_type = "continuous",
    intervention_components = c("gear", "qsec"),
    intervention_lower_bounds = c(0, 0),
    intervention_upper_bounds = c(10, 350),
    outcome_goal = 40,
    outcome_goal_intention = "maximize",
    power_goal = NULL,
    power_goal_approach = "unconditional",
    cost_list_of_vectors = list(c(0, 4), c(4, 6))
  )
  # set, not merged, so a data frame or list given replaces the default
  dots <- list(...)
  args[names(dots)] <- dots
  args
}

codes_inputs_catch <- function(expr) {
  tryCatch(suppressWarnings(suppressMessages(expr)), error = function(e) e)
}

# the error validate_inputs() gives, with the arguments in .null set to NULL
codes_inputs_err <- function(..., .null = character(0)) {
  args <- codes_inputs_args(...)
  for (n in .null) args[n] <- list(NULL)
  codes_inputs_catch(do.call(LAGOtrials:::validate_inputs, args))
}

expect_lago_code <- function(e, code, argument) {
  expect_s3_class(e, "lago_error")
  expect_identical(e$code, code)
  expect_identical(e$argument, argument)
  expect_true(is.character(e$fix) && length(e$fix) == 1 && nzchar(e$fix))
  expect_true(code %in% lago_error_codes()$code)
}

test_that("refusals of data, outcome, family, link and method carry codes", {
  na_outcome <- mtcars
  na_outcome$mpg <- NA_real_
  text_outcome <- mtcars
  text_outcome$mpg <- as.character(mtcars$mpg)
  with_prop <- mtcars
  with_prop$proportion <- 0.5
  with_prop$center_sample_size <- 10
  bad_size <- with_prop
  bad_size$center_sample_size <- -1

  expect_lago_code(codes_inputs_err(.null = "data"), "data_null", "data")
  expect_lago_code(codes_inputs_err(data = 1:10), "data_not_data_frame", "data")
  expect_lago_code(codes_inputs_err(data = data.frame()), "data_empty", "data")
  expect_lago_code(codes_inputs_err(input_data_structure = 1), "not_one_string", "input_data_structure")
  expect_lago_code(codes_inputs_err(input_data_structure = "foo"), "unsupported_option", "input_data_structure")
  expect_lago_code(codes_inputs_err(outcome_name = 1), "not_one_string", "outcome_name")
  expect_lago_code(codes_inputs_err(outcome_name = ""), "column_not_found", "outcome_name")
  expect_lago_code(codes_inputs_err(outcome_name = "zzz"), "column_not_found", "outcome_name")
  expect_lago_code(codes_inputs_err(data = na_outcome), "column_all_missing", "outcome_name")
  expect_lago_code(codes_inputs_err(outcome_type = 1), "not_one_string", "outcome_type")
  expect_lago_code(codes_inputs_err(outcome_type = c("a", "b")), "not_one_string", "outcome_type")
  expect_lago_code(codes_inputs_err(outcome_type = "count"), "unsupported_option", "outcome_type")
  expect_lago_code(codes_inputs_err(data = text_outcome), "column_not_numeric", "data")
  expect_lago_code(
    codes_inputs_err(input_data_structure = "center_level"),
    "center_level_continuous", "input_data_structure"
  )
  expect_lago_code(
    codes_inputs_err(input_data_structure = "center_level", outcome_name = "am", outcome_type = "binary"),
    "column_not_found", "data"
  )
  expect_lago_code(
    codes_inputs_err(
      data = with_prop, input_data_structure = "center_level", outcome_name = "am",
      outcome_type = "binary"
    ),
    "center_level_outcome_name", "outcome_name"
  )
  expect_lago_code(
    codes_inputs_err(outcome_name = "gear", outcome_type = "binary", intervention_components = c("cyl", "qsec")),
    "outcome_out_of_range", "data"
  )
  expect_lago_code(
    codes_inputs_err(
      data = bad_size, input_data_structure = "center_level", outcome_name = "proportion",
      outcome_type = "binary"
    ),
    "center_sample_size_invalid", "data"
  )
  expect_lago_code(codes_inputs_err(glm_family = 1), "not_one_string", "glm_family")
  expect_lago_code(codes_inputs_err(glm_family = "poisson"), "unsupported_option", "glm_family")
  expect_lago_code(codes_inputs_err(glm_family = "binomial"), "family_outcome_mismatch", "glm_family")
  expect_lago_code(codes_inputs_err(glm_family = "quasibinomial"), "outcome_out_of_range", "data")
  expect_lago_code(codes_inputs_err(link = 1), "not_one_string", "link")
  expect_lago_code(codes_inputs_err(link = "probit"), "unsupported_option", "link")
  expect_lago_code(codes_inputs_err(optimization_method = 1), "not_one_string", "optimization_method")
  expect_lago_code(codes_inputs_err(optimization_method = "foo"), "unsupported_option", "optimization_method")
})

test_that("refusals of weights, components, characteristics and covariates carry codes", {
  na_gear <- mtcars
  na_gear$gear <- NA_real_
  text_gear <- mtcars
  text_gear$gear <- as.character(mtcars$gear)
  na_wt <- mtcars
  na_wt$wt <- NA_real_

  expect_lago_code(codes_inputs_err(weights = "a"), "not_numeric", "weights")
  expect_lago_code(codes_inputs_err(weights = 1:3), "length_mismatch", "weights")
  expect_lago_code(codes_inputs_err(weights = rep(-1, 32)), "value_out_of_range", "weights")
  expect_lago_code(codes_inputs_err(intervention_components = 1), "not_character_vector", "intervention_components")
  expect_lago_code(
    codes_inputs_err(intervention_components = c("gear", "nope")),
    "column_not_found", "intervention_components"
  )
  expect_lago_code(
    codes_inputs_err(intervention_components = c("gear", "gear")),
    "column_listed_twice", "intervention_components"
  )
  expect_lago_code(codes_inputs_err(data = na_gear), "column_all_missing", "intervention_components")
  expect_lago_code(codes_inputs_err(data = text_gear), "column_not_numeric", "intervention_components")
  expect_lago_code(codes_inputs_err(center_characteristics = 1), "not_character_vector", "center_characteristics")
  expect_lago_code(codes_inputs_err(center_characteristics = "nope"), "column_not_found", "center_characteristics")
  expect_lago_code(
    codes_inputs_err(center_characteristics = "wt", center_characteristics_optimization_values = "a"),
    "not_numeric", "center_characteristics_optimization_values"
  )
  expect_lago_code(
    codes_inputs_err(center_characteristics = "wt", center_characteristics_optimization_values = c(1, 2)),
    "length_mismatch", "center_characteristics_optimization_values"
  )
  expect_lago_code(
    codes_inputs_err(center_characteristics = "wt", center_characteristics_optimization_values = NA_real_),
    "value_not_finite", "center_characteristics_optimization_values"
  )
  expect_lago_code(
    codes_inputs_err(
      center_characteristics = c("wt", "drat"),
      center_characteristics_optimization_values = c(a = 3, b = 3)
    ),
    "names_mismatch", "center_characteristics_optimization_values"
  )
  expect_lago_code(codes_inputs_err(additional_covariates = 1), "not_character_vector", "additional_covariates")
  expect_lago_code(codes_inputs_err(additional_covariates = "nope"), "column_not_found", "additional_covariates")
  expect_lago_code(
    codes_inputs_err(data = na_wt, additional_covariates = "wt"),
    "column_all_missing", "additional_covariates"
  )
})

test_that("refusals of center effects and center weights carry codes", {
  na_center <- mtcars
  na_center$center <- NA
  dc <- mtcars
  dc$center <- rep(1:4, 8)
  dl <- data.frame(
    center = rep(1:4, each = 2),
    proportion = c(0.2, 0.3, 0.4, 0.5, 0.3, 0.2, 0.4, 0.6),
    center_sample_size = c(10, 10, NA, NA, 10, 10, 10, 10),
    x = c(1, 2, 3, 4, 2, 3, 1, 4)
  )

  expect_lago_code(codes_inputs_err(include_center_effects = "yes"), "not_true_false", "include_center_effects")
  expect_lago_code(
    codes_inputs_err(
      include_center_effects = TRUE, center_characteristics = "wt",
      center_characteristics_optimization_values = 3
    ),
    "center_effects_with_characteristics", "include_center_effects"
  )
  expect_lago_code(codes_inputs_err(include_center_effects = TRUE), "column_not_found", "data")
  expect_lago_code(
    codes_inputs_err(data = na_center, include_center_effects = TRUE),
    "column_all_missing", "data"
  )
  expect_lago_code(
    codes_inputs_err(data = dc, center_weights_for_outcome_goal = rep(0.25, 4)),
    "center_effects_needed", "include_center_effects"
  )
  expect_lago_code(
    codes_inputs_err(data = dc, include_center_effects = TRUE, center_weights_for_outcome_goal = "a"),
    "not_numeric", "center_weights_for_outcome_goal"
  )
  expect_lago_code(
    codes_inputs_err(data = dc, include_center_effects = TRUE, center_weights_for_outcome_goal = c(0.5, 0.5)),
    "length_mismatch", "center_weights_for_outcome_goal"
  )
  expect_lago_code(
    codes_inputs_err(
      data = dc, include_center_effects = TRUE,
      center_weights_for_outcome_goal = c(a = 0.25, b = 0.25, c = 0.25, d = 0.25)
    ),
    "names_mismatch", "center_weights_for_outcome_goal"
  )
  expect_lago_code(
    codes_inputs_err(
      data = dc, include_center_effects = TRUE,
      center_weights_for_outcome_goal = c(0.5, 0.5, 0.5, 0.5)
    ),
    "weights_sum_not_one", "center_weights_for_outcome_goal"
  )
  expect_lago_code(
    codes_inputs_err(
      data = dl, input_data_structure = "center_level", outcome_name = "proportion",
      outcome_type = "binary", intervention_components = "x",
      intervention_lower_bounds = 0, intervention_upper_bounds = 10,
      outcome_goal = 0.6, cost_list_of_vectors = list(c(0, 1))
    ),
    "center_sample_size_invalid", "data"
  )
  expect_lago_code(
    codes_inputs_err(data = dc, include_center_effects = TRUE, center_effects_optimization_values = 1),
    "not_one_string", "center_effects_optimization_values"
  )
  expect_lago_code(
    codes_inputs_err(data = dc, include_center_effects = TRUE, center_effects_optimization_values = c("1", "2")),
    "not_one_string", "center_effects_optimization_values"
  )
  expect_lago_code(
    codes_inputs_err(data = dc, include_center_effects = TRUE, center_effects_optimization_values = "99"),
    "center_not_found", "center_effects_optimization_values"
  )

  expect_lago_code(
    codes_inputs_catch(LAGOtrials:::refuse_invalid_center_weights("a")),
    "not_numeric", "center_weights_for_outcome_goal"
  )
  expect_lago_code(
    codes_inputs_catch(LAGOtrials:::refuse_invalid_center_weights(c(NA, 1))),
    "value_not_finite", "center_weights_for_outcome_goal"
  )
  expect_lago_code(
    codes_inputs_catch(LAGOtrials:::refuse_invalid_center_weights(c(-1, 2))),
    "value_out_of_range", "center_weights_for_outcome_goal"
  )
})

test_that("refusals of time effects and interaction terms carry codes", {
  dp <- mtcars
  dp$period <- rep(1:2, 16)
  di <- mtcars
  di[["gear:qsec"]] <- di$gear * di$qsec
  di$cyl_text <- as.character(di$cyl)
  wrong <- di
  wrong[["gear:qsec"]][1] <- 999
  inter <- list(
    data = di, intervention_components = c("gear", "qsec", "gear:qsec"),
    cost_list_of_vectors = list(c(0, 4), c(4, 6))
  )
  inter_err <- function(...) do.call(codes_inputs_err, replace(inter, names(list(...)), list(...)))

  expect_lago_code(codes_inputs_err(include_time_effects = "yes"), "not_true_false", "include_time_effects")
  expect_lago_code(codes_inputs_err(include_time_effects = TRUE), "column_not_found", "data")
  expect_lago_code(
    codes_inputs_err(data = dp, include_time_effects = TRUE),
    "time_effect_value_invalid", "time_effect_optimization_value"
  )
  expect_lago_code(
    codes_inputs_err(include_interaction_terms = "yes"),
    "not_true_false", "include_interaction_terms"
  )
  expect_lago_code(
    codes_inputs_err(include_interaction_terms = TRUE),
    "interaction_terms_missing", "intervention_components"
  )
  expect_lago_code(inter_err(include_interaction_terms = TRUE), "main_components_missing", "main_components")
  expect_lago_code(
    inter_err(include_interaction_terms = TRUE, main_components = 1),
    "not_character_vector", "main_components"
  )
  expect_lago_code(
    inter_err(include_interaction_terms = TRUE, main_components = c("gear", "gear:qsec")),
    "interaction_in_main_components", "main_components"
  )
  expect_lago_code(
    inter_err(include_interaction_terms = TRUE, main_components = c("gear", "nope")),
    "column_not_found", "main_components"
  )
  expect_lago_code(
    inter_err(include_interaction_terms = TRUE, main_components = c("gear", "qsec", "cyl_text")),
    "column_not_numeric", "main_components"
  )
  expect_lago_code(
    inter_err(include_interaction_terms = TRUE, main_components = "gear"),
    "interaction_parts_not_main", "main_components"
  )
  expect_lago_code(inter_err(), "interaction_terms_off", "include_interaction_terms")
  expect_lago_code(
    inter_err(data = wrong, include_interaction_terms = TRUE, main_components = c("gear", "qsec")),
    "interaction_column_mismatch", "data"
  )
})

test_that("refusals of column names and model rows carry codes", {
  reserved <- mtcars
  names(reserved)[names(reserved) == "qsec"] <- "..1"
  spaced <- mtcars
  names(spaced)[names(spaced) == "qsec"] <- "my var"
  clash <- mtcars
  names(clash)[names(clash) == "qsec"] <- "cost"
  twice <- cbind(mtcars, gear = 1)
  no_rows <- mtcars
  no_rows$mpg[1:16] <- NA
  no_rows$gear[17:32] <- NA
  infinite <- mtcars
  infinite$qsec[1] <- Inf
  single <- mtcars
  single$one_text <- "a"

  expect_lago_code(
    codes_inputs_err(data = reserved, intervention_components = c("gear", "..1")),
    "column_name_invalid", "data"
  )
  expect_lago_code(
    codes_inputs_err(data = spaced, intervention_components = c("gear", "my var")),
    "column_name_invalid", "data"
  )
  expect_lago_code(
    codes_inputs_err(data = clash, intervention_components = c("gear", "cost")),
    "column_name_clash", "data"
  )
  expect_lago_code(
    codes_inputs_err(center_characteristics = "gear", center_characteristics_optimization_values = 4),
    "column_multiple_roles", NULL
  )
  expect_lago_code(codes_inputs_err(data = twice), "duplicate_data_columns", "data")
  expect_lago_code(codes_inputs_err(data = no_rows), "no_complete_rows", "data")
  expect_lago_code(codes_inputs_err(data = infinite), "column_infinite", "data")
  expect_lago_code(
    codes_inputs_err(data = single, additional_covariates = "one_text"),
    "column_single_value", "additional_covariates"
  )
  expect_lago_code(
    codes_inputs_err(
      data = single, center_characteristics = "one_text",
      center_characteristics_optimization_values = 1
    ),
    "column_single_value", "center_characteristics"
  )
})

test_that("refusals of bounds, costs and step sizes carry codes", {
  expect_lago_code(codes_inputs_err(intervention_lower_bounds = "a"), "not_numeric", "intervention_lower_bounds")
  expect_lago_code(codes_inputs_err(intervention_upper_bounds = "a"), "not_numeric", "intervention_upper_bounds")
  expect_lago_code(codes_inputs_err(intervention_lower_bounds = 0), "length_mismatch", "intervention_lower_bounds")
  expect_lago_code(codes_inputs_err(intervention_upper_bounds = 10), "length_mismatch", "intervention_upper_bounds")
  expect_lago_code(
    codes_inputs_err(intervention_lower_bounds = c(NA, 0)),
    "value_not_finite", "intervention_lower_bounds"
  )
  expect_lago_code(
    codes_inputs_err(intervention_upper_bounds = c(10, Inf)),
    "value_not_finite", "intervention_upper_bounds"
  )
  expect_lago_code(
    codes_inputs_err(intervention_lower_bounds = c(-1, 0)),
    "bounds_negative", "intervention_lower_bounds"
  )
  expect_lago_code(
    codes_inputs_err(intervention_lower_bounds = c(5, 0), intervention_upper_bounds = c(1, 350)),
    "bounds_order", "intervention_upper_bounds"
  )

  expect_lago_code(codes_inputs_err(unit_costs = "a", cost_list_of_vectors = NULL), "not_numeric", "unit_costs")
  expect_lago_code(
    codes_inputs_err(unit_costs = c(-1, 1), cost_list_of_vectors = NULL),
    "value_out_of_range", "unit_costs"
  )
  expect_lago_code(codes_inputs_err(unit_costs = 1, cost_list_of_vectors = NULL), "length_mismatch", "unit_costs")
  expect_lago_code(
    codes_inputs_err(unit_costs = c(1, 1), cost_list_of_vectors = NULL, default_cost_fxn_type = 1),
    "not_one_string", "default_cost_fxn_type"
  )
  expect_lago_code(
    codes_inputs_err(unit_costs = c(1, 1), cost_list_of_vectors = NULL, default_cost_fxn_type = "quadratic"),
    "unsupported_option", "default_cost_fxn_type"
  )
  expect_lago_code(
    codes_inputs_err(unit_costs = c(1, 1), cost_list_of_vectors = NULL, unit_cost_doses = "a"),
    "unit_cost_doses_invalid", "unit_cost_doses"
  )
  expect_lago_code(
    codes_inputs_err(unit_costs = c(1, 1), cost_list_of_vectors = NULL, unit_cost_doses = c(100, 1)),
    "value_outside_bounds", "unit_cost_doses"
  )
  expect_lago_code(codes_inputs_err(cost_list_of_vectors = "a"), "not_a_list", "cost_list_of_vectors")
  expect_lago_code(codes_inputs_err(cost_list_of_vectors = list("a", "b")), "not_numeric", "cost_list_of_vectors")
  expect_lago_code(
    codes_inputs_err(cost_list_of_vectors = list(numeric(0), 1)),
    "value_not_finite", "cost_list_of_vectors"
  )
  expect_lago_code(codes_inputs_err(cost_list_of_vectors = list(1)), "length_mismatch", "cost_list_of_vectors")
  expect_lago_code(codes_inputs_err(cost_list_of_vectors = NULL), "costs_missing", "unit_costs")

  expect_lago_code(
    codes_inputs_err(optimization_grid_search_step_size = "a"),
    "not_numeric", "optimization_grid_search_step_size"
  )
  expect_lago_code(
    codes_inputs_err(optimization_grid_search_step_size = 1),
    "length_mismatch", "optimization_grid_search_step_size"
  )
  expect_lago_code(
    codes_inputs_err(optimization_grid_search_step_size = c(0, 1)),
    "value_out_of_range", "optimization_grid_search_step_size"
  )
  expect_lago_code(
    codes_inputs_err(confidence_set_grid_step_size = "a"),
    "not_numeric", "confidence_set_grid_step_size"
  )
  expect_lago_code(
    codes_inputs_err(confidence_set_grid_step_size = 1),
    "length_mismatch", "confidence_set_grid_step_size"
  )
  expect_lago_code(
    codes_inputs_err(confidence_set_grid_step_size = c(0, 1)),
    "value_out_of_range", "confidence_set_grid_step_size"
  )
})

test_that("refusals of goals, alpha, shrinkage and previous recommendations carry codes", {
  expect_lago_code(codes_inputs_err(.null = "outcome_goal"), "goals_missing", "outcome_goal")
  expect_lago_code(codes_inputs_err(outcome_goal = "a"), "not_one_number", "outcome_goal")
  expect_lago_code(codes_inputs_err(outcome_goal_intention = 1), "not_one_string", "outcome_goal_intention")
  expect_lago_code(codes_inputs_err(outcome_goal_intention = "up"), "unsupported_option", "outcome_goal_intention")
  expect_lago_code(codes_inputs_err(include_confidence_set = "yes"), "not_true_false", "include_confidence_set")
  expect_lago_code(codes_inputs_err(confidence_set_alpha = "a"), "not_one_number", "confidence_set_alpha")
  expect_lago_code(codes_inputs_err(confidence_set_alpha = 2), "value_out_of_range", "confidence_set_alpha")
  expect_lago_code(
    codes_inputs_err(prev_recommended_interventions = "a"),
    "not_numeric", "prev_recommended_interventions"
  )
  expect_lago_code(
    codes_inputs_err(prev_recommended_interventions = 1),
    "length_mismatch", "prev_recommended_interventions"
  )
  expect_lago_code(
    codes_inputs_err(prev_recommended_interventions = c(NA, 1)),
    "value_not_finite", "prev_recommended_interventions"
  )
  expect_lago_code(
    codes_inputs_err(prev_recommended_interventions = c(100, 1)),
    "value_outside_bounds", "prev_recommended_interventions"
  )
  expect_lago_code(codes_inputs_err(shrinkage_threshold = "a"), "not_one_number", "shrinkage_threshold")
  expect_lago_code(codes_inputs_err(shrinkage_threshold = 2), "value_out_of_range", "shrinkage_threshold")
  expect_lago_code(codes_inputs_err(power_goal_approach = 1), "not_one_string", "power_goal_approach")
  expect_lago_code(codes_inputs_err(power_goal_approach = "foo"), "unsupported_option", "power_goal_approach")
})

test_that("refusals of the power goal carry codes", {
  dg <- mtcars
  dg$group <- ifelse(dg$vs == 1, "treatment", "control")
  dg$one_cluster <- 1
  bad_group <- dg
  bad_group$group[1] <- "x"
  one_arm <- dg
  one_arm$group <- "treatment"
  power <- list(
    data = dg, outcome_name = "am", outcome_type = "binary", outcome_goal = 0.6,
    power_goal = 0.8, num_centers_in_next_stage = 4,
    patients_per_center_in_next_stage = 10
  )
  power_err <- function(..., .null = character(0)) {
    do.call(codes_inputs_err, c(replace(power, names(list(...)), list(...)), list(.null = .null)))
  }

  expect_lago_code(codes_inputs_err(power_goal = "a"), "not_one_number", "power_goal")
  expect_lago_code(codes_inputs_err(power_goal = 2), "value_out_of_range", "power_goal")
  expect_lago_code(codes_inputs_err(power_goal = 0.8), "power_goal_needs_binary", "power_goal")
  expect_lago_code(
    power_err(outcome_goal = 0.1, outcome_goal_intention = "minimize"),
    "power_goal_with_minimize", "outcome_goal_intention"
  )
  expect_lago_code(power_err(data = mtcars), "column_not_found", "data")
  expect_lago_code(power_err(data = bad_group), "group_values_invalid", "data")
  expect_lago_code(power_err(data = one_arm), "group_arm_empty", "data")
  expect_lago_code(
    power_err(.null = "num_centers_in_next_stage"),
    "next_stage_missing", "num_centers_in_next_stage"
  )
  expect_lago_code(
    power_err(.null = "patients_per_center_in_next_stage"),
    "next_stage_missing", "patients_per_center_in_next_stage"
  )
  expect_lago_code(power_err(num_centers_in_next_stage = "a"), "not_numeric", "num_centers_in_next_stage")
  expect_lago_code(power_err(num_centers_in_next_stage = 2.5), "not_one_number", "num_centers_in_next_stage")
  expect_lago_code(
    power_err(patients_per_center_in_next_stage = 0),
    "value_out_of_range", "patients_per_center_in_next_stage"
  )
  expect_lago_code(power_err(num_centers_in_next_stage = 1), "value_out_of_range", "num_centers_in_next_stage")
  expect_lago_code(power_err(power_goal_cluster_id = 1), "not_one_string", "power_goal_cluster_id")
  expect_lago_code(power_err(power_goal_cluster_id = "nope"), "column_not_found", "power_goal_cluster_id")
  expect_lago_code(power_err(icc = "a"), "not_numeric", "icc")
  expect_lago_code(power_err(icc = c(0.1, 0.1, 0.1)), "length_mismatch", "icc")
  expect_lago_code(power_err(icc = 1), "value_out_of_range", "icc")
  expect_lago_code(power_err(icc = c(treatment = 0.1)), "names_mismatch", "icc")
  expect_lago_code(power_err(icc = 0.1), "cluster_id_missing", "power_goal_cluster_id")
  expect_lago_code(power_err(icc = 0.1, power_goal_cluster_id = "one_cluster"), "too_few_clusters", "icc")
})

test_that("missing center characteristic values get their own message", {
  e <- tryCatch(
    suppressWarnings(lago_optimization(
      data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
      intervention_components = c("gear", "qsec"), intervention_lower_bounds = c(3, 14),
      intervention_upper_bounds = c(5, 23), cost_list_of_vectors = list(c(0, 4), c(4, 6)),
      outcome_goal = 25, center_characteristics = "wt", quiet = TRUE
    )),
    lago_error = function(e) e
  )
  expect_identical(e$code, "center_characteristic_values_invalid")
  expect_match(conditionMessage(e), "is NULL", fixed = TRUE)
})

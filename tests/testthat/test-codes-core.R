# The refusals of the core computations are LAGO errors with a code, the
# argument to change and a fix.

core_err <- function(expr) {
  tryCatch(suppressWarnings(suppressMessages(expr)), error = function(e) e)
}

expect_core_code <- function(e, code, argument = NULL) {
  expect_s3_class(e, "lago_error")
  expect_identical(e$code, code)
  expect_identical(e$argument, argument)
  expect_true(is.character(e$fix) && length(e$fix) == 1 && nzchar(e$fix))
  expect_true(code %in% lago_error_codes()$code)
}

core_data <- function() {
  set.seed(4)
  d <- data.frame(
    center = rep(1:4, each = 60), period = rep(1:3, length.out = 240),
    x1 = stats::runif(240, 0, 10), x2 = stats::runif(240, 0, 5)
  )
  d$y <- 1 + 0.3 * d$x1 + 0.2 * d$x2 + 0.1 * d$center + stats::rnorm(240)
  d
}

core_cs_call <- function(...) {
  d <- core_data()
  m <- glm(y ~ x1 + x2, data = d)
  args <- list(
    predictors_data = d[c("x1", "x2")], intervention_components = c("x1", "x2"),
    outcome_data = d$y, fitted_model = m, link = "identity", outcome_goal = 4,
    outcome_type = "continuous", intervention_lower_bounds = c(0, 0),
    intervention_upper_bounds = c(10, 5), confidence_set_grid_step_size = c(2, 1),
    cost_list_of_vectors = list(c(0, 1), c(0, 1)), rec_int = c(5, 2)
  )
  dots <- list(...)
  args[names(dots)] <- dots
  core_err(do.call(get_confidence_set, args))
}

test_that("a direct get_confidence_set() call refuses bad values with codes", {
  expect_false(inherits(core_cs_call(), "error"))
  expect_core_code(core_cs_call(rec_int = c(1, NA)), "rec_int_invalid", "rec_int")
  expect_core_code(
    core_cs_call(cost_list_of_vectors = list(c(0, 1))),
    "cost_vectors_length", "cost_list_of_vectors"
  )
  expect_core_code(
    core_cs_call(cost_list_of_vectors = list(c(0, 1), c(0, NA))),
    "cost_vectors_not_finite", "cost_list_of_vectors"
  )
  expect_core_code(
    core_cs_call(intervention_upper_bounds = c(10, Inf)),
    "component_values_invalid", "intervention_upper_bounds"
  )
  expect_core_code(
    core_cs_call(intervention_lower_bounds = c(11, 0)),
    "bounds_order", "intervention_lower_bounds"
  )
  expect_core_code(
    core_cs_call(confidence_set_grid_step_size = c(0, 1)),
    "grid_step_not_positive", "confidence_set_grid_step_size"
  )
  expect_core_code(
    core_cs_call(confidence_set_alpha = 2), "alpha_out_of_range", "confidence_set_alpha"
  )
  expect_core_code(core_cs_call(outcome_goal = NA), "outcome_goal_invalid", "outcome_goal")
  expect_core_code(core_cs_call(link = "log"), "link_unsupported", "link")
  expect_core_code(core_cs_call(outcome_type = "count"), "outcome_type_invalid", "outcome_type")
})

test_that("center weights and center characteristic values are refused with codes", {
  d <- core_data()
  d$center <- factor(d$center)
  m <- glm(y ~ center + x1 + x2, data = d)
  pd <- d[c("center", "x1", "x2")]
  expect_core_code(
    core_cs_call(predictors_data = pd, fitted_model = m, include_center_effects = TRUE),
    "center_weights_length", "center_weights_for_outcome_goal"
  )
  expect_core_code(
    core_cs_call(
      predictors_data = pd, fitted_model = m, include_center_effects = TRUE,
      center_weights_for_outcome_goal = c(a = 0.25, b = 0.25, c = 0.25, d = 0.25)
    ),
    "center_weights_names", "center_weights_for_outcome_goal"
  )
  d$cc <- stats::runif(nrow(d))
  m2 <- glm(y ~ x1 + x2 + cc, data = d)
  pd2 <- d[c("x1", "x2", "cc")]
  expect_core_code(
    core_cs_call(
      predictors_data = pd2, fitted_model = m2, center_characteristics = "cc",
      center_characteristics_optimization_values = "a"
    ),
    "center_characteristic_values_invalid", "center_characteristics_optimization_values"
  )
  expect_core_code(
    core_cs_call(
      predictors_data = pd2, fitted_model = m2, center_characteristics = "cc",
      center_characteristics_optimization_values = NA_real_
    ),
    "center_characteristic_values_invalid", "center_characteristics_optimization_values"
  )
})

test_that("a model that does not fit the confidence set call is refused with codes", {
  d <- core_data()
  # no period term, but time effects asked for
  expect_core_code(
    core_cs_call(include_time_effects = TRUE, time_effect_optimization_value = 2),
    "time_effect_missing", "include_time_effects"
  )
  # a model with a predictor the call does not name
  d$x3 <- stats::runif(nrow(d))
  m3 <- glm(y ~ x1 + x2 + x3, data = d)
  expect_core_code(
    core_cs_call(fitted_model = m3), "model_predictor_mismatch", "fitted_model"
  )
  # an intervention component glm() could not estimate
  d2 <- d
  d2$x2 <- 2 * d2$x1
  m_na <- glm(y ~ x1 + x2, data = d2)
  expect_core_code(
    core_cs_call(fitted_model = m_na, predictors_data = d2[c("x1", "x2")]),
    "model_coef_na", "fitted_model"
  )
  # a center coded with sum contrasts
  d$center <- factor(d$center)
  m_sum <- glm(y ~ center + x1 + x2, data = d, contrasts = list(center = "contr.sum"))
  expect_core_code(
    core_cs_call(
      predictors_data = d[c("center", "x1", "x2")], fitted_model = m_sum,
      include_center_effects = TRUE, center_weights_for_outcome_goal = rep(0.25, 4)
    ),
    "model_contrasts", "fitted_model"
  )
})

test_that("the variance inputs of the confidence set are refused with codes", {
  d <- core_data()
  m <- glm(y ~ x1 + x2, data = d)
  expect_core_code(
    core_cs_call(cluster_id = list(d$center, d$period, d$center)),
    "cluster_id_too_many", "cluster_id"
  )
  expect_core_code(
    core_cs_call(cluster_id = c(NA, d$center[-1])), "cluster_id_missing", "cluster_id"
  )
  expect_core_code(
    core_cs_call(cluster_id = d$center[-1]), "cluster_id_length", "cluster_id"
  )
  expect_core_code(
    core_cs_call(cluster_id = d$center, outcome_data = d$y[-1]),
    "fitted_rows_mismatch", "predictors_data"
  )
  m_w <- m
  m_w$prior.weights <- rep(-1, nrow(d))
  expect_core_code(
    core_cs_call(cluster_id = d$center, fitted_model = m_w),
    "model_weights_invalid", "fitted_model"
  )
  set.seed(7)
  n <- 140
  dp <- data.frame(x1 = stats::runif(n, 0, 10), x2 = stats::runif(n, 1, 5))
  dp$y <- stats::rpois(n, 5 + 3 * dp$x1)
  mp <- glm(y ~ x1 + x2,
    data = dp, family = stats::quasipoisson(link = "identity"), start = c(5, 1, 0)
  )
  mp$weights[1] <- NA
  expect_core_code(
    core_cs_call(
      predictors_data = dp[c("x1", "x2")], outcome_data = dp$y, fitted_model = mp,
      cluster_id = sample(1:20, n, TRUE), outcome_goal = 20
    ),
    "model_weights_invalid", "fitted_model"
  )
  pd <- d[c("x1", "x2")]
  pd$x9 <- stats::runif(nrow(pd))
  expect_core_code(
    core_cs_call(predictors_data = pd), "predictors_data_columns", "predictors_data"
  )
})

test_that("the period and center characteristic helpers refuse with codes", {
  time_effect_indicator <- LAGOtrials:::time_effect_indicator
  d <- core_data()
  d$period <- factor(d$period)
  m <- glm(y ~ period + x1, data = d)
  dummies <- c("period2", "period3")
  expect_core_code(
    core_err(time_effect_indicator(m, dummies, c(1, 2))),
    "time_effect_value_invalid", "time_effect_optimization_value"
  )
  expect_core_code(
    core_err(time_effect_indicator(m, dummies, 9)),
    "time_effect_value_unknown", "time_effect_optimization_value"
  )
  expect_core_code(
    core_err(time_effect_indicator(m, "periodX", 2)),
    "time_effect_not_identified", "time_effect_optimization_value"
  )
  expect_core_code(
    core_err(LAGOtrials:::center_characteristic_coef_names(
      "cc", list(cc = c("ccb", "ccc"))
    )),
    "center_characteristic_levels", "center_characteristics"
  )
  nd <- data.frame(y = 1:3, g = addNA(factor(c("a", NA, "b"))))
  e <- core_err(LAGOtrials:::refuse_continuous_na_level(nd, "g", FALSE, FALSE))
  expect_core_code(e, "continuous_na_level", "data")
  expect_null(conditionCall(e))
})

test_that("center weights of centers the fit dropped are refused with codes", {
  d <- data.frame(
    center = factor(rep(c("a", "b", "c"), each = 10)), x1 = seq_len(30) / 3
  )
  d$y <- d$x1 + stats::rnorm(30)
  d$y[d$center == "c"] <- NA
  m <- glm(y ~ center + x1, data = d)
  align <- LAGOtrials:::align_center_weights_to_fit
  expect_core_code(core_err(align(c(0.5, 0.5), d, m)), "internal")
  expect_core_code(
    core_err(align(c(0, 0, 1), d, m, center_name = "c")),
    "center_not_fitted", "center_effects_optimization_values"
  )
  expect_core_code(
    core_err(align(c(0.4, 0.3, 0.3), d, m, user_weights = c(0.4, 0.3, 0.3))),
    "center_not_fitted", "center_weights_for_outcome_goal"
  )
})

test_that("the variance helpers refuse with codes", {
  d <- data.frame(x = c(1, 2), y = c(1, 3))
  m <- glm(y ~ x, data = d)
  X <- stats::model.matrix(m)
  expect_core_code(
    core_err(LAGOtrials:::continuous_vcov_raw(X, m, d$y, "identity")),
    "residual_df_nonpositive"
  )
  expect_core_code(
    core_err(LAGOtrials:::xtx_inverse(cbind(1, c(1, 1, 1)))), "design_singular"
  )
})

test_that("the recommended intervention steps refuse with codes", {
  d <- core_data()
  d$cc <- 2 * d$x1
  m <- glm(y ~ x1 + cc, data = d)
  expect_core_code(
    core_err(LAGOtrials:::rec_int_processor(
      data = d, model = m, center_characteristics = "cc", intervention_components = "x1"
    )),
    "center_characteristic_no_coef", "center_characteristics"
  )
  m2 <- glm(y ~ x1, data = d)
  expect_core_code(
    core_err(LAGOtrials:::rec_int_processor(
      data = d, model = m2, center_characteristics = NULL, intervention_components = "x1",
      include_center_effects = FALSE, include_time_effects = TRUE
    )),
    "time_effect_missing", "include_time_effects"
  )
  expect_core_code(
    core_err(LAGOtrials:::cost_fxn_calculator(0, 1, 1, "quartic")),
    "cost_fxn_type_invalid", "default_cost_fxn_type"
  )
  expect_core_code(
    core_err(LAGOtrials:::get_outcome(1, 0, c(0, 1), 1, 0, 0, "log")),
    "link_unsupported", "link"
  )
  expect_core_code(
    core_err(LAGOtrials:::flip_outcome_scale(0.5, "log")), "link_unsupported", "link"
  )
  restarts <- LAGOtrials:::refuse_if_all_restarts_failed
  expect_core_code(core_err(restarts(NA_real_, "x2")), "model_rank_deficient")
  expect_core_code(
    core_err(restarts(NA_real_)), "optimization_failed", "optimization_method"
  )
  grid <- LAGOtrials:::refuse_if_no_grid_outcome
  expect_core_code(core_err(grid(NA_real_, "x2")), "model_rank_deficient")
  expect_core_code(core_err(grid(NA_real_)), "grid_outcome_missing")
})

core_fit <- function(data, family = gaussian(), weights = NULL, ...) {
  core_err(LAGOtrials:::outcome_model_fitting(
    data = data, outcome_name = "y", family_object = family,
    intervention_components = c("x1", "x2"), weights = weights,
    center_characteristics = NULL, additional_covariates = NULL, ...
  ))
}

test_that("the outcome model fit refuses with codes", {
  d <- core_data()
  d$center <- factor(d$center)
  one <- d
  one$center <- factor("a")
  expect_core_code(
    core_fit(one, include_center_effects = TRUE), "effect_levels_too_few", "data"
  )
  none <- d
  none$x1 <- NA_real_
  expect_core_code(
    core_fit(none, include_center_effects = TRUE), "no_usable_rows", "data"
  )
  w <- ifelse(d$center == "1", 1, 0)
  expect_core_code(
    core_fit(d, weights = w, include_center_effects = TRUE),
    "effect_levels_too_few", "data"
  )
  part <- d
  part$x1[part$center != "1"] <- NA
  expect_core_code(
    core_fit(part, include_center_effects = TRUE), "effect_levels_too_few", "data"
  )
  expect_core_code(core_fit(d, weights = rep(0, nrow(d))), "weights_all_zero", "weights")
  cl <- data.frame(
    proportion = c(0.2, 0.4, 0.5, 0.7), x1 = 1:4, x2 = c(2, 1, 4, 3),
    center_sample_size = 0
  )
  expect_core_code(
    core_err(LAGOtrials:::outcome_model_fitting(
      data = cl, input_data_structure = "center_level", outcome_name = "y",
      family_object = quasibinomial(), intervention_components = c("x1", "x2"),
      weights = NULL, center_characteristics = NULL, additional_covariates = NULL
    )),
    "weights_all_zero", "data"
  )
  bad <- d
  bad$y <- "text"
  expect_core_code(core_fit(bad), "model_fit_failed")
  set.seed(1)
  sep <- data.frame(x1 = stats::runif(60, 0, 10), x2 = stats::runif(60, 0, 5))
  sep$y <- as.numeric(sep$x1 > 5)
  expect_core_code(core_fit(sep, binomial()), "model_not_converged")
  col <- d
  col$x2 <- 2 * col$x1
  expect_core_code(core_fit(col), "model_rank_deficient")
})

test_that("duplicate coefficient names and an unusable na.action are refused with codes", {
  set.seed(3)
  d <- data.frame(
    y = stats::rnorm(12), visit = factor(rep(1:3, 4)), visit2 = stats::runif(12)
  )
  m <- glm(y ~ visit + visit2, data = d)
  expect_core_code(
    core_err(LAGOtrials:::refuse_duplicate_coef_names(m)), "coef_names_duplicated", "data"
  )
  old <- options(na.action = "na.fail")
  on.exit(options(old))
  e <- core_err(LAGOtrials:::refuse_unusable_na_action(data.frame(a = c(1, NA))))
  options(old)
  expect_core_code(e, "na_action_unusable")
})

test_that("the power goal and the quiet flag refuse with codes", {
  d <- data.frame(
    y = c(0, 1, 0, 1), group = c("control", "control", "control", "control"),
    x1 = 1:4
  )
  pw <- function(data, ...) {
    core_err(LAGOtrials:::get_power_desired_outcome(
      data = data, intervention_components_coeff = c(0, 0.1), power_goal = 0.8,
      power_goal_approach = "unconditional", num_centers_in_next_stage = 4,
      patients_per_center_in_next_stage = 20, outcome_name = "y", ...
    ))
  }
  expect_core_code(pw(d), "power_arm_empty", "data")
  d$group <- rep(c("control", "treatment"), 2)
  expect_core_code(pw(d, icc = 0.1), "power_cluster_id_needed", "power_goal_cluster_id")
  expect_core_code(
    core_err(lago_optimization(data = core_data(), outcome_name = "y", quiet = "yes")),
    "quiet_invalid", "quiet"
  )
})

# Checks for the defects the reviews of the page found, so they stay fixed.

test_that("HC2 and CR2 with Bell-McCaffrey df match clubSandwich", {
  # CI sets LAGO_REQUIRE_CLUBSANDWICH, so there this check cannot be skipped
  if (nzchar(Sys.getenv("LAGO_REQUIRE_CLUBSANDWICH"))) {
    expect_true(requireNamespace("clubSandwich", quietly = TRUE))
  }
  skip_if_not_installed("clubSandwich")
  set.seed(3)
  d <- data.frame(period = rep(1:2, c(8, 12)), group = rep(c("control", "treatment"), 10), y = rnorm(20))
  d$y[d$period == 2] <- d$y[d$period == 2] * 3
  mine <- sim_test_center_means(d, "y")
  d$arm <- as.numeric(d$group == "treatment")
  fit <- stats::lm(y ~ arm + factor(period), d)
  cs <- clubSandwich::coef_test(fit, vcov = "CR2", cluster = seq_len(nrow(d)), test = "Satterthwaite")
  expect_equal(mine$statistic, cs$tstat[cs$Coef == "arm"], tolerance = 1e-6)
  expect_equal(mine$df, cs$df_Satt[cs$Coef == "arm"], tolerance = 1e-6)

  truth <- sim_truth("binary", 0.4, c(a = 0.3, b = 0.2), icc = 0.05)
  design <- sim_design(2, c(10, 20), c(50, 100), 0.5, delivery_sd = 0.3,
                       stage1 = data.frame(a = c(1, 2, 0), b = c(0, 1, 2), n_centers = c(2, 2, 1)))
  draws <- lapply(1:2, function(k) sim_draw_stage(truth, design, 5, 1, k))
  data <- rbind(
    sim_stage_data(truth, design, draws[[1]], 1, sim_planned(design, 1, draws[[1]], NULL, c("a", "b"))),
    sim_stage_data(truth, design, draws[[2]], 2, sim_planned(design, 2, draws[[2]], c(a = 1.5, b = 1), c("a", "b")))
  )
  mine <- sim_fit_components(data, c("a", "b"), NULL, TRUE, "binary")
  n <- data$center_sample_size
  data$ev <- round(data$proportion * n)
  g <- stats::glm(cbind(ev, n - ev) ~ a + b + factor(period), stats::binomial(), data)
  cs <- clubSandwich::coef_test(g, vcov = "CR2", cluster = seq_len(nrow(data)), test = "Satterthwaite")
  # clubSandwich takes the working weights of the glm's last iteration, so
  # the two differ in the sixth digit
  expect_equal(unname(mine$se_cr2), cs$SE[match(c("a", "b"), cs$Coef)], tolerance = 1e-4)
  expect_equal(unname(mine$df_cr2), cs$df_Satt[match(c("a", "b"), cs$Coef)], tolerance = 1e-4)

  truth <- sim_truth("continuous", 0, c(a = 1, b = 0.5), icc = 0.05, residual_sd = 4)
  draws <- lapply(1:2, function(k) sim_draw_stage(truth, design, 5, 1, k))
  data <- rbind(
    sim_stage_data(truth, design, draws[[1]], 1, sim_planned(design, 1, draws[[1]], NULL, c("a", "b"))),
    sim_stage_data(truth, design, draws[[2]], 2, sim_planned(design, 2, draws[[2]], c(a = 1.5, b = 1), c("a", "b")))
  )
  centers <- sim_center_table(data, c("a", "b"), NULL, "continuous")
  mine <- sim_fit_components(centers, c("a", "b"), NULL, TRUE, "continuous")
  l <- stats::lm(y ~ a + b + factor(period), centers, weights = center_sample_size)
  v <- clubSandwich::vcovCR(l, cluster = seq_len(nrow(centers)), type = "CR2", inverse_var = TRUE)
  cs <- clubSandwich::coef_test(l, vcov = v, test = "Satterthwaite")
  expect_equal(unname(mine$se_cr2), cs$SE[match(c("a", "b"), cs$Coef)], tolerance = 1e-6)
  expect_equal(unname(mine$df_cr2), cs$df_Satt[match(c("a", "b"), cs$Coef)], tolerance = 1e-6)
})

test_that("the primary test keeps its level when the variance changes across stages", {
  # 20 + 20 centers, few patients and an even split in stage 1, many patients
  # and few controls in stage 2: the pooled-variance t test gave about 4.9%
  truth <- sim_null_truth(sim_truth("binary", 0.3, c(a = 0.5)))
  design <- sim_design(2, 20, c(20, 500), c(0.5, 0.1), stage1 = c(a = 1))
  reject <- vapply(seq_len(1500), function(r) {
    d <- do.call(rbind, lapply(1:2, function(k) {
      dr <- sim_draw_stage(truth, design, 13, r, k)
      sim_stage_data(truth, design, dr, k, sim_planned(design, k, dr, if (k == 1) NULL else c(a = 1), "a"))
    }))
    isTRUE(sim_test_center_means(d, "proportion")$reject)
  }, logical(1))
  # level 2.5%; 3 MC standard errors above it is about 3.7%
  expect_lt(mean(reject), 0.037)
})

test_that("with a trend, a large trial's final package reaches the goal at the level it is graded at", {
  truth <- sim_truth("binary", 0.5, c(a = log(1.5)), period_effects = c(0, log(1.5)))
  design <- sim_design(2, 40, 200, 0.5, stage1 = c(a = 1), adjust_period = TRUE)
  settings <- sim_settings(0, 6, list(c(0, 1)), 0.8)
  runs <- sim_run(truth, design, settings, 12, seed = 4)
  s <- sim_summarize(runs, truth, design, settings)
  final <- s$recommendations[s$recommendations$recommendation == "Final package (LAGO)", ]
  # graded at the stage-1 level the recommendation aims for, it is on target
  # (graded at another level, as before the fix, it was 0.73 and never reached the goal)
  expect_equal(final$outcome_mean, 0.8, tolerance = 0.02)
  expect_gt(final$reach_goal, 0)
})

test_that("the fixed design gives leftover centers to every stage-1 group, whatever the order of the lines", {
  cells <- data.frame(x1 = c(1, 0, 1), x2 = c(0, 4, 4), n_centers = 1)
  truth <- p3_truth()
  got <- function(cells) {
    design <- sim_design(2, c(4, 4), 40, c(0.25, 0.5), stage1 = cells)
    t(vapply(seq_len(300), function(r) {
      dr <- sim_draw_stage(truth, design, 1, r, 2)
      planned <- sim_planned_fixed(design, 2, dr, c("x1", "x2"))
      c(nrow(planned), any(planned[, "x1"] == 1 & planned[, "x2"] == 4))
    }, numeric(2)))
  }
  forward <- got(cells)
  backward <- got(cells[3:1, ])
  expect_true(all(forward[, 1] == 2))
  # each of 3 groups is left out a third of the time, so (1, 4) is in 2/3 of runs
  expect_equal(mean(forward[, 2]), 2 / 3, tolerance = 0.08)
  expect_equal(mean(backward[, 2]), 2 / 3, tolerance = 0.08)
})

test_that("seeds and null runs do not share random streams", {
  seeds <- c(
    sim_stream_seed(1, 1000000L + 1, 1), sim_stream_seed(102, 4, 1),
    sim_stream_seed(1, 9903, 1), sim_stream_seed(2, 1, 1)
  )
  expect_equal(anyDuplicated(seeds), 0)
  all_seeds <- outer(1:50, 1:200, Vectorize(function(s, r) sim_stream_seed(s, r, 1)))
  expect_equal(anyDuplicated(as.vector(all_seeds)), 0)
})

test_that("the checks refuse settings that make every recommendation fail", {
  truth <- sim_truth("binary", 0.5, c(a = 0.3), characteristic = list(name = "characteristic", mean = 0, sd = 0, effect = 0.2))
  design <- sim_design(2, 10, 50, 0.5, stage1 = c(a = 1))
  settings <- sim_settings(0, 3, list(c(0, 1)), 0.6)
  expect_match(sim_check(truth, design, settings)$errors, "SD must be above 0", all = FALSE)
  icc_truth <- sim_truth("binary", 0.525, c(x1 = 0.3, x2 = 0.15), icc = 0.05)
  pg <- modifyList(p3_settings(), list(power_goal = 0.9))
  expect_match(sim_check(icc_truth, p3_design(), pg)$errors, "at least 2 control and 2 intervention", all = FALSE)
  odd <- sim_design(2, 4, 40, c(0.25, 0.5), stage1 = data.frame(x1 = c(1, 0), x2 = c(0, 4), n_centers = c(1.5, 1.5)))
  expect_match(sim_check(p3_truth(), odd, p3_settings())$errors, "whole number", all = FALSE)
  conf <- sim_design(2, 4, 40, c(0.25, 0.5), stage1 = p3_design()$stage1, delivery_sd = 0.2, confounding = 1.5)
  expect_match(sim_check(p3_truth(), conf, p3_settings())$errors, "between 0 and 0.9", all = FALSE)
})

test_that("the too high flag is rare for a valid test and clear for a broken one", {
  runs_of <- function(rate, n) {
    k <- round(rate * n)
    data.frame(null = TRUE, lago_primary = rep(c(TRUE, FALSE), c(k, n - k)), fixed_primary = FALSE,
               lago_cr2 = FALSE, fixed_cr2 = FALSE, lago_naive = FALSE, fixed_naive = FALSE,
               lago_wald_model = FALSE, fixed_wald_model = FALSE)
  }
  at_level <- sim_summary_tests(runs_of(0.035, 200))
  expect_false(any(at_level$too_high))
  broken <- sim_summary_tests(runs_of(0.12, 200))
  expect_true(broken$too_high[broken$what == "Center-level test (primary)" & broken$design == "LAGO"])
})

test_that("the warnings table keeps decimals in a warning", {
  runs <- data.frame(warnings = c("The following intervention component(s) do not have a statistically significant association with the outcome (p > 0.05):\nx1", ""))
  w <- sim_summary_warnings(runs)
  expect_match(w$warning, "(p > 0.05)", fixed = TRUE)
})

test_that("P(success) is shown at the margin asked for and at a few others", {
  truth <- p3_truth()
  runs <- sim_run(truth, p3_design(), p3_settings(), 3, seed = 2)
  s <- sim_summary_success(runs, truth, p3_settings(), 0.03)
  expect_setequal(unique(s$margin), c(0, 0.01, 0.02, 0.03, 0.05))
  expect_true(all(s$chosen[s$margin == 0.03]))
  lago <- s[s$design == "LAGO", ]
  expect_true(all(diff(lago$estimate[order(lago$margin)]) >= 0))
})

test_that("the paper's comparator repeats stage 1, on the same order of centers", {
  cells <- data.frame(x1 = c(1, 0, 1), x2 = c(0, 4, 4), n_centers = 1)
  design <- sim_design(2, c(4, 4), 40, c(0.25, 0.5), stage1 = cells, fixed_comparator = "repeat_stage1")
  expect_equal(sim_fixed_controls(design, 2), 1L)
  dr <- sim_draw_stage(p3_truth(), design, 1, 1, 2)
  planned <- sim_planned_fixed(design, 2, modifyList(dr, list(control = sort(dr$order[1]))), c("x1", "x2"))
  expect_equal(nrow(planned), 3)
  expect_setequal(paste(planned[, 1], planned[, 2]), c("1 0", "0 4", "1 4"))
  # LAGO's 2 controls include the fixed design's 1
  expect_true(dr$order[1] %in% dr$control)
  expect_length(sim_check(p3_truth(), design, p3_settings())$warnings, 0)
})

test_that("the primary test is chosen from the design, and the pooled t matches lm", {
  expect_equal(sim_primary_method(c(0.25, 0.5), c(40, 40)), "pooled")
  expect_equal(sim_primary_method(c(0.5, 0.5), c(20, 500)), "pooled")
  expect_equal(sim_primary_method(c(0.5, 0.1), c(20, 500)), "hc2")
  repeat_design <- sim_design(2, 4, 40, c(0.25, 0.5), stage1 = p3_design()$stage1, fixed_comparator = "repeat_stage1")
  expect_equal(sim_fixed_fractions(repeat_design), c(0.25, 0.25))
  set.seed(4)
  d <- data.frame(period = rep(1:2, each = 6), group = rep(c("control", "treatment", "treatment"), 4), y = rnorm(12))
  mine <- sim_test_center_means(d, "y", "pooled")
  d$arm <- as.numeric(d$group == "treatment")
  fit <- summary(stats::lm(y ~ arm + factor(period), d))
  expect_equal(mine$statistic, fit$coefficients["arm", "t value"], tolerance = 1e-10)
  expect_equal(mine$df, fit$df[2])
})

test_that("the checks warn about an unadjusted trend and cap the centers", {
  trend <- sim_truth("binary", 0.5, c(a = 0.3), period_effects = c(0, 0.4))
  settings <- sim_settings(0, 3, list(c(0, 1)), 0.6)
  plain <- sim_design(2, 10, 50, 0.5, stage1 = c(a = 1))
  expect_match(sim_check(trend, plain, settings)$warnings, "does not adjust for stage", all = FALSE)
  adjusted <- sim_design(2, 10, 50, 0.5, stage1 = c(a = 1), adjust_period = TRUE)
  expect_false(any(grepl("does not adjust", sim_check(trend, adjusted, settings)$warnings)))
  big <- sim_design(2, 250, 50, 0.5, stage1 = c(a = 1))
  expect_match(sim_check(trend, big, settings)$errors, "up to 400 centers", all = FALSE)
})

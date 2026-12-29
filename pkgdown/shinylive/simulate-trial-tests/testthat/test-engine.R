# Tests of the simulation engine of the experimental page. They run natively,
# with the LAGOtrials package installed, by run-tests.R. helper-p3.R has the P3 design.

test_that("the integration grid gives the moments of a standard normal", {
  expect_equal(sum(sim_nodes$w), 1)
  expect_equal(sum(sim_nodes$w * sim_nodes$z^2), 1)
  expect_equal(sum(sim_nodes$w * sim_nodes$z^4), 3)
})

test_that("the marginal outcome averages over the center effects and inverts", {
  set.seed(1)
  b <- rnorm(4e5, 0, 0.8)
  expect_equal(sim_marginal(0.4, 0.8, "binary"), mean(plogis(0.4 + b)), tolerance = 2e-3)
  expect_equal(sim_marginal(sim_marginal_inverse(0.3, 0.8, "binary"), 0.8, "binary"), 0.3)
  expect_identical(sim_marginal(1.5, 2, "continuous"), 1.5)
})

test_that("the ICC on each scale gives the sd of the center effects", {
  # latent: sigma^2 / (sigma^2 + pi^2 / 3) = icc
  s <- sim_sigma_from_icc(0.1, "binary", "latent", 0.5, NULL)
  expect_equal(s^2 / (s^2 + pi^2 / 3), 0.1)
  # outcome scale: the variance of the centers' rates over p(1 - p)
  s <- sim_sigma_from_icc(0.05, "binary", "outcome", 0.3, NULL)
  expect_equal(sim_icc_outcome(s, 0.3), 0.05, tolerance = 1e-8)
  # continuous: sigma_b^2 / (sigma_b^2 + sigma_e^2) = icc
  s <- sim_sigma_from_icc(0.2, "continuous", "outcome", 0, 2)
  expect_equal(s^2 / (s^2 + 4), 0.2)
})

test_that("the control outcome is marginal at the mean characteristic by default", {
  truth <- sim_truth("binary", 0.4, c(a = 0.2), characteristic = list(name = "z", mean = 2, sd = 1, effect = -0.3), icc = 0.05)
  expect_equal(sim_true_outcome(truth, matrix(0, 1, 1), 2), 0.4)
  cond <- sim_truth("binary", 0.4, c(a = 0.2), control_outcome_scale = "conditional", icc = 0.05)
  expect_equal(plogis(sim_eta(cond, matrix(0, 1, 1))), 0.4)
})

test_that("the truth card gives the outcomes of the power goal paper", {
  card <- sim_truth_card(p3_truth(), p3_design(), p3_settings())
  expect_equal(round(card$outcomes$marginal[1:4], 3), c(0.525, 0.599, 0.668, 0.731))
})

test_that("the oracle finds the optimum of the paper, and the greedy one for linear costs", {
  o <- sim_oracle(p3_truth(), p3_settings())
  expect_true(o$reachable)
  expect_equal(unname(o$x), c(0.5, 4), tolerance = 0.03)
  # P3 Scenario 1b: linear cost x1 + 4 x2, goal 0.7455, optimum (3.25, 0)
  lin <- sim_settings(c(0, 0), c(4, 8), list(c(0, 1), c(0, 4)), 0.7455)
  o <- sim_oracle(p3_truth(), lin)
  expect_equal(unname(o$x), c(3.25, 0), tolerance = 1e-3)
  expect_true(o$unique)
  # the grid agrees with the greedy solution
  grid <- sim_oracle(p3_truth(), modifyList(lin, list(costs = list(c(0, 1, 0, 1e-12), c(0, 4)))))
  expect_equal(unname(grid$x), c(3.25, 0), tolerance = 0.02)
  # an unreachable goal gives no optimum
  far <- sim_oracle(p3_truth(), modifyList(lin, list(outcome_goal = 0.99)))
  expect_false(far$reachable)
  expect_true(all(is.na(far$x)))
})

test_that("the checks refuse a stage 1 that cannot tell the components apart", {
  one <- sim_design(2, 10, 50, 0.5, stage1 = c(x1 = 1, x2 = 4))
  chk <- sim_check(p3_truth(), one, p3_settings())
  expect_match(chk$errors, "cannot tell the 2 components apart", all = FALSE)
  noisy <- sim_design(2, 10, 50, 0.5, stage1 = c(x1 = 1, x2 = 4), delivery_sd = 0.2)
  chk <- sim_check(p3_truth(), noisy, p3_settings())
  expect_length(chk$errors, 0)
  expect_match(chk$warnings, "only the delivery variation", all = FALSE)
  expect_length(sim_check(p3_truth(), p3_design(), p3_settings())$errors, 0)
})

test_that("the checks catch counts that do not add up and stages without controls", {
  bad <- sim_design(2, 4, 40, 0.25, stage1 = data.frame(x1 = c(1, 0), x2 = c(0, 4), n_centers = 1))
  expect_match(sim_check(p3_truth(), bad, p3_settings())$errors, "Make the counts add up", all = FALSE)
  none <- sim_design(2, 4, 40, 0, stage1 = c(x1 = 1, x2 = 4))
  expect_match(sim_check(p3_truth(), none, p3_settings())$errors, "at least one control center", all = FALSE)
  pg <- modifyList(p3_settings(), list(power_goal = 0.8))
  uneven <- sim_design(2, 4, 40, 0.25, stage1 = data.frame(x1 = c(1, 0, 1), x2 = c(0, 4, 4), n_centers = 1))
  expect_match(sim_check(p3_truth(), uneven, pg)$warnings, "splits its centers evenly", all = FALSE)
  # the default P3 design only warns that the fixed design splits stage 2 unevenly
  expect_false(any(grepl("power goal", sim_check(p3_truth(), p3_design(), pg)$warnings)))
  expect_match(sim_check(p3_truth(), p3_design(), pg)$warnings, "leftover centers", all = FALSE)
})

test_that("a stage's data depend only on its own draws, and the fixed design shares them", {
  truth <- p3_truth()
  design <- p3_design()
  a <- sim_draw_stage(truth, design, 7, 3, 1)
  b <- sim_draw_stage(truth, design, 7, 3, 1)
  expect_identical(a, b)
  expect_false(identical(a$patient, sim_draw_stage(truth, design, 7, 3, 2)$patient))
  # the caller's random numbers are left as they were
  set.seed(42)
  before <- .Random.seed
  sim_draw_stage(truth, design, 7, 3, 1)
  expect_identical(.Random.seed, before)
})

test_that("the delivered package follows the plan, its noise, and the limits", {
  truth <- p3_truth()
  design <- sim_design(2, 6, 10, 0.5, stage1 = c(x1 = 1, x2 = 0), delivery_sd = c(0.5, 0.5), delivery_max = c(1.2, Inf))
  draws <- sim_draw_stage(truth, design, 1, 1, 1)
  planned <- sim_planned(design, 1, draws, NULL, c("x1", "x2"))
  d <- sim_stage_data(truth, design, draws, 1, planned)
  treat <- d$group == "treatment"
  expect_true(all(d$x1[!treat] == 0 & d$x2[!treat] == 0))
  # a component planned at 0 is not delivered
  expect_true(all(d$x2 == 0))
  expect_true(all(d$x1[treat] >= 0 & d$x1[treat] <= 1.2))
  expect_false(all(d$x1[treat] == 1))
})

test_that("the generator gives the true marginal rate in a large sample", {
  truth <- sim_truth("binary", 0.3, c(x1 = 0.5), icc = 0.05)
  design <- sim_design(2, 2000, 50, 0.5, stage1 = c(x1 = 1))
  # 5 seeds, so the mean rate has an MC standard error of about 0.0024
  rates <- t(vapply(1:5, function(seed) {
    dr <- sim_draw_stage(truth, design, seed, 1, 1)
    dd <- sim_stage_data(truth, design, dr, 1, sim_planned(design, 1, dr, NULL, "x1"))
    c(mean(dd$proportion[dd$group == "control"]), mean(dd$proportion[dd$group == "treatment"]))
  }, numeric(2)))
  expect_equal(mean(rates[, 1]), 0.3, tolerance = 0.02)
  expect_equal(mean(rates[, 2]), sim_true_outcome(truth, matrix(1, 1, 1)), tolerance = 0.02)
  draws <- sim_draw_stage(truth, design, 1, 1, 1)
  d <- sim_stage_data(truth, design, draws, 1, sim_planned(design, 1, draws, NULL, "x1"))
  # the centers' rates spread as the ICC says
  rates <- d$proportion[d$group == "control"]
  between <- var(rates) - mean(rates * (1 - rates)) / 49
  # 2000 centers estimate it to within about 4% of its value
  expect_equal(between / (0.3 * 0.7), 0.05, tolerance = 0.15)
})

test_that("the center-level test and the CR2 test behave on simple data", {
  centers <- data.frame(period = rep(1:2, each = 6), group = rep(rep(c("control", "treatment"), each = 3), 2),
                        y = c(1, 2, 3, 5, 6, 7, 1.5, 2.5, 3.5, 5.5, 6.5, 7.5))
  t <- sim_test_center_means(centers, "y")
  expect_equal(t$estimate, 4)
  expect_equal(t$df, 12 - 2 - 1)
  expect_true(t$reject)
  # CR2 with one row per cluster in a linear model: the HC2 sandwich
  set.seed(3)
  cen <- data.frame(x = runif(30), center_sample_size = 1, period = 1, group = "treatment")
  cen$y <- 1 + 2 * cen$x + rnorm(30)
  fit <- sim_fit_components(cen, "x", NULL, FALSE, "continuous")
  lmfit <- lm(y ~ x, data = cen)
  h <- hatvalues(lmfit)
  X <- model.matrix(lmfit)
  bread <- solve(crossprod(X))
  hc2 <- bread %*% crossprod(X * (resid(lmfit) / sqrt(1 - h))) %*% bread
  expect_equal(unname(fit$se_cr2), sqrt(hc2[2, 2]))
})

test_that("a short run gives a row per replicate, the same each time", {
  truth <- p3_truth()
  design <- p3_design()
  settings <- p3_settings()
  runs <- sim_run(truth, design, settings, 3, seed = 5)
  expect_identical(nrow(runs), 3L)
  expect_identical(sim_run(truth, design, settings, 3, seed = 5), runs)
  # adding runs later gives the same replicates as one run
  more <- rbind(sim_run(truth, design, settings, 2, seed = 5), sim_run(truth, design, settings, 1, seed = 5, from = 3))
  expect_identical(more, runs)
  null <- sim_run(truth, design, settings, 2, seed = 5, null = TRUE)
  s <- sim_summarize(rbind(runs, null), truth, design, settings)
  expect_setequal(unique(s$tests$measure), c("Power", "Type I error"))
  expect_identical(s$n_runs, 3L)
  expect_identical(s$n_null, 2L)
  expect_true(all(c("Stage 2 package (LAGO)", "Final package (LAGO)", "Final package (fixed design)") %in% s$recommendations$recommendation))
})

test_that("a continuous outcome runs end to end", {
  truth <- sim_truth("continuous", 10, c(a = 1, b = 0.5), residual_sd = 3, icc = 0.05)
  design <- sim_design(2, 8, 20, 0.5, stage1 = data.frame(a = c(1, 0, 1, 2), b = c(0, 2, 2, 1), n_centers = 1))
  settings <- sim_settings(c(0, 0), c(3, 4), list(c(0, 2), c(0, 3)), 12)
  expect_length(sim_check(truth, design, settings)$errors, 0)
  runs <- sim_run(truth, design, settings, 2, seed = 2)
  expect_true(all(!is.na(runs$lago_final_a)))
  expect_true(all(is.logical(runs$lago_naive)))
})

test_that("Monte Carlo errors are the usual ones", {
  expect_equal(sim_share(c(TRUE, FALSE, TRUE, NA))[["estimate"]], 0.5)
  expect_equal(sim_share(rep(c(TRUE, FALSE), 50))[["mcse"]], 0.05)
  expect_equal(sim_mean(c(1, 2, 3, NA))[["mcse"]], 1 / sqrt(3))
})

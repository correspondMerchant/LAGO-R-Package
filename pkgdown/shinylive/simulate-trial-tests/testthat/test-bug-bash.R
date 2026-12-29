# Checks for the defects a bug bash of the page found, so they stay fixed.
# app_page() loads the page itself, for the checks of its settings and texts.

app_page <- function() {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  e <- new.env(parent = globalenv())
  suppressPackageStartupMessages(sys.source(file.path(app_dir, "app.R"), envir = e, chdir = TRUE))
  e
}

test_that("the ICC and the marginal rate are right for steep curves and rates near 0 and 1", {
  exact_mean <- function(eta, s) {
    stats::integrate(function(z) stats::plogis(eta + s * z) * stats::dnorm(z), -12, 12, subdivisions = 2000L, rel.tol = 1e-9)$value
  }
  for (rate in c(0.005, 0.02, 0.5, 0.98)) {
    for (icc in c(0.01, 0.3, 0.9)) {
      s <- sim_sigma_from_icc(icc, "binary", "outcome", rate, NULL)
      eta <- sim_marginal_inverse(rate, s, "binary")
      expect_equal(exact_mean(eta, s), rate, tolerance = 1e-3)
      spread <- stats::integrate(function(z) (stats::plogis(eta + s * z) - rate)^2 * stats::dnorm(z), -12, 12,
                                 subdivisions = 2000L)$value
      expect_equal(spread / (rate * (1 - rate)), icc, tolerance = 0.01)
    }
  }
})

test_that("a component the optimizer leaves at almost 0 is 0", {
  settings <- sim_settings(c(0, 0), c(2, 8), list(c(5, 1), c(0, 1)), 0.7)
  home <- environment(sim_recommend)
  old <- get("sim_lago_optimization", envir = home)
  on.exit(assign("sim_lago_optimization", old, envir = home))
  assign("sim_lago_optimization", function() function(...) list(rec_int = c(1e-9, 3)), envir = home)
  truth <- p3_truth()
  design <- p3_design()
  draw <- sim_draw_stage(truth, design, 1, 1, 1)
  data <- sim_stage_data(truth, design, draw, 1, sim_planned(design, 1, draw, NULL, truth$components))
  rec <- sim_recommend(data, truth, design, settings, 1, c(x1 = 1, x2 = 4), next_stage = TRUE)
  expect_identical(rec$rec, c(x1 = 0, x2 = 3))
})

test_that("a perfect split of the arms is an effect, and equal arms are not", {
  centers <- data.frame(center = 1:8, period = rep(1:2, each = 4), group = rep(c("control", "treatment"), 4),
                        proportion = rep(c(0, 1), 4), center_sample_size = 40)
  for (method in c("pooled", "hc2")) {
    expect_true(sim_test_center_means(centers, "proportion", method)$reject)
    # splits like this one leave rounding noise in the fit, which looked like an effect
    same <- data.frame(period = rep(1:2, c(9, 10)), group = rep(c("control", "treatment", "control", "treatment"), c(2, 7, 7, 3)),
                       proportion = 1, center_sample_size = 40)
    expect_false(sim_test_center_means(same, "proportion", method)$reject)
  }
  expect_true(sim_test_two_arm(centers, "proportion", "binary")$reject)
  expect_false(sim_test_two_arm(transform(centers, proportion = 1), "proportion", "binary")$reject)
})

test_that("the oracle is close to the true optimum", {
  coarse <- sim_oracle(p3_truth(), p3_settings())
  fine <- sim_oracle(p3_truth(), p3_settings(), grid_points = 1501)
  expect_equal(coarse$cost, fine$cost, tolerance = 1e-5)
  expect_lte(coarse$cost, fine$cost + 1e-3)
})

test_that("the primary test follows the real share of control centers", {
  e <- app_page()
  # half of 5 centers is 2 controls, so the shares are 0.4 and 0.5
  design <- sim_design(2, c(5, 20), c(20, 200), 0.5, stage1 = c(a = 1))
  expect_match(e$primary_method_note(design), "robust (HC2) t test for both designs", fixed = TRUE)
  # and the simulation uses the test the note names
  home <- environment(sim_replicate)
  real <- get("sim_final", envir = home)
  on.exit(assign("sim_final", real, envir = home))
  methods <- character(0)
  assign("sim_final", function(..., method) {
    methods <<- c(methods, method)
    real(..., method = method)
  }, envir = home)
  sim_run(sim_truth("binary", 0.5, c(a = 0.3)), design, sim_settings(0, 3, list(c(0, 1)), 0.6), 1, null = TRUE)
  expect_equal(methods, c("hc2", "hc2"))
})

test_that("a warning with a value in it is one kind of warning", {
  runs <- data.frame(warnings = paste0("The goal is at or below the observed mean of the outcome, which is ", c("0.71", "0.7234")))
  w <- sim_summary_warnings(runs)
  expect_equal(nrow(w), 1)
  expect_equal(w$runs, 2)
  # two stages of one run are one run
  expect_equal(sim_summary_warnings(data.frame(warnings = paste(runs$warnings, collapse = " | ")))$runs, 1)
})

test_that("the checks refuse a stage 1 that cannot work, and groups without centers do not count", {
  chk <- function(...) sim_check(p3_truth(), sim_design(...), p3_settings())
  hidden <- chk(2, 4, 40, 0.25, stage1 = data.frame(x1 = c(1, 0), x2 = c(0, 4), n_centers = c(3, 0)))
  expect_match(hidden$errors, "No center of stage 1 gets x2", all = FALSE)
  few <- chk(2, c(2, 10), 40, 0.5, stage1 = c(x1 = 1, x2 = 4), delivery_sd = 0.2)
  expect_match(few$errors, "Stage 1 has 2 centers, but its model has 3 terms", all = FALSE)
  big <- chk(2, 4, 1e6, c(0.25, 0.5), stage1 = p3_design()$stage1)
  expect_match(big$errors, "up to 1,000,000 patients", all = FALSE)
  flat <- sim_settings(c(0, 0), c(2, 8), list(c(8, 0, 0, 0), c(0, 2, 0, 0)), 0.7)
  expect_match(sim_check(p3_truth(), p3_design(), flat)$warnings, "The cost of x1 is the same at every amount", all = FALSE)
})

test_that("the page refuses names the analysis uses, and amounts below 0", {
  e <- app_page()
  errors <- function(...) paste(e$build_config(modifyList(e$presets[[1]], list(...)))$errors, collapse = " ")
  for (name in c(e$taken_names, "if", "TRUE", "repeat")) expect_match(errors(comp_name_1 = name), "is taken by the analysis")
  expect_equal(errors(comp_name_1 = "coaching"), "")
  expect_match(errors(comp_lower_1 = -1), "must be at least 0")
  expect_match(errors(stage1_groups = "-1, 0, 1\n0, 4, 1\n1, 4, 1"), "must be at least 0")
  expect_match(errors(comp_cost_1 = "Inf"), "must be numbers")
  expect_match(errors(patients = "3000000000"), "at most 1,000,000")
})

test_that("the numbers the user gave are shown as given", {
  e <- app_page()
  expect_equal(e$exact(0.6999), "0.6999")
  expect_equal(e$exact(1234567), "1234567")
})

test_that("the plots work when every recommendation failed and when the goal is out of reach", {
  e <- app_page()
  cfg <- e$build_config(modifyList(e$presets[[1]], list(outcome_goal = 0.86)))
  runs <- sim_run(cfg$truth, cfg$design, cfg$settings, 3, seed = 1)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  e$outcome_plot(runs, cfg)
  expect_gt(graphics::par("usr")[4], 0.86)
  # with one component, the axis covers every bar and the best package
  one <- e$build_config(modifyList(e$presets[[2]], list(n_components = "1", stage1_groups = "1, 5", outcome_goal = 0.6, comp_effect_1 = 1.3)))
  finals <- data.frame(null = FALSE, lago_final_coaching = c(1.3, 2.2, 2.9, 3.6))
  e$package_plot(finals, one, sim_oracle(one$truth, one$settings))
  axis <- graphics::par("usr")
  expect_true(axis[1] <= 1 && axis[2] >= 4)
  runs[grep("^rec[0-9]_x|_final_x", names(runs))] <- NA_real_
  expect_no_error(e$outcome_plot(runs, cfg))
  expect_no_error(e$package_plot(runs, cfg, sim_oracle(cfg$truth, cfg$settings)))
})

test_that("results of old settings are marked, and a notice goes away once it no longer holds", {
  e <- app_page()
  words <- function(output) gsub("<[^>]+>", " ", output$html)
  shiny::testServer(e$server, {
    do.call(session$setInputs, modifyList(e$presets[[1]], list(n_runs = 2, n_null = 0, centers = "x")))
    session$setInputs(run = 1)
    expect_equal(rv$notice, e$notice_fix)
    session$setInputs(centers = "4, 4")
    session$elapse(700)
    expect_null(rv$notice)
    session$setInputs(run = 2)
    for (i in 1:600) {
      session$elapse(60)
      if (!rv$running) break
    }
    expect_false(grepl("before your last change", words(output$status)))
    session$setInputs(outcome_goal = 0.6)
    expect_match(words(output$status), "before your last change")
    session$setInputs(outcome_goal = 0.7)
    expect_false(grepl("before your last change", words(output$status)))
    # without a power goal, its approach is not a setting of the run
    session$setInputs(power_goal_approach = "conditional")
    expect_false(grepl("before your last change", words(output$status)))
    file <- tempfile(fileext = ".json")
    writeLines("{\"a\": 1}", file)
    session$setInputs(load_settings = list(datapath = file, name = "a.json"))
    expect_match(rv$notice, "not a settings file")
  })
})

test_that("the power goal column is there only with a power goal", {
  e <- app_page()
  cfg <- e$build_config(e$presets[[1]])
  s <- sim_summarize(sim_run(cfg$truth, cfg$design, cfg$settings, 2, seed = 1), cfg$truth, cfg$design, cfg$settings)
  has <- function(goal) grepl("Power goal out of reach", as.character(e$recommendations_table(s$recommendations, goal)))
  expect_false(has(FALSE))
  expect_true(has(TRUE))
})

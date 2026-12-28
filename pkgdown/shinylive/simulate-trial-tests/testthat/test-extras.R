# The additions after the first version of the page: the naive test of the
# components of a continuous outcome, the trial cost, the MC errors of the
# recommendations and the effects, and the stage diagram.

test_that("the naive test of the components of a continuous outcome uses the patient-level variance", {
  truth <- sim_truth("continuous", 0.1, c(a = 0.2, b = 0.3), residual_sd = 1.5,
                     characteristic = list(name = "z", mean = 0, sd = 1, effect = -0.2))
  design <- sim_design(2, 8, 10, 0.25, stage1 = data.frame(a = c(1, 0, 1), b = c(0, 4, 4), n_centers = 2))
  draws <- lapply(1:2, function(k) sim_draw_stage(truth, design, 3, 1, k))
  data <- rbind(
    sim_stage_data(truth, design, draws[[1]], 1, sim_planned(design, 1, draws[[1]], NULL, c("a", "b"))),
    sim_stage_data(truth, design, draws[[2]], 2, sim_planned(design, 2, draws[[2]], c(a = 0.5, b = 3), c("a", "b")))
  )
  centers <- sim_center_table(data, c("a", "b"), "z", "continuous")
  fit <- sim_fit_components(centers, c("a", "b"), "z", FALSE, "continuous", patient_data = data)
  l <- stats::lm(y ~ a + b + z, data = data)
  expect_equal(unname(fit$estimate), unname(coef(l)[c("a", "b")]))
  expect_equal(unname(fit$se_model), unname(sqrt(diag(vcov(l)))[c("a", "b")]))
  w <- as.numeric(t(coef(l)[c("a", "b")]) %*% solve(vcov(l)[c("a", "b"), c("a", "b")], coef(l)[c("a", "b")]))
  expect_identical(fit$wald_model_reject, w > qchisq(0.95, 2))
  # the cluster-robust test does not change: it is fitted on the centers
  expect_equal(fit$se_cr2, sim_fit_components(centers, c("a", "b"), "z", FALSE, "continuous")$se_cr2)
})

test_that("the trial cost adds up the packages the intervention centers were asked for", {
  truth <- p3_truth()
  design <- p3_design()
  settings <- p3_settings()
  # the cost of one component alone; x1's cubic cost has a constant term of
  # 10, which a center that does not deliver x1 does not pay
  one <- function(p, x) sum(settings$costs[[p]] * x^(0:3))
  expect_equal(one(1, 1) + one(2, 4), 10 + 10 - 1.19 + 2 + 2 * 4 - 0.2 * 16 + 0.1 * 64)
  package <- function(x) sum(vapply(1:2, function(p) if (x[p] > 0) one(p, x[p]) else 0, numeric(1)))
  expect_equal(sim_delivery_cost(settings, rbind(c(1, 0), c(0, 4))), one(1, 1) + one(2, 4))
  stage1 <- 2 * one(1, 1) + 2 * one(2, 4)
  runs <- sim_run(truth, design, settings, 2, seed = 5)
  for (i in 1:2) {
    # stage 2 of LAGO: 2 intervention centers on the recommended package
    expect_equal(runs$lago_trial_cost[i], stage1 + 2 * package(c(runs$rec2_x1[i], runs$rec2_x2[i])))
  }
  # the paper's fixed design gives stage 2 the 3 stage-1 groups again
  paper <- sim_design(2, 4, 40, c(0.25, 0.5), stage1 = design$stage1, fixed_comparator = "repeat_stage1")
  runs_paper <- sim_run(truth, paper, settings, 2, seed = 5)
  expect_equal(runs_paper$fixed_trial_cost, rep(2 * stage1, 2))
  s <- sim_summary_trial_cost(runs)
  expect_equal(s$estimate[s$design == "LAGO"], mean(runs$lago_trial_cost))
  expect_equal(s$estimate[s$design == "LAGO minus fixed"], mean(runs$lago_trial_cost - runs$fixed_trial_cost))
  expect_null(sim_summary_trial_cost(runs[0, ]))
  # a failed recommendation keeps the stage-1 target, and its cost counts
  home <- environment(sim_run)
  real <- get("sim_lago_optimization", envir = home)
  on.exit(assign("sim_lago_optimization", real, envir = home))
  assign("sim_lago_optimization", function() function(...) stop("no fit"), envir = home)
  failed <- sim_run(truth, design, settings, 1, seed = 5)
  expect_identical(failed$error2, "other")
  expect_equal(failed$lago_trial_cost, stage1 + 2 * package(sim_stage1_target(design, settings, c("x1", "x2"))))
})

test_that("the recommendations and the effects have MC errors", {
  truth <- p3_truth()
  design <- p3_design()
  settings <- p3_settings()
  runs <- sim_run(truth, design, settings, 4, seed = 5)
  s <- sim_summarize(runs, truth, design, settings)
  final <- s$recommendations[s$recommendations$recommendation == "Final package (LAGO)", ]
  outcome <- sim_true_outcome(truth, as.matrix(runs[, c("lago_final_x1", "lago_final_x2")]), sim_target_z(truth, settings))
  expect_equal(final$outcome_low_mcse, sim_quantile(outcome, 0.025)[["mcse"]])
  expect_equal(final$outcome_high_mcse, sim_quantile(outcome, 0.975)[["mcse"]])
  expect_equal(final$shrunk_mcse, sim_share(runs$lago_final_shrunk)[["mcse"]])
  expect_true(is.na(final$power_goal_unreachable_mcse))
  expect_equal(s$effects$bias_mcse, vapply(truth$components, function(q) sd(runs[[paste0("lago_beta_", q)]]) / 2, numeric(1)),
               ignore_attr = TRUE)
  expect_true(all(s$effects$coverage_model_mcse >= 0))
})

test_that("the stage diagram follows the design", {
  e <- new.env(parent = globalenv())
  sys.source(file.path(app_dir, "app.R"), envir = e, chdir = TRUE)
  for (values in e$presets) {
    cfg <- e$build_config(values)
    html <- as.character(e$stage_diagram(cfg))
    for (k in seq_len(cfg$design$stages)) expect_match(html, paste0("<strong>Stage ", k, "</strong>"), fixed = TRUE)
    expect_match(html, sprintf("%d centers of %d patients: %d control", cfg$design$centers[2], cfg$design$patients[2],
                               cfg$design$n_control[2]), fixed = TRUE)
    expect_match(html, "Final analysis", fixed = TRUE)
  }
  values <- e$presets[[1]]
  values$stages <- 3
  values$centers <- "4, 4, 8"
  values$patients <- "40"
  values$control_fraction <- "0.25, 0.5, 0.5"
  html <- as.character(e$stage_diagram(e$build_config(values)))
  expect_match(html, "recommend from stages 1 to 2", fixed = TRUE)
  expect_match(html, "Stage 3: 8 centers of 40 patients: 2 control", fixed = TRUE)
  values$centers <- "four"
  expect_match(as.character(e$stage_diagram(e$build_config(values))), "Fix the settings", fixed = TRUE)
})

test_that("one run gives no broken middle 95%", {
  e <- new.env(parent = globalenv())
  sys.source(file.path(app_dir, "app.R"), envir = e, chdir = TRUE)
  values <- e$presets[[1]]
  values$n_runs <- 1
  values$n_null <- 0
  shiny::testServer(e$server, {
    do.call(session$setInputs, values)
    session$setInputs(run = 1)
    for (i in 1:300) {
      session$elapse(60)
      if (!rv$running) break
    }
    html <- output$results$html
    expect_false(grepl("between and", gsub("\\s+", " ", gsub("<[^>]+>", " ", html))))
    expect_false(grepl("<td> to </td>", html, fixed = TRUE))
    expect_true(is.na(rv$summary$recommendations$outcome_low[1]))
  })
})

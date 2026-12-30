# The comparison of designs, the what-ifs and the report.

page_env <- function() {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  e <- new.env(parent = globalenv())
  suppressPackageStartupMessages(sys.source(file.path(app_dir, "app.R"), envir = e, chdir = TRUE))
  e
}
words <- function(output) gsub("\\s+", " ", gsub("<[^>]+>", " ", output$html))
p3_cfg <- function(...) list(truth = p3_truth(), design = p3_design(), settings = p3_settings(), ...)

test_that("a comparison gives each design's results and the paired differences", {
  small <- list(name = "small", cfg = p3_cfg())
  large <- list(name = "large", cfg = p3_cfg())
  large$cfg$design <- sim_design(2, c(4, 12), 40, c(0.25, 0.5), stage1 = p3_design()$stage1)
  runs <- lapply(list(small, large), function(it) sim_run(it$cfg$truth, it$cfg$design, it$cfg$settings, 12, seed = 3))
  s <- sim_compare(list(small, large), runs, 0.05)
  expect_equal(s$power, vapply(runs, function(r) mean(r$lago_primary), 1))
  expect_equal(s$trial_cost, vapply(runs, function(r) mean(r$lago_trial_cost), 1))
  d <- runs[[2]]$lago_primary - runs[[1]]$lago_primary
  expect_equal(s$power_change[2], mean(d))
  expect_equal(s$power_change_mcse[2], sd(d) / sqrt(12))
  expect_true(is.na(s$power_change[1]))
  # the shares are those of the full summary
  full <- sim_summarize(runs[[1]], p3_truth(), p3_design(), p3_settings(), 0.05)
  expect_equal(s$success[1], full$success$estimate[full$success$chosen & full$success$design == "LAGO"])
  expect_equal(s$reach_goal[1], full$recommendations$reach_goal[full$recommendations$recommendation == "Final package (LAGO)"])
  # with one run more in the first design, the difference uses the runs both have
  more <- sim_compare(list(small, large), list(runs[[1]], runs[[2]][1:11, ]), 0.05)
  expect_equal(more$power_change[2], mean(d[1:11]))
})

test_that("designs share their guesses when only the design differs", {
  a <- p3_cfg()
  b <- a
  b$design <- sim_design(2, c(4, 12), 40, c(0.25, 0.5), stage1 = p3_design()$stage1)
  b$settings$power_goal <- 0.8
  expect_true(sim_same_guesses(list(a, b)))
  goal <- a
  goal$settings$outcome_goal <- 0.75
  expect_false(sim_same_guesses(list(a, goal)))
  effect <- a
  effect$truth <- sim_change_truth(a$truth, effects = a$truth$effects / 2)
  expect_false(sim_same_guesses(list(a, b, effect)))
  delivery <- a
  delivery$design$delivery_sd <- 0.3
  expect_false(sim_same_guesses(list(a, delivery)))
  # the same trend over 2 and 3 stages is one guess
  trend <- function(k) {
    cfg <- a
    cfg$truth <- sim_truth("binary", 0.5, c(x1 = 0.3, x2 = 0.15), period_effects = 0.1 * (seq_len(k) - 1))
    cfg
  }
  expect_true(sim_same_guesses(list(trend(2), trend(3))))
})

test_that("each what-if changes one guess and nothing else", {
  truth <- sim_truth("binary", 0.4, c(a = 0.5, b = -0.2), icc = 0.03, period_effects = c(0, 0.1),
                     characteristic = list(name = "characteristic", mean = 1, sd = 1, effect = 0.3))
  cfg <- list(truth = truth, design = p3_design(), settings = sim_settings(c(0, 0), c(2, 8), list(c(0, 1), c(0, 1)), 0.6))
  set <- sim_what_if(cfg, list(effects = 0.2, icc = 0.05, control = 0.1))
  expect_equal(vapply(set$items, `[[`, "", "name"),
               c("Your guesses", "Effects 20% weaker", "Effects 20% stronger", "ICC of 0.08", "ICC of 0", "Control rate of 0.3", "Control rate of 0.5"))
  truths <- lapply(set$items, function(it) it$cfg$truth)
  expect_equal(truths[[1]], truth)
  expect_equal(truths[[2]]$effects, truth$effects * 0.8)
  expect_equal(truths[[4]]$icc, 0.08)
  # the control rate stays where it was guessed when only the ICC changes
  expect_equal(sim_true_outcome(truths[[4]], matrix(0, 1, 2)), 0.4, tolerance = 1e-6)
  expect_equal(sim_true_outcome(truths[[6]], matrix(0, 1, 2)), 0.3, tolerance = 1e-6)
  expect_equal(truths[[6]]$effects, truth$effects)
  for (it in set$items[-1]) {
    expect_equal(it$cfg$design, cfg$design)
    expect_equal(it$cfg$truth$period_effects, truth$period_effects)
    expect_equal(it$cfg$settings$guess, truth)
  }
  # impossible values are named, not run
  far <- sim_what_if(cfg, list(control = 0.5))
  expect_equal(far$skipped, "Control rate of -0.1")
  expect_length(far$items, 2)
  # an ICC of 0 only goes up
  none <- sim_what_if(p3_cfg(), list(icc = 0.02))
  expect_equal(vapply(none$items, `[[`, "", "name"), c("Your guesses", "ICC of 0.02"))
  cont <- list(truth = sim_truth("continuous", 0, c(a = 1), icc = 0.05, residual_sd = 8), design = NULL, settings = sim_settings(0, 3, list(c(0, 1)), 2))
  set <- sim_what_if(cont, list(residual_sd = 0.25, effects = 0.5))
  expect_equal(vapply(set$items[4:5], function(it) it$cfg$truth$residual_sd, 1), c(10, 6))
  expect_equal(vapply(set$items, `[[`, TRUE, "reachable"), c(TRUE, FALSE, TRUE, TRUE, TRUE))
})

test_that("a trial whose guess of the ICC is wrong still plans its power goal with the guess", {
  home <- environment(sim_recommend)
  real <- get("sim_lago_optimization", envir = home)
  on.exit(assign("sim_lago_optimization", real, envir = home))
  seen <- list()
  assign("sim_lago_optimization", function() function(...) {
    seen <<- c(seen, list(list(...)$icc))
    list(rec_int = c(1, 4))
  }, envir = home)
  truth <- sim_truth("binary", 0.525, c(x1 = 0.3, x2 = 0.15), icc = 0.02)
  design <- sim_design(2, 10, 40, 0.4, stage1 = data.frame(x1 = c(1, 0, 1), x2 = c(0, 4, 4), n_centers = 2))
  cfg <- list(truth = truth, design = design, settings = modifyList(p3_settings(), list(power_goal = 0.8)))
  for (it in sim_what_if(cfg, list(icc = 0.05))$items) sim_run(it$cfg$truth, it$cfg$design, it$cfg$settings, 1)
  asked <- Filter(Negate(is.null), seen)
  expect_length(asked, 3)
  expect_equal(asked[[2]], asked[[1]])
  expect_equal(asked[[3]], asked[[1]])
})

test_that("the Compare designs tab saves, refuses, runs and keeps runs", {
  e <- page_env()
  shiny::testServer(e$server, {
    wait <- function(batch) for (i in 1:400) {
      session$elapse(60)
      if (!batch$rv$running) break
    }
    b <- batches$cmp
    do.call(session$setInputs, c(e$presets[[1]], list(cmp_runs = 3, cmp_name = "<b>four</b>")))
    session$setInputs(cmp_run = 1)
    expect_match(words(output$cmp_messages), "at least 2 designs")
    session$setInputs(cmp_save = 1)
    session$setInputs(cmp_save = 2)
    expect_match(words(output$cmp_messages), "has this name")
    session$setInputs(centers = "4, 8", cmp_name = "eight", cmp_save = 3)
    expect_false(grepl("fair comparison", output$cmp_messages$html))
    session$setInputs(cmp_run = 2)
    wait(b)
    expect_equal(b$rv$summary$runs, c(3, 3))
    expect_equal(b$rv$summary$name, c("<b>four</b>", "eight"))
    expect_match(output$cmp_results$html, "&lt;b&gt;four&lt;/b&gt;", fixed = TRUE)
    expect_false(grepl("before your last change", output$cmp_status$html))
    first <- b$runs_of(b$rv$items[[1]])
    # more runs keep the runs there are, and give the same ones as at once
    session$setInputs(cmp_runs = 4, cmp_run = 3)
    # the 6 runs there were, and the first new one, which runs at once
    expect_equal(b$rv$done, 7)
    wait(b)
    again <- b$runs_of(b$rv$items[[1]])
    expect_equal(again[1:3, ], first)
    cfg <- b$rv$items[[1]]$cfg
    expect_equal(again, e$sim_run(cfg$truth, cfg$design, cfg$settings, 4, seed = 1), ignore_attr = TRUE)
    # fewer runs use only that many
    session$setInputs(cmp_runs = 2, cmp_run = 4)
    wait(b)
    expect_equal(b$rv$summary$runs, c(2, 2))
    session$setInputs(outcome_goal = 0.72, cmp_name = "goal", cmp_save = 4)
    expect_match(output$cmp_messages$html, "fair comparison")
    expect_match(output$cmp_status$html, "before your last change")
    session$setInputs(cmp_remove_3 = 1)
    expect_false(grepl("fair comparison", output$cmp_messages$html))
    # only one simulation runs at a time
    session$setInputs(cmp_runs = 50, cmp_run = 5)
    session$setInputs(n_runs = 2, n_null = 0, run = 1)
    expect_false(rv$running)
    expect_match(rv$notice, "Another simulation is running")
    session$setInputs(cmp_stop = 1)
    expect_false(b$rv$running)
    expect_match(output$cmp_status$html, "Stopped")
  })
})

test_that("a comparison shares one seed and follows the margin, and notices and counts are right", {
  e <- page_env()
  shiny::testServer(e$server, {
    b <- batches$cmp
    wait <- function() for (i in 1:400) {
      session$elapse(60)
      if (!b$rv$running) break
    }
    do.call(session$setInputs, c(modifyList(e$presets[[1]], list(n_runs = 50, n_null = 0)), list(cmp_runs = 6, cmp_name = "one", cmp_save = 1)))
    # the same settings but for the seed, which the comparison makes the same
    session$setInputs(seed = 9, cmp_name = "two", cmp_save = 2)
    session$setInputs(run = 1, cmp_run = 1)
    expect_true(rv$running)
    expect_false(b$rv$running)
    expect_equal(b$rv$notice, e$notice_busy)
    session$setInputs(stop = 1)
    expect_null(b$rv$notice)
    session$setInputs(cmp_run = 2)
    # each run counts for both designs
    expect_equal(b$rv$done %% 2, 0)
    wait()
    expect_equal(b$rv$done, 12)
    expect_equal(b$rv$summary$power_change[2], 0)
    expect_equal(b$runs_of(b$rv$items[[2]]), b$runs_of(b$rv$items[[1]]))
    before <- b$rv$summary$success[1]
    session$setInputs(success_margin = 1)
    expect_equal(b$rv$summary$success[1], b$rv$summary$power[1])
    expect_gte(b$rv$summary$success[1], before)
    # the report says what the designs were, and when they are not comparable
    session$setInputs(outcome_goal = 0.61, cmp_name = "three", cmp_save = 3, cmp_run = 3)
    wait()
    html <- paste(readLines(output$save_report, encoding = "UTF-8"), collapse = "\n")
    expect_match(html, "do not share the same guesses")
    expect_match(html, "0.61")
    expect_match(html, "The success margin is 1.", fixed = TRUE)
  })
})

test_that("the What if tab runs, uses the runs of the Simulate tab, and marks old results", {
  e <- page_env()
  shiny::testServer(e$server, {
    wait <- function(running) for (i in 1:400) {
      session$elapse(60)
      if (!running()) break
    }
    b <- batches$wi
    do.call(session$setInputs, c(modifyList(e$presets[[1]], list(n_runs = 3, n_null = 1)),
                                 list(wi_runs = 3, wi_guesses = "effects", wi_effects = 25, wi_icc = 0.02, wi_control = 0.05, wi_residual_sd = 25)))
    session$setInputs(run = 1)
    wait(function() rv$running)
    session$setInputs(wi_run = 1)
    # the 3 runs of the Simulate tab, and the first new one, which runs at once
    expect_equal(b$rv$done, 4)
    wait(function() b$rv$running)
    expect_equal(b$rv$summary$name, c("Your guesses", "Effects 25% weaker", "Effects 25% stronger"))
    expect_equal(b$rv$summary$power[1], mean(rv$runs$lago_primary[!rv$runs$null]))
    expect_match(words(output$wi_results), "In plain words")
    expect_false(grepl("before your last change", output$wi_status$html))
    session$setInputs(wi_effects = 30)
    expect_match(output$wi_status$html, "before your last change")
    session$setInputs(wi_guesses = character(0), wi_run = 2)
    expect_match(words(output$wi_messages), "at least one guess")
    session$setInputs(wi_guesses = "control", wi_control = 0.5, wi_runs = 2, wi_run = 3)
    wait(function() b$rv$running)
    expect_match(words(output$wi_messages), "Left out, as these values are not possible: Control rate of 1.025")
    # the report has all three parts
    html <- paste(readLines(output$save_report, encoding = "UTF-8"), collapse = "\n")
    for (part in c("Methods text", "What if the guesses are wrong", "References", "Settings")) expect_match(html, part)
    expect_false(grepl("Comparison of designs", html))
  })
})

test_that("the words and the plot of a what-if point at the guess that matters most", {
  e <- page_env()
  s <- data.frame(name = c("Your guesses", "A", "B"), runs = 100, power = c(0.8, 0.5, 0.75), power_change = c(NA, -0.3, -0.05), power_change_mcse = c(NA, 0.05, 0.04),
                  reach_goal = 0.5, reach_goal_change = c(NA, 0, 0.01), reach_goal_change_mcse = c(NA, 0, 0.02))
  items <- list(list(guess = ""), list(guess = "effects"), list(guess = "ICC"))
  text <- e$what_if_words(s, items)
  expect_match(text[1], "about the effects: with \"A\" it is 50.0% instead of 80.0%", fixed = TRUE)
  # 2.1 MC errors is not enough when several changes are looked at
  near <- transform(s, power_change = c(NA, -0.105, 0))
  expect_match(e$what_if_words(near, items)[1], "No other guess changed the power")
  expect_match(text[2], "No other guess changed the chance of reaching the goal")
  expect_match(e$what_if_words(transform(s, runs = 10), items), "too few runs")
  grDevices::pdf(NULL, width = 9, height = 4)
  on.exit(grDevices::dev.off())
  expect_no_error(e$what_if_plot(s))
  expect_no_error(e$what_if_plot(s[1, ]))
})

test_that("the methods text and the settings of the report match each example", {
  e <- page_env()
  for (name in names(e$presets)) {
    values <- e$presets[[name]]
    cfg <- e$build_config(values)
    s <- sim_summarize(rbind(sim_run(cfg$truth, cfg$design, cfg$settings, 2), sim_run(cfg$truth, cfg$design, cfg$settings, 2, null = TRUE)),
                       cfg$truth, cfg$design, cfg$settings)
    text <- paste(e$methods_text(cfg, s, "9.9.9"), collapse = " ")
    expect_false(grepl("NA|NULL|NaN|Inf|character\\(0\\)|  ", text), info = name)
    expect_match(text, "version 9.9.9")
    rows <- e$settings_rows(values)
    expect_false(any(grepl("x3", rows$setting)), info = name)
    expect_match(as.character(e$settings_table(list(A = values, B = modifyList(values, list(seed = 77))))), "77")
    expect_equal(any(rows$setting == "Residual SD"), cfg$truth$outcome_type == "continuous")
  }
  cfg <- e$build_config(e$presets[[1]])
  s <- sim_summarize(sim_run(cfg$truth, cfg$design, cfg$settings, 2), cfg$truth, cfg$design, cfg$settings)
  text <- e$methods_text(cfg, s, "1")
  expect_match(text[1], "4 centers with 40 patients each in stage 1 (1 control and 3 intervention)", fixed = TRUE)
  expect_match(text[2], "odds ratios per unit of 1.34986 for x1 and 1.16183 for x2", fixed = TRUE)
  # what a reader could take the wrong way
  v <- modifyList(e$presets[[2]], list(use_power_goal = TRUE, power_goal = 0.825, target_z = 2, trend = 1.1, confounding = 0.5))
  text <- e$methods_text(e$build_config(v), s, "1")
  expect_match(text[1], "whose characteristic is 2", fixed = TRUE)
  expect_match(text[1], "z test of the package that counts every patient a power of 82.5%", fixed = TRUE)
  expect_match(text[2], "average value of the characteristic below in stage 1", fixed = TRUE)
  expect_match(text[2], "random effect was assumed to be 0.5", fixed = TRUE)
  expect_false(grepl("random effect", e$methods_text(e$build_config(modifyList(e$presets[[1]], list(confounding = 0.5))), s, "1")[2]))
})

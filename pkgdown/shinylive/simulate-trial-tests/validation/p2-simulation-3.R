# Validation against Simulation 3 of the continuous outcome paper (Bing,
# Spiegelman, Nevo and Lok, Biometrics 2025), its c-LAGO design: 2 stages of
# 8 centers with 10 patients each, two components with bounds [0, 2] and
# [0, 8] and linear costs 8 and 2, an intercept of 0.1, a center
# characteristic z with effect -0.2, normal errors with SD 1.5, and no ICC.
# Stage 1 is the factorial (0, 0), (1, 0), (0, 4), (1, 4). The goal is 1, the
# outcome of the best package (0, 3) at z = 0.
#
# The paper does not give every detail. This script assumes that z is
# standard normal and that each factorial cell gets 2 centers (the paper
# draws each center's cell with probability 1/4). It does not say how stage 2
# splits its 8 centers, so the script runs two splits: 2 control centers, as
# in stage 1, and 4.
#
# It prints the type I error with no effect, against the paper's 4.7% for
# the component test (the page's naive test of the components) and 3.1% for
# the two-sample means test, the power with the effects 0.2 and 0.3, against
# the paper's 99% and 93% (its Table 3), and the coverage of the model-based
# intervals, against the paper's 94%. The page's two-arm tests count only a
# higher outcome, at 2.5%, while the paper's two-sample test is two-sided at
# 5%, so their type I errors differ by design. The page's About tab quotes
# 2000 runs, which take about 2 minutes. The default is 1000.
# From the repository root:
#   Rscript pkgdown/shinylive/simulate-trial-tests/validation/p2-simulation-3.R [runs]
args <- commandArgs(trailingOnly = TRUE)
n <- if (length(args)) as.integer(args[1]) else 1000L
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
# without the package every recommendation fails, and a failed one keeps the
# stage-1 package, so the results would look fine and be wrong
stopifnot(requireNamespace("LAGOtrials", quietly = TRUE))
app_dir <- normalizePath(file.path(dirname(script), "..", "..", "simulate-trial"))
e <- new.env(parent = globalenv())
for (f in list.files(file.path(app_dir, "R"), pattern = "[.]R$", full.names = TRUE)) sys.source(f, envir = e)
truth <- e$sim_truth("continuous", control_outcome = 0.1, effects = c(x1 = 0.2, x2 = 0.3),
                     characteristic = list(name = "z", mean = 0, sd = 1, effect = -0.2), residual_sd = 1.5)
settings <- e$sim_settings(c(0, 0), c(2, 8), list(c(0, 8), c(0, 2)), 1, optimization_method = "numerical", target_z = 0)
oracle <- e$sim_oracle(truth, settings)
cat(sprintf("Best package (oracle): %s, cost %.2f (the paper: 0, 3)\n",
            paste(format(round(oracle$x, 3)), collapse = ", "), oracle$cost))
report <- function(runs, measure, paper) {
  t <- e$sim_summary_tests(runs)
  t <- t[t$measure == measure & t$design == "LAGO", ]
  cat(sprintf("  %s (%d runs)\n", measure, nrow(runs)))
  for (i in seq_len(nrow(t))) {
    cat(sprintf("    %-38s %5.1f%% (+- %.1f)%s\n", t$what[i], 100 * t$estimate[i], 100 * t$mcse[i],
                if (!is.na(paper[t$what[i]])) paste0("   paper: ", paper[t$what[i]]) else ""))
  }
}
for (stage2_control in c(2, 4)) {
  design <- e$sim_design(2, 8, 10, c(0.25, stage2_control / 8),
                         stage1 = data.frame(x1 = c(1, 0, 1), x2 = c(0, 4, 4), n_centers = 2),
                         fixed_comparator = "repeat_stage1")
  check <- e$sim_check(truth, design, settings)
  stopifnot(!length(check$errors))
  cat(sprintf("\nStage 2 with %d control centers and 8 - %d = %d centers on the recommended package\n",
              stage2_control, stage2_control, 8 - stage2_control))
  null_runs <- e$sim_run(truth, design, settings, n, seed = 20261227, null = TRUE)
  report(null_runs, "Type I error", c("Naive test of the components" = "4.7% (chi-square on 2 df)",
                                      "Naive two-arm test (package)" = "3.1% (two-sided at 5%)"))
  runs <- e$sim_run(truth, design, settings, n, seed = 20261227)
  stopifnot(mean(is.na(runs$error2)) > 0.95)
  report(runs, "Power", c("Naive test of the components" = "99%", "Naive two-arm test (package)" = "93% (two-sided)"))
  eff <- e$sim_summary_effects(runs, truth)
  cat(sprintf("  Coverage of the model-based 95%% interval of %s: %.1f%% (paper: 94%%)\n", eff$component, 100 * eff$coverage_model), sep = "")
}

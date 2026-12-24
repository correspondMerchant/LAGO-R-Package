# Validation against the power goal paper (Bing, Spiegelman and Lok), Scenario 1a.
# Runs the page's first example natively, with and without the power goal of 0.8,
# and prints the power of the naive two-arm test (the paper's test) for the LAGO
# and the fixed design next to the paper's values, and the power of the page's
# primary center-level test. The example uses the paper's fixed design, which
# gives stage 2 the same 1 control and 3 groups as stage 1. The last run uses
# the page's default comparator instead, which keeps LAGO's stage-2 control
# fraction (2 of 4 centers) and gives its 2 intervention centers to 2 of the
# 3 groups at random. Takes a few minutes.
# From the repository root:
#   Rscript pkgdown/shinylive/simulate-trial-tests/validation/p3-scenario-1a.R [runs]
args <- commandArgs(trailingOnly = TRUE)
n <- if (length(args)) as.integer(args[1]) else 500L
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
app_dir <- normalizePath(file.path(dirname(script), "..", "..", "simulate-trial"))
e <- new.env(parent = globalenv())
sys.source(file.path(app_dir, "app.R"), envir = e, chdir = TRUE)
show <- function(label, values, paper) {
  cfg <- e$build_config(values)
  stopifnot(!length(cfg$errors))
  runs <- e$sim_run(cfg$truth, cfg$design, cfg$settings, n, seed = 20261223)
  s <- e$sim_summarize(runs, cfg$truth, cfg$design, cfg$settings)
  rec <- s$recommendations
  cat(sprintf("\n%s (%d runs)\n", label, n))
  for (what in c("Naive two-arm test (package)", "Center-level test (primary)")) {
    t <- s$tests[s$tests$what == what & s$tests$measure == "Power", ]
    cat(sprintf("  %-29s power  LAGO %.1f%% (+- %.1f) | fixed %.1f%% (+- %.1f)%s\n", what,
                100 * t$estimate[t$design == "LAGO"], 100 * t$mcse[t$design == "LAGO"],
                100 * t$estimate[t$design == "Fixed"], 100 * t$mcse[t$design == "Fixed"],
                if (grepl("Naive", what)) paste0("   paper: LAGO ", paper[1], ", fixed ", paper[2]) else ""))
  }
  cat(sprintf("  stage-2 package mean true outcome %.3f, reaches goal %.1f%%\n",
              rec$outcome_mean[1], 100 * rec$reach_goal[1]))
}
p <- e$presets[[1]]
show("Outcome goal only, the paper's comparator (stage 1 repeated)", p, c("68.8%", "59.2%"))
p$use_power_goal <- TRUE
show("Outcome goal and power goal 0.8, the paper's comparator", p, c("see the paper's Table", "59.2%"))
p$use_power_goal <- FALSE
p$fixed_comparator <- "same_split"
show("Outcome goal only, fixed design with LAGO's control fraction", p, c("68.8%", "not in the paper"))

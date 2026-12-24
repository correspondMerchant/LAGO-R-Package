# Validation: with no effect and an ICC above 0, how often each test finds an
# effect. The center-level test should stay near 2.5% whatever the ICC. The
# naive tests ignore the ICC and are expected to be too high.
#   Rscript pkgdown/shinylive/simulate-trial-tests/validation/null-icc.R [runs]
args <- commandArgs(trailingOnly = TRUE)
n <- if (length(args)) as.integer(args[1]) else 1000L
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
app_dir <- normalizePath(file.path(dirname(script), "..", "..", "simulate-trial"))
e <- new.env(parent = globalenv())
sys.source(file.path(app_dir, "app.R"), envir = e, chdir = TRUE)
p <- e$presets[[2]]
for (icc in c(0.02, 0.1)) {
  p$icc <- icc
  cfg <- e$build_config(p)
  stopifnot(!length(cfg$errors))
  runs <- e$sim_run(cfg$truth, cfg$design, cfg$settings, n, seed = 7, null = TRUE)
  t <- e$sim_summary_tests(runs)
  t <- t[t$design != "LAGO minus fixed", ]
  cat(sprintf("\nICC %.2f, %d null runs\n", icc, n))
  print(data.frame(test = t$what, design = t$design, type1 = sprintf("%.1f%% (+- %.1f)", 100 * t$estimate, 100 * t$mcse),
                   level = sprintf("%.1f%%", 100 * t$level), too_high = t$too_high), row.names = FALSE)
}

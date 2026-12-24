# Runs the tests of the experimental simulation page natively.
# From the repository root: Rscript pkgdown/shinylive/simulate-trial-tests/run-tests.R
# It needs the LAGOtrials package installed, and testthat.
args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grep("^--file=", args)])
test_dir <- normalizePath(dirname(script))
app_dir <- normalizePath(file.path(test_dir, "..", "simulate-trial"))
env <- new.env(parent = globalenv())
for (f in list.files(file.path(app_dir, "R"), pattern = "[.]R$", full.names = TRUE)) sys.source(f, envir = env)
env$app_dir <- app_dir
result <- testthat::test_dir(file.path(test_dir, "testthat"), env = env, reporter = "summary", stop_on_failure = TRUE)
invisible(result)

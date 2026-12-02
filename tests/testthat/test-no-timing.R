# CRAN runs the tests on slow machines and under valgrind, so a test must
# never check how long something takes.

test_that("no test checks an elapsed time", {
  files <- list.files(testthat::test_path(), pattern = "^test-.*[.]R$", full.names = TRUE)
  files <- setdiff(files, testthat::test_path("test-no-timing.R"))
  text <- unlist(lapply(files, readLines, warn = FALSE))
  timed <- grep("proc[.]time|system[.]time|Sys[.]time", text, value = TRUE)
  expect_identical(timed, character(0))
})

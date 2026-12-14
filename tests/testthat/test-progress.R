# The progress callback of the slow loops.

progress_base <- function() {
  suppressWarnings(lago_optimization(
    data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
    intervention_components = c("gear", "qsec"),
    intervention_lower_bounds = c(3, 14), intervention_upper_bounds = c(5, 23),
    cost_list_of_vectors = list(c(0, 4), c(4, 6)), outcome_goal = 25,
    include_confidence_set = FALSE, quiet = TRUE
  ))
}

test_that("a sweep reports each run to the progress callback", {
  calls <- list()
  old <- options(lago.progress = function(done, total, message) {
    calls[[length(calls) + 1]] <<- list(done = done, total = total, message = message)
  })
  on.exit(options(old))
  suppressWarnings(lago_sensitivity(progress_base(), parameter = "outcome_goal", values = c(24, 25, 26)))
  expect_length(calls, 3)
  expect_identical(vapply(calls, `[[`, numeric(1), "done"), c(1, 2, 3))
  expect_identical(calls[[3]]$total, 3L)
  expect_identical(calls[[2]]$message, "run 2 of 3")
})

test_that("a budget search counts all its runs, with no total", {
  calls <- list()
  old <- options(lago.progress = function(done, total, message) {
    calls[[length(calls) + 1]] <<- list(done = done, total = total, message = message)
  })
  on.exit(options(old))
  suppressWarnings(lago_budget(progress_base(), budget = 150, n_grid = 3))
  expect_gt(length(calls), 3)
  expect_identical(vapply(calls, `[[`, integer(1), "done"), seq_along(calls))
  expect_true(all(is.na(vapply(calls, `[[`, numeric(1), "total"))))
  expect_match(calls[[1]]$message, "^budget search: 1 run\\(s\\) done$")
  # the budget state is put back after the search
  expect_false(isTRUE(LAGOtrials:::.lago_progress$in_budget))
})

test_that("without the option nothing is called", {
  old <- options(lago.progress = NULL)
  on.exit(options(old))
  expect_null(LAGOtrials:::.lago_progress_tick(1, 2))
})

# lago_suggest_settings(): starting settings read from the data.

test_that("the bounds come from the data and the goal range from the model", {
  s <- lago_suggest_settings(mtcars, "mpg", intervention_components = c("gear", "qsec"))
  expect_s3_class(s, "lago_suggestion")
  a <- s$arguments
  expect_identical(a$outcome_type, "continuous")
  expect_identical(a$intervention_lower_bounds, c(gear = 3, qsec = 14.5))
  expect_identical(a$intervention_upper_bounds, c(gear = 5, qsec = 22.9))
  expect_equal(a$confidence_set_grid_step_size, c(gear = 0.1, qsec = 0.42))
  m <- stats::glm(mpg ~ gear + qsec, data = mtcars)
  corners <- stats::predict(m, expand.grid(gear = c(3, 5), qsec = c(14.5, 22.9)))
  expect_equal(s$goal_range$lowest_reachable, min(corners))
  expect_equal(s$goal_range$highest_reachable, max(corners))
  expect_equal(s$goal_range$observed_mean, mean(mtcars$mpg))
  expect_match(lago_summary_text(s), "a goal should lie in that range", fixed = TRUE)
  expect_output(print(s), "Suggested start")
  expect_length(s$needed, 2)
})

test_that("the suggestion runs once the costs and the goal are added", {
  s <- lago_suggest_settings(mtcars, "mpg", intervention_components = c("gear", "qsec"))
  args <- c(list(data = mtcars), s$arguments, list(
    cost_list_of_vectors = list(c(0, 4), c(4, 6)), outcome_goal = 25, quiet = TRUE
  ))
  r <- suppressWarnings(do.call(lago_optimization, args))
  expect_s3_class(r, "lago")
})

test_that("a binary outcome is found, and its goal range is a probability", {
  d <- mtcars
  d$vs <- as.logical(d$vs)
  s <- lago_suggest_settings(d, "vs", intervention_components = "mpg")
  expect_identical(s$arguments$outcome_type, "binary")
  expect_true(s$goal_range$lowest_reachable >= 0 && s$goal_range$highest_reachable <= 1)
  expect_identical(lago_suggest_settings(mtcars, "vs", intervention_components = "wt")$arguments$outcome_type, "binary")
  expect_identical(
    lago_suggest_settings(mtcars, "vs", outcome_type = "continuous", intervention_components = "wt")$arguments$outcome_type,
    "continuous"
  )
})

test_that("components are suggested from the numeric columns, leaving out the named ones", {
  d <- data.frame(
    y = c(1, 2, 3, 4, 5, 6), a = c(1, 2, 3, 4, 5, 7), b = c(-1, 0, 2, 1, 3, 5),
    center = c(1, 1, 2, 2, 3, 3), period = c(1, 2, 1, 2, 1, 2), txt = letters[1:6]
  )
  s <- lago_suggest_settings(d, "y")
  expect_identical(s$arguments$intervention_components, c("a", "b"))
  expect_identical(s$special_columns, c("center", "period"))
  expect_identical(unname(s$arguments$intervention_lower_bounds[["b"]]), 0)
  expect_true(any(grepl("lower bound of 'b' is 0", s$notes)))
  expect_true(any(grepl("center effects", s$notes)))
  expect_true(any(grepl("time effects", s$notes)))
})

test_that("a component with no observed values has no goal range and is listed as needed", {
  d <- data.frame(y = c(1, 2, 3, 4), a = c(1, 2, 3, 4), b = NA_real_)
  s <- lago_suggest_settings(d, "y", intervention_components = c("a", "b"))
  expect_null(s$goal_range)
  expect_length(s$needed, 3)
  expect_false(grepl("goal should lie", lago_summary_text(s)))
})

test_that("a model that does not fit gives a note instead of a goal range", {
  d <- mtcars
  d$gear2 <- d$gear * 2
  s <- lago_suggest_settings(d, "mpg", intervention_components = c("gear", "gear2"))
  expect_null(s$goal_range)
  expect_true(any(grepl("There is no goal range", s$notes)))
})

test_that("bad inputs are refused with a code", {
  code <- function(expr) tryCatch(expr, lago_error = function(e) e$code)
  expect_identical(code(lago_suggest_settings(list(), "y")), "data_not_data_frame")
  expect_identical(code(lago_suggest_settings(mtcars, "nope")), "column_not_found")
  expect_identical(code(lago_suggest_settings(mtcars, "mpg", outcome_type = "count")), "outcome_type_invalid")
  expect_identical(code(lago_suggest_settings(mtcars, "mpg", intervention_components = "nope")), "column_not_found")
  expect_identical(code(lago_suggest_settings(data.frame(y = 1:3, t = c("a", "b", "c")), "y")), "length_mismatch")
})

test_that("the suggestion becomes a list and JSON with a fixed shape", {
  s <- lago_suggest_settings(mtcars, "mpg", intervention_components = c("gear", "qsec"))
  x <- lago_as_list(s)
  expect_identical(x$kind, "lago_suggestion")
  expect_identical(x$arguments$intervention_upper_bounds, list(gear = 5, qsec = 22.9))
  expect_identical(x$arguments$confidence_set_grid_step_size$gear, 0.1)
  back <- jsonlite::fromJSON(lago_to_json(s))
  expect_equal(back$goal_range$highest_reachable, s$goal_range$highest_reachable)
})

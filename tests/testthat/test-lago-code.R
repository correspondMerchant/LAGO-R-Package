# lago_code() and the r_code and about fields of lago_as_list()

code_args <- list(
  data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
  glm_family = "gaussian", link = "identity",
  intervention_components = c("gear", "qsec"),
  intervention_lower_bounds = c(3, 14), intervention_upper_bounds = c(5, 23),
  cost_list_of_vectors = list(c(0, 4), c(4, 6)), outcome_goal = 25,
  include_confidence_set = FALSE, quiet = TRUE
)

# run code in a new environment that has mtcars as `data`, and give `result`
run_code <- function(code) {
  env <- new.env()
  env$data <- mtcars
  utils::capture.output(eval(parse(text = code), env))
  env$result
}

# a result as a list, without the summary, whose rounding could differ
listed <- function(x) {
  l <- lago_as_list(x)
  l[setdiff(names(l), "summary")]
}

test_that("the code of an optimization gives the same result again", {
  res <- do.call(lago_optimization, code_args)
  code <- lago_code(res)
  expect_type(code, "character")
  expect_length(code, 1)
  lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
  expect_identical(lines[1:3], c(
    "library(LAGOtrials)", "# `data` is the data frame of the analysis",
    "result <- lago_optimization("
  ))
  expect_identical(lines[4], "  data = data,")
  expect_true("  cost_list_of_vectors = list(c(0, 4), c(4, 6))," %in% lines)
  expect_identical(listed(run_code(code)), listed(res))
  # quiet and the arguments left at their default are left out
  expect_false(any(grepl("quiet|confidence_set_alpha|include_time_effects", lines)))
  expect_true(any(grepl("include_confidence_set = FALSE", lines, fixed = TRUE)))
})

test_that("data_code gives the line that makes the data", {
  res <- do.call(lago_optimization, code_args)
  code <- lago_code(res, data_code = "mtcars")
  expect_match(code, "library(LAGOtrials)\ndata <- mtcars\nresult <- lago_optimization(", fixed = TRUE)
  env <- new.env()
  utils::capture.output(eval(parse(text = code), env))
  expect_identical(listed(env$result), listed(res))
  for (bad in list(1, c("a", "b"), NA_character_, "")) {
    e <- expect_error(lago_code(res, data_code = bad), class = "lago_error_data_code_invalid")
    expect_identical(e$argument, "data_code")
  }
})

test_that("the code of a sweep and of a budget search gives the same result again", {
  res <- do.call(lago_optimization, code_args)
  swept <- lago_sensitivity(res, parameter = "outcome_goal", values = c(22, 24))
  code <- lago_code(swept)
  expect_match(code, "result <- lago_sensitivity(", fixed = TRUE)
  expect_match(code, "  parameter = \"outcome_goal\",\n  values = c(22, 24)\n)", fixed = TRUE)
  expect_identical(listed(run_code(code)), listed(swept))
  bought <- lago_budget(res, budget = 100, n_grid = 5L)
  code <- lago_code(bought)
  expect_match(code, "  budget = 100,\n  n_grid = 5L\n)", fixed = TRUE)
  expect_identical(listed(run_code(code)), listed(bought))
  # the default grid is left out
  args <- code_args[names(code_args) != "outcome_goal"]
  bought <- do.call(lago_budget, c(args, list(budget = 100)))
  expect_false(grepl("n_grid", lago_code(bought), fixed = TRUE))
})

test_that("lago_code() refuses what is not a result, or a result without its call", {
  e <- expect_error(lago_code(mtcars), class = "lago_error_not_a_lago_result")
  expect_match(conditionMessage(e), "'data.frame'", fixed = TRUE)
  res <- do.call(lago_optimization, code_args)
  attr(res, "lago_call_args") <- NULL
  e <- expect_error(lago_code(res), class = "lago_error_result_without_call")
  expect_match(e$fix, "lago_optimization()", fixed = TRUE)
  # a result from an older version lists with r_code null
  expect_null(lago_as_list(res)$r_code)
  expect_identical(jsonlite::fromJSON(lago_to_json(res), simplifyVector = FALSE)$r_code, NULL)
})

test_that("every result says the package version and how to cite it", {
  res <- do.call(lago_optimization, code_args)
  about <- lago_as_list(res)$about
  expect_identical(about$package, "LAGOtrials")
  expect_identical(about$version, as.character(utils::packageVersion("LAGOtrials")))
  expect_match(about$cite$software, paste("R package version", about$version), fixed = TRUE)
  expect_match(about$cite$software, "^Bing A, Bui M, Cui J\\. LAGOtrials: ")
  expect_match(about$cite$method, "https://doi.org/10.1093/biomtc/ujaf061", fixed = TRUE)
  swept <- lago_sensitivity(res, parameter = "outcome_goal", values = 24)
  bought <- lago_budget(res, budget = 100, n_grid = 3L)
  check <- do.call(lago_check_settings, code_args[names(code_args) != "quiet"])
  suggested <- lago_suggest_settings(mtcars, outcome_name = "mpg")
  for (x in list(swept, bought, check, suggested)) {
    expect_identical(lago_as_list(x)$about, about)
  }
  for (x in list(swept, bought)) expect_type(lago_as_list(x)$r_code, "character")
  expect_null(lago_as_list(check)$r_code)
})

test_that("an argument lago_optimization() does not have is kept unless NULL", {
  expect_identical(.lago_code_args(list(extra = 1, unused = NULL)), list(extra = 1))
})

# The tools of lago_tools() and the server of lago_mcp_server(). No test
# starts a real server: mcptools::mcp_server() is mocked.

skip_if_not_installed("ellmer")
skip_if_not_installed("mcptools")

mcp_rows <- function(data) {
  unname(lapply(seq_len(nrow(data)), function(i) as.list(data[i, , drop = FALSE])))
}

from_json <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)

mcp_args <- list(
  outcome_name = "mpg", outcome_type = "continuous",
  glm_family = "gaussian", link = "identity",
  intervention_components = c("gear", "qsec"),
  intervention_lower_bounds = c(3, 14), intervention_upper_bounds = c(5, 23)
)

# the fields of a result that a tool and a direct call share, without the
# summary, whose rounded numbers could differ in the last digit
mcp_core <- function(x) x[setdiff(names(x), c("summary", "warnings"))]

test_that("lago_tools() gives the six tools, each with a description", {
  tools <- lago_tools()
  expected <- c(
    "describe_data", "suggest_settings", "check_settings", "optimize",
    "sensitivity", "budget"
  )
  expect_named(tools, expected)
  expect_identical(unname(vapply(tools, function(t) t@name, character(1))), expected)
  for (t in tools) {
    expect_true(inherits(t, "ellmer::ToolDef"))
    expect_true(nzchar(t@description))
    expect_match(t@description, "describe_data, suggest_settings, check_settings, then optimize", fixed = TRUE)
    expect_true(all(c("data_csv", "data_records") %in% names(t@arguments@properties)))
    descriptions <- vapply(t@arguments@properties, function(p) p@description, character(1))
    expect_true(all(nzchar(descriptions)))
  }
  expect_true(inherits(tools$optimize@arguments@properties$data_records, "ellmer::TypeJsonSchema"))
  expect_true(inherits(tools$optimize@arguments@properties$cost_list_of_vectors, "ellmer::TypeArray"))
  expect_true("fit_model" %in% names(tools$check_settings@arguments@properties))
  expect_true(all(c("parameter", "values") %in% names(tools$sensitivity@arguments@properties)))
  expect_true(all(c("budget", "n_grid") %in% names(tools$budget@arguments@properties)))
  expect_false("outcome_goal" %in% names(tools$budget@arguments@properties))
})

test_that("lago_tools(json_text = TRUE) asks for the nested arguments as JSON text", {
  tools <- lago_tools(json_text = TRUE)
  props <- tools$optimize@arguments@properties
  expect_identical(props$data_records@type, "string")
  expect_identical(props$cost_list_of_vectors@type, "string")
  rows <- as.character(jsonlite::toJSON(mtcars, digits = I(17)))
  out <- from_json(do.call(tools$optimize, c(mcp_args, list(
    data_records = rows, cost_list_of_vectors = "[[0, 4], [4, 6]]",
    outcome_goal = 25, include_confidence_set = FALSE
  ))))
  direct <- do.call(lago_optimization, c(mcp_args, list(
    data = mtcars, cost_list_of_vectors = list(c(0, 4), c(4, 6)),
    outcome_goal = 25, include_confidence_set = FALSE, quiet = TRUE
  )))
  expect_equal(out$recommendation, from_json(lago_to_json(direct))$recommendation, tolerance = 1e-5)
  e <- expect_error(lago_tools(json_text = NA), class = "lago_error")
  expect_identical(e$code, "not_true_false")
})

test_that("describe_data gives the type, the range and the missing values of each column", {
  data <- data.frame(
    y = c(1, 0, 1, NA), dose = c(2.5, 3, 4, 1), arm = c("a", "b", "a", "b"),
    flag = c(TRUE, FALSE, NA, TRUE), stringsAsFactors = FALSE
  )
  out <- from_json(lago_tools()$describe_data(data_records = mcp_rows(data)))
  expect_identical(out$n_rows, 4L)
  expect_identical(out$warnings, list())
  cols <- stats::setNames(out$columns, vapply(out$columns, function(c) c$name, character(1)))
  expect_identical(cols$y$type, "numeric")
  expect_true(cols$y$binary)
  expect_identical(cols$y$n_missing, 1L)
  expect_identical(cols$dose$min, 1L)
  expect_identical(cols$dose$max, 4L)
  expect_identical(cols$arm$type, "text")
  expect_identical(cols$arm$n_distinct, 2L)
  expect_null(cols$arm$min)
  expect_identical(cols$flag$type, "logical")
  expect_true(cols$flag$binary)
})

test_that("describe_data reads the data as a data frame, JSON text or a CSV file", {
  tool <- lago_tools()$describe_data
  from_frame <- from_json(tool(data_records = mtcars))
  expect_identical(from_frame$n_rows, 32L)
  from_text <- from_json(tool(data_records = as.character(jsonlite::toJSON(mtcars[1:3, ]))))
  expect_identical(from_text$n_rows, 3L)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  utils::write.csv(mtcars[, c("mpg", "gear")], path, row.names = FALSE)
  from_csv <- from_json(tool(data_csv = path))
  expect_identical(from_csv$n_rows, 32L)
  expect_identical(vapply(from_csv$columns, function(c) c$name, character(1)), c("mpg", "gear"))
})

test_that("optimize gives the result of lago_optimization()", {
  out <- from_json(do.call(lago_tools()$optimize, c(mcp_args, list(
    data_records = mcp_rows(mtcars), outcome_goal = 25,
    cost_list_of_vectors = list(list(0, 4), list(4, 6))
  ))))
  direct <- do.call(lago_optimization, c(mcp_args, list(
    data = mtcars, outcome_goal = 25,
    cost_list_of_vectors = list(c(0, 4), c(4, 6)), quiet = TRUE
  )))
  expected <- from_json(lago_to_json(direct))
  expect_identical(out$kind, "lago_optimization")
  expect_identical(out$warnings, list())
  expect_true(out$recommendation$goal_reached)
  expect_equal(mcp_core(out), mcp_core(expected), tolerance = 1e-5)
})

test_that("suggest_settings and check_settings give the results of the package functions", {
  tools <- lago_tools()
  rows <- mcp_rows(mtcars)
  suggested <- from_json(tools$suggest_settings(
    data_records = rows, outcome_name = "mpg", intervention_components = list("gear", "qsec")
  ))
  direct <- lago_suggest_settings(mtcars, "mpg", intervention_components = c("gear", "qsec"))
  expect_equal(mcp_core(suggested), mcp_core(from_json(lago_to_json(direct))), tolerance = 1e-5)

  checked <- from_json(do.call(tools$check_settings, c(mcp_args, list(
    data_records = rows, unit_costs = c(4, 6), outcome_goal = 25, fit_model = FALSE
  ))))
  direct <- do.call(lago_check_settings, c(mcp_args, list(
    data = mtcars, unit_costs = c(4, 6), outcome_goal = 25, fit_model = FALSE
  )))
  expect_true(checked$ok)
  expect_equal(mcp_core(checked), mcp_core(from_json(lago_to_json(direct))), tolerance = 1e-5)

  # a problem with the settings is in problem, with its code and fix
  bad <- from_json(do.call(tools$check_settings, c(mcp_args[names(mcp_args) != "intervention_lower_bounds"], list(
    data_records = rows, intervention_lower_bounds = c(6, 14),
    unit_costs = c(4, 6), outcome_goal = 25
  ))))
  expect_false(bad$ok)
  expect_identical(bad$problem$code, "bounds_order")
  expect_true(nzchar(bad$problem$fix))
})

test_that("sensitivity and budget give the results of the package functions", {
  tools <- lago_tools()
  rows <- mcp_rows(mtcars)
  costs <- list(unit_costs = c(4, 6), default_cost_fxn_type = "linear")
  swept <- from_json(do.call(tools$sensitivity, c(mcp_args, costs, list(
    data_records = rows, outcome_goal = 25, parameter = "outcome_goal", values = list(24, 26)
  ))))
  direct <- do.call(lago_sensitivity, c(mcp_args, costs, list(
    data = mtcars, outcome_goal = 25, parameter = "outcome_goal", values = c(24, 26)
  )))
  expect_identical(swept$kind, "lago_sensitivity")
  expect_equal(mcp_core(swept), mcp_core(from_json(lago_to_json(direct))), tolerance = 1e-5)

  bought <- from_json(do.call(tools$budget, c(mcp_args, costs, list(
    data_records = rows, budget = 100, n_grid = 5L
  ))))
  direct <- do.call(lago_budget, c(mcp_args, costs, list(data = mtcars, budget = 100, n_grid = 5L)))
  expect_identical(bought$kind, "lago_budget")
  expect_equal(mcp_core(bought), mcp_core(from_json(lago_to_json(direct))), tolerance = 1e-5)
})

test_that("a refused input gives a JSON error with its code, argument and fix", {
  tools <- lago_tools()
  rows <- mcp_rows(mtcars)
  refused <- function(out, code, argument) {
    out <- from_json(out)
    expect_named(out, c("error", "code", "argument", "fix", "warnings"))
    expect_identical(out$code, code)
    expect_identical(out$argument, argument)
    expect_true(nzchar(out$fix))
    expect_true(nzchar(out$error))
    expect_true(code %in% lago_error_codes()$code)
  }
  refused(do.call(tools$optimize, c(mcp_args[names(mcp_args) != "intervention_lower_bounds"], list(
    data_records = rows, intervention_lower_bounds = c(6, 14),
    unit_costs = c(4, 6), outcome_goal = 25
  ))), "bounds_order", "intervention_upper_bounds")
  refused(tools$describe_data(), "data_null", "data_records")
  refused(tools$describe_data(data_csv = "x.csv", data_records = rows), "data_given_twice", "data_csv")
  refused(tools$describe_data(data_csv = tempdir()), "data_csv_unreadable", "data_csv")
  refused(tools$describe_data(data_records = list()), "data_empty", "data_records")
  # mcptools flattens a list of rows into a vector without names
  refused(tools$describe_data(data_records = c(21, 6, 22, 4)), "argument_invalid", "data_records")
  refused(tools$describe_data(data_records = "[{\"a\": 1"), "argument_invalid", "data_records")
  refused(do.call(tools$optimize, c(mcp_args, list(
    data_records = rows, unit_costs = c(4, 6), cost_list_of_vectors = list(c(0, 4), c(4, 6)),
    outcome_goal = 25
  ))), "costs_given_twice", "cost_list_of_vectors")
  refused(do.call(tools$optimize, c(mcp_args, list(
    data_records = rows, cost_list_of_vectors = c(0, 4, 4, 6), outcome_goal = 25
  ))), "argument_invalid", "cost_list_of_vectors")
})

test_that("an error without a code and the warnings before it are in the JSON error", {
  local_mocked_bindings(lago_suggest_settings = function(...) {
    warning("a warning first")
    stop("something else went wrong")
  })
  out <- from_json(lago_tools()$suggest_settings(data_records = mcp_rows(mtcars), outcome_name = "mpg"))
  expect_identical(out$error, "something else went wrong")
  expect_null(out$code)
  expect_null(out$argument)
  expect_null(out$fix)
  expect_identical(out$warnings, list("a warning first"))
})

test_that("a result keeps the warnings, and nothing is printed", {
  local_mocked_bindings(.lago_mcp_describe = function(data) {
    cat("printed text\n")
    warning("a warning")
    warning("a warning")
    list(n_rows = nrow(data))
  })
  tool <- lago_tools()$describe_data
  expect_silent(out <- tool(data_records = mtcars))
  expect_identical(from_json(out)$warnings, list("a warning"))
})

test_that("the tools and the server stop with package_missing without ellmer or mcptools", {
  local_mocked_bindings(.lago_missing_packages = function(pkgs) pkgs)
  e <- expect_error(lago_tools(), class = "lago_error_package_missing")
  expect_match(conditionMessage(e), "'ellmer'", fixed = TRUE)
  expect_match(e$fix, "install.packages", fixed = TRUE)
  e <- expect_error(lago_mcp_server(), class = "lago_error_package_missing")
  expect_match(conditionMessage(e), "'ellmer' and 'mcptools'", fixed = TRUE)
})

test_that("lago_mcp_server() serves the LAGO tools over stdio, with no session tools", {
  called <- NULL
  local_mocked_bindings(
    mcp_server = function(tools = NULL, ..., type = c("stdio", "http"),
                          host = "127.0.0.1", port = 8080L, session_tools = TRUE) {
      called <<- c(list(tools = tools, type = type, session_tools = session_tools), list(...))
      invisible(NULL)
    },
    .package = "mcptools"
  )
  lago_mcp_server()
  expect_identical(called$type, "stdio")
  expect_false(called$session_tools)
  expect_named(called, c("tools", "type", "session_tools"))
  expect_named(called$tools, names(lago_tools()))
  # mcptools flattens nested lists, so the server asks for them as JSON text
  expect_identical(called$tools$optimize@arguments@properties$data_records@type, "string")
})

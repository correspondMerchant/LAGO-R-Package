# The tools of lago_tools() and the server of lago_mcp_server(). No test
# starts a real server: mcptools::mcp_server() is mocked, and the progress
# test gives a request to the request handler of mcptools, with what it
# writes to the standard output mocked.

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
mcp_core <- function(x) x[setdiff(names(x), c("summary", "warnings", "result_id"))]

test_that("lago_tools() gives the nine tools, each with a description", {
  tools <- lago_tools()
  from_result <- c("sensitivity_from_result", "budget_from_result")
  expected <- c(
    "load_data", "describe_data", "suggest_settings", "check_settings", "optimize",
    "sensitivity", "budget", from_result
  )
  expect_named(tools, expected)
  expect_identical(unname(vapply(tools, function(t) t@name, character(1))), expected)
  for (t in tools) {
    expect_true(inherits(t, "ellmer::ToolDef"))
    expect_true(nzchar(t@description))
    expect_match(t@description, "load_data, describe_data, suggest_settings, check_settings, then optimize", fixed = TRUE)
    takes_data <- !t@name %in% from_result
    expect_identical(all(c("data_csv", "data_records") %in% names(t@arguments@properties)), takes_data)
    expect_identical("dataset_id" %in% names(t@arguments@properties), takes_data && t@name != "load_data")
    expect_identical("result_id" %in% names(t@arguments@properties), !takes_data)
    expect_identical(
      "include_plot" %in% names(t@arguments@properties),
      t@name %in% c("optimize", "sensitivity", "budget", from_result)
    )
    descriptions <- vapply(t@arguments@properties, function(p) p@description, character(1))
    expect_true(all(nzchar(descriptions)))
    # a title, and the marks of a tool that only reads
    expect_true(nzchar(t@annotations$title))
    expect_identical(t@annotations[c("read_only_hint", "open_world_hint", "idempotent_hint")], list(
      read_only_hint = TRUE, open_world_hint = FALSE, idempotent_hint = TRUE
    ))
  }
  expect_identical("example" %in% names(tools$load_data@arguments@properties), TRUE)
  expect_false("example" %in% names(tools$describe_data@arguments@properties))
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

test_that("load_data keeps the data, and every tool takes its dataset_id", {
  tools <- lago_tools()
  rows <- mcp_rows(mtcars)
  loaded <- from_json(tools$load_data(data_records = rows))
  expect_match(loaded$dataset_id, "^ds_[0-9a-f]{12}$")
  described <- from_json(tools$describe_data(data_records = rows))
  expect_identical(loaded[names(described)], described)
  # the same data gives the same id, from rows or from a CSV file
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(mtcars, path, row.names = FALSE)
  expect_identical(from_json(tools$load_data(data_csv = path))$dataset_id, loaded$dataset_id)
  id <- loaded$dataset_id
  expect_identical(from_json(tools$describe_data(dataset_id = id)), described)
  costs <- list(unit_costs = c(4, 6), outcome_goal = 25, include_confidence_set = FALSE)
  by_id <- from_json(do.call(tools$optimize, c(mcp_args, costs, list(dataset_id = id))))
  by_rows <- from_json(do.call(tools$optimize, c(mcp_args, costs, list(data_records = rows))))
  expect_identical(mcp_core(by_id), mcp_core(by_rows))
  suggested <- from_json(tools$suggest_settings(dataset_id = id, outcome_name = "mpg"))
  expect_identical(suggested$kind, "lago_suggestion")
})

test_that("load_data loads an example dataset of the package by its name", {
  tools <- lago_tools()
  loaded <- from_json(tools$load_data(example = "BB_data"))
  expect_identical(loaded$n_rows, nrow(BB_data))
  expect_identical(from_json(tools$describe_data(dataset_id = loaded$dataset_id)), loaded[-1])
  for (name in .lago_mcp_examples) expect_true(is.data.frame(getExportedValue("LAGOtrials", name)))
  out <- from_json(tools$load_data(example = "BB_data", data_records = mtcars))
  expect_identical(out$code, "data_given_twice")
  expect_identical(out$argument, "example")
  out <- from_json(tools$load_data(example = "mtcars"))
  expect_identical(out$code, "argument_invalid")
  expect_match(out$error, "BB_data, BB_proportions, main_pulesa_data, new_pulesa_data.", fixed = TRUE)
})

test_that("a dataset_id the tools do not keep gives dataset_unknown", {
  tools <- lago_tools()
  out <- from_json(tools$describe_data(dataset_id = "ds_000000000000"))
  expect_identical(out$code, "dataset_unknown")
  expect_identical(out$argument, "dataset_id")
  expect_match(out$error, "It keeps: none.", fixed = TRUE)
  expect_match(out$fix, "load_data", fixed = TRUE)
  id <- from_json(tools$load_data(data_records = mtcars))$dataset_id
  expect_match(from_json(tools$describe_data(dataset_id = "ds_x"))$error, paste0("It keeps: ", id, "."), fixed = TRUE)
  # each call of lago_tools() keeps its own data
  expect_identical(from_json(lago_tools()$describe_data(dataset_id = id))$code, "dataset_unknown")
  out <- from_json(tools$describe_data(dataset_id = id, data_records = mtcars))
  expect_identical(out$code, "data_given_twice")
  expect_match(out$error, "'dataset_id'", fixed = TRUE)
  expect_identical(from_json(tools$describe_data(dataset_id = 3))$code, "argument_invalid")
  expect_match(from_json(tools$describe_data())$error, "'dataset_id', from load_data", fixed = TRUE)
})

test_that("load_data keeps the 20 data sets used last", {
  tools <- lago_tools()
  ids <- vapply(1:21, function(i) {
    from_json(tools$load_data(data_records = data.frame(y = i, x = 1)))$dataset_id
  }, character(1))
  expect_length(unique(ids), 21)
  expect_identical(from_json(tools$describe_data(dataset_id = ids[1]))$code, "dataset_unknown")
  # using a data set keeps it longer
  expect_identical(from_json(tools$describe_data(dataset_id = ids[2]))$n_rows, 1L)
  tools$load_data(data_records = data.frame(y = 22, x = 1))
  expect_identical(from_json(tools$describe_data(dataset_id = ids[2]))$n_rows, 1L)
  expect_identical(from_json(tools$describe_data(dataset_id = ids[3]))$code, "dataset_unknown")
})

test_that("include_plot returns the plot as a PNG image beside the JSON", {
  tools <- lago_tools()
  args <- c(mcp_args, list(
    data_records = mcp_rows(mtcars), unit_costs = c(4, 6), outcome_goal = 22,
    confidence_set_grid_step_size = c(1, 1)
  ))
  out <- do.call(tools$optimize, c(args, include_plot = TRUE))
  expect_length(out, 2)
  expect_true(inherits(out[[1]], "ellmer::ContentText"))
  expect_true(inherits(out[[2]], "ellmer::ContentImageInline"))
  expect_identical(out[[2]]@type, "image/png")
  png <- jsonlite::base64_dec(out[[2]]@data)
  expect_identical(png[1:4], as.raw(c(0x89, 0x50, 0x4e, 0x47)))
  plain <- from_json(do.call(tools$optimize, args))
  expect_identical(mcp_core(from_json(out[[1]]@text)), mcp_core(plain))
  expect_identical(mcp_core(from_json(do.call(tools$optimize, c(args, include_plot = FALSE)))), mcp_core(plain))
  swept <- do.call(tools$sensitivity, c(
    args[names(args) != "confidence_set_grid_step_size"],
    list(parameter = "outcome_goal", values = c(21, 22), include_plot = TRUE)
  ))
  expect_true(inherits(swept[[2]], "ellmer::ContentImageInline"))
  bought <- do.call(tools$budget, c(
    args[!names(args) %in% c("outcome_goal", "confidence_set_grid_step_size")],
    list(budget = 100, n_grid = 5L, include_plot = TRUE)
  ))
  expect_true(inherits(bought[[2]], "ellmer::ContentImageInline"))
})

test_that("with nothing to plot, include_plot gives plot_note and no image", {
  tools <- lago_tools()
  args <- c(mcp_args, list(
    data_records = mcp_rows(mtcars), unit_costs = c(4, 6), outcome_goal = 22,
    include_confidence_set = FALSE
  ))
  out <- do.call(tools$optimize, c(args, include_plot = TRUE))
  expect_true(is.character(out))
  expect_match(from_json(out)$plot_note, "No confidence set to plot", fixed = TRUE)
  expect_null(from_json(do.call(tools$optimize, args))$plot_note)
  # a plot that fails gives its error as the note
  failed <- .lago_plot_png(NULL, draw = function(x) stop("cannot draw this"))
  expect_identical(failed, list(png = raw(0), note = "cannot draw this"))
  refused <- from_json(do.call(tools$optimize, c(args, include_plot = "yes")))
  expect_identical(refused$code, "argument_invalid")
  expect_identical(refused$argument, "include_plot")
})

test_that("a plot that draws nothing and says nothing gives the default note", {
  drawn <- .lago_plot_png(NULL, draw = function(x) invisible(NULL))
  expect_identical(drawn, list(png = raw(0), note = "There is nothing to plot for this result."))
  # the warnings of a drawing are dropped
  drawn <- .lago_plot_png(NULL, draw = function(x) {
    warning("a drawing warning")
    graphics::plot.new()
  })
  expect_gt(length(drawn$png), 0)
  expect_identical(drawn$note, "")
  # a ggplot counts as drawn too, and the hooks are put back after
  hooks <- list(getHook("plot.new"), getHook("grid.newpage"))
  drawn <- .lago_plot_png(NULL, draw = function(x) ggplot2::ggplot())
  expect_gt(length(drawn$png), 0)
  expect_identical(list(getHook("plot.new"), getHook("grid.newpage")), hooks)
})

test_that("the server sends progress for a tool call with a progress token", {
  skip_on_cran() # it runs the request handler of mcptools, which is internal
  mcp <- asNamespace("mcptools")
  skip_if_not(all(c("handle_message_from_client", "set_server_tools", "the") %in% ls(mcp)))
  sent <- list()
  notes <- character(0)
  local_mocked_bindings(cat_json = function(x) sent[[length(sent) + 1]] <<- x, .package = "mcptools")
  local_mocked_bindings(.lago_mcp_notify = function(text) notes <<- c(notes, text))
  state <- mcp$the
  old <- list(tools = state$server_tools, sessions = state$sessions_enabled)
  on.exit({
    state$server_tools <- old$tools
    state$sessions_enabled <- old$sessions
  })
  state$sessions_enabled <- FALSE
  mcp$set_server_tools(lago_tools(json_text = TRUE), session_tools = FALSE)
  arguments <- list(
    data_records = as.character(jsonlite::toJSON(mtcars, digits = I(17))),
    outcome_name = "mpg", outcome_type = "continuous", glm_family = "gaussian",
    link = "identity", intervention_components = list("gear", "qsec"),
    intervention_lower_bounds = list(3, 14), intervention_upper_bounds = list(5, 23),
    unit_costs = list(4, 6), outcome_goal = 22, parameter = "outcome_goal",
    values = list(21, 22, 23), include_plot = TRUE
  )
  call <- function(name, arguments, meta = NULL) {
    params <- list(name = name, arguments = arguments)
    if (!is.null(meta)) params[["_meta"]] <- meta
    request <- list(jsonrpc = "2.0", id = 7, method = "tools/call", params = params)
    mcp$handle_message_from_client(as.character(jsonlite::toJSON(request, auto_unbox = TRUE, digits = NA)))
    sent[[length(sent)]]$result
  }
  result <- call("sensitivity", arguments, list(progressToken = "tok-1"))
  expect_false(result$isError)
  expect_identical(vapply(result$content, function(b) b$type, character(1)), c("text", "image"))
  expect_identical(result$content[[2]]$mimeType, "image/png")
  progress <- lapply(notes, from_json)
  expect_identical(unique(vapply(progress, function(p) p$method, character(1))), "notifications/progress")
  expect_identical(vapply(progress, function(p) p$params$progressToken, character(1)), rep("tok-1", 3))
  expect_identical(vapply(progress, function(p) p$params$progress, numeric(1)), c(1, 2, 3))
  expect_identical(vapply(progress, function(p) p$params$total, numeric(1)), c(3, 3, 3))
  expect_identical(progress[[3]]$params$message, "run 3 of 3")
  # a budget search has no total, and a numeric token is kept as a number
  notes <- character(0)
  budget_args <- arguments[!names(arguments) %in% c("outcome_goal", "parameter", "values", "include_plot")]
  result <- call("budget", c(budget_args, list(budget = 100, n_grid = 3L)), list(progressToken = 5))
  expect_false(result$isError)
  progress <- lapply(notes, from_json)
  expect_gt(length(progress), 3)
  expect_identical(progress[[1]]$params$progressToken, 5L)
  expect_null(progress[[1]]$params$total)
  expect_identical(progress[[1]]$params$message, "budget search: 1 run(s) done")
  # no token, no progress, and the option is put back
  notes <- character(0)
  call("sensitivity", arguments[names(arguments) != "include_plot"])
  expect_length(notes, 0)
  call("sensitivity", arguments[names(arguments) != "include_plot"], list(other = 1))
  expect_length(notes, 0)
  expect_null(getOption("lago.progress"))
})

test_that("a tool called outside an MCP server sends no progress", {
  local_mocked_bindings(.lago_mcp_notify = function(text) stop("no progress expected"))
  out <- from_json(do.call(lago_tools()$sensitivity, c(mcp_args, list(
    data_records = mcp_rows(mtcars), unit_costs = c(4, 6), outcome_goal = 22,
    parameter = "outcome_goal", values = c(21, 22)
  ))))
  expect_identical(out$kind, "lago_sensitivity")
  # without nanonext, there is no progress
  loadNamespace("mcptools")
  local_mocked_bindings(.lago_missing_packages = function(pkgs) pkgs)
  expect_null(.lago_mcp_progress_token())
  expect_identical(
    from_json(.lago_mcp_progress_json("t", 2, NA_real_, "m"))$params,
    list(progressToken = "t", progress = 2L, message = "m")
  )
})

test_that("with data_csv, r_code reads the same file and gives the same result", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(mtcars, path, row.names = FALSE)
  args <- c(mcp_args, list(unit_costs = c(4, 6), outcome_goal = 25, include_confidence_set = FALSE))
  out <- from_json(do.call(lago_tools()$optimize, c(args, data_csv = path)))
  expect_match(out$r_code, paste0("data <- read.csv(", deparse1(path), ", check.names = FALSE)"), fixed = TRUE)
  env <- new.env()
  utils::capture.output(eval(parse(text = out$r_code), env))
  expect_identical(out$recommendation, from_json(lago_to_json(env$result))$recommendation)
  # with the rows, the code says what data is
  rows <- from_json(do.call(lago_tools()$optimize, c(args, list(data_records = mcp_rows(mtcars)))))
  expect_match(rows$r_code, "# `data` is the data frame of the analysis", fixed = TRUE)
})

test_that("optimize gives a result_id the from-result tools run from", {
  tools <- lago_tools()
  rows <- mcp_rows(mtcars)
  args <- c(mcp_args, list(unit_costs = c(4, 6), outcome_goal = 22))
  opt <- from_json(do.call(tools$optimize, c(args, list(data_records = rows, include_confidence_set = FALSE))))
  expect_identical(opt$result_id, "res_000001")
  swept <- from_json(tools$sensitivity_from_result(
    result_id = opt$result_id, parameter = "outcome_goal", values = c(21, 23)
  ))
  direct <- from_json(do.call(tools$sensitivity, c(args, list(
    data_records = rows, parameter = "outcome_goal", values = c(21, 23)
  ))))
  expect_identical(swept$runs, direct$runs)
  expect_match(swept$r_code, "result <- lago_sensitivity(", fixed = TRUE)
  args$outcome_goal <- NULL
  bought <- from_json(tools$budget_from_result(result_id = opt$result_id, budget = 150, n_grid = 5L))
  direct <- from_json(do.call(tools$budget, c(args, list(data_records = rows, budget = 150, n_grid = 5L))))
  expect_identical(bought$recommendation, direct$recommendation)
  expect_identical(bought$frontier, direct$frontier)
  # the default grid, and a plot
  plotted <- tools$budget_from_result(result_id = opt$result_id, budget = 150, include_plot = TRUE)
  expect_true(inherits(plotted[[2]], "ellmer::ContentImageInline"))
  expect_identical(length(from_json(plotted[[1]]@text)$frontier) > 5, TRUE)
})

test_that("a result_id the tools do not keep gives result_unknown", {
  tools <- lago_tools()
  out <- from_json(tools$sensitivity_from_result(result_id = "res_9", parameter = "outcome_goal", values = 1))
  expect_identical(out$code, "result_unknown")
  expect_identical(out$argument, "result_id")
  expect_match(out$error, "It keeps: none.", fixed = TRUE)
  expect_match(out$fix, "optimize", fixed = TRUE)
  expect_identical(from_json(tools$budget_from_result(result_id = 1, budget = 1))$code, "argument_invalid")
  # the tools keep the 20 results made last, and using one keeps it longer
  store <- .lago_mcp_store()
  ids <- vapply(1:21, function(i) .lago_mcp_keep_result(store, i), character(1))
  expect_false(ids[1] %in% names(store$results))
  expect_identical(.lago_mcp_kept_result(store, ids[2]), 2L)
  .lago_mcp_keep_result(store, 22L)
  expect_true(ids[2] %in% names(store$results))
  expect_false(ids[3] %in% names(store$results))
  expect_identical(.lago_mcp_keep_result(store, 23L), "res_000023")
  e <- expect_error(.lago_mcp_kept_result(store, "res_x"), class = "lago_error_result_unknown")
  expect_match(conditionMessage(e), "It keeps: res_000005, ", fixed = TRUE)
})

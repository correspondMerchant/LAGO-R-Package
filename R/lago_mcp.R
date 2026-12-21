# Tools for AI agents, served from R with no Python: lago_tools() gives the
# tools as ellmer tool definitions, and lago_mcp_server() serves them to an
# MCP client over stdio with mcptools. They mirror the tools of the Python
# server in python/lago/mcp_server.py, with a smaller set of arguments.

#' LAGO tools for AI agents
#'
#' `lago_tools()` gives the LAGO functions as tools an AI agent can call, made
#' with [ellmer::tool()]. Register them with a chat, as in
#' `chat$register_tools(lago_tools())`, or serve them to an MCP client with
#' [lago_mcp_server()]. They mirror the tools of the Python MCP server in the
#' `python/` folder of the source, so an agent reads both the same way.
#'
#' The tools are, in the order an agent should call them:
#' * `load_data`: keeps the data, and gives a `dataset_id` the other tools
#'   take in place of the rows, so an agent sends the rows once. It also
#'   takes `example`, the name of an example dataset of the package, such as
#'   `"BB_data"`, to load in place of the data.
#' * `describe_data`: the columns of the data, with their types and ranges.
#' * `suggest_settings`: starting arguments read from the data, as
#'   [lago_suggest_settings()] gives them.
#' * `check_settings`: a fast check of the arguments of `optimize`, as
#'   [lago_check_settings()] gives it.
#' * `optimize`: one optimization, as [lago_optimization()] runs it.
#' * `sensitivity`: how the recommendation moves when one input changes, as
#'   [lago_sensitivity()] gives it.
#' * `budget`: the best outcome a budget can buy, as [lago_budget()] gives it.
#' * `sensitivity_from_result` and `budget_from_result`: the same as
#'   `sensitivity` and `budget`, for the result of an `optimize` call, named
#'   by the `result_id` it returned. They take `result_id` in place of the
#'   data and the model arguments, so those are not sent again. The tools of
#'   one call of `lago_tools()` keep the 20 results made last, and an id they
#'   do not keep gives the error code `result_unknown`.
#'
#' Each other tool takes the data as `data_csv`, the path of a CSV file, as
#' `data_records`, a list of row objects, or as `dataset_id`, the id
#' `load_data` gave. The tools of one call of `lago_tools()` share the data
#' `load_data` keeps, the 20 data sets used last, while the R session runs.
#' An id they do not keep gives the error code `dataset_unknown`. The model tools take the common
#' arguments of [lago_optimization()]: the outcome, the components and their
#' bounds, the costs as `cost_list_of_vectors` or `unit_costs`, the goals and
#' their intention, the family and link, center and time effects, the center
#' weights and, for `optimize` and `check_settings`, the confidence set.
#'
#' Each tool returns JSON text. A result has the shape [lago_as_list()] gives,
#' plus `warnings`, the warnings of the package, so an agent can pass them on
#' with the numbers. `describe_data` gives `n_rows`, `columns` and `warnings`.
#' When the package refuses the inputs, the tool does not fail: it returns a
#' JSON object with `error` (the message), `code` (from [lago_error_codes()]),
#' `argument` (the argument to change), `fix` (one sentence on how to fix it)
#' and `warnings`. `code`, `argument` and `fix` are `null` for an error that
#' has none.
#'
#' `optimize`, `sensitivity` and `budget` also take `include_plot`. When it is
#' true, the tool returns a list of two [ellmer::ContentText()] and
#' [ellmer::ContentImageInline()] objects instead: the JSON text, and the
#' plot of the result as a PNG image, which an MCP client gets as an image.
#' When there is nothing to plot, such as an empty confidence set, the tool
#' returns the JSON text alone, and its `plot_note` says why.
#'
#' Each tool has a title, and is marked as one that only reads, gives the
#' same answer to the same call and reaches no network, so a client may run
#' it without asking each time.
#'
#' A tool object can be called as a function, with the arguments of the tool,
#' as in `lago_tools()$describe_data(data_records = rows)`.
#'
#' @param json_text A boolean. Whether `data_records` and
#'   `cost_list_of_vectors`, which hold nested lists, take JSON text instead.
#'   Default `FALSE`. Use `TRUE` to serve the tools with
#'   [mcptools::mcp_server()], which flattens a nested list before a tool sees
#'   it. [lago_mcp_server()] sets it. A tool takes a list or JSON text either
#'   way, and `json_text` only changes what the tool asks for.
#' @return A named list of [ellmer::tool()] definitions, one per tool.
#' @seealso [lago_mcp_server()] to serve the tools to an MCP client.
#' @examples
#' if (requireNamespace("ellmer", quietly = TRUE)) {
#'   tools <- lago_tools()
#'   print(names(tools))
#'   rows <- unname(split(mtcars[1:5, c("mpg", "gear")], seq_len(5)))
#'   rows <- lapply(rows, as.list)
#'   tools$describe_data(data_records = rows)
#' }
#' @export
lago_tools <- function(json_text = FALSE) {
  .lago_need_packages("ellmer", "lago_tools()")
  if (!isTRUE(json_text) && !isFALSE(json_text)) {
    lago_abort("not_true_false",
      "'json_text' must be TRUE or FALSE.",
      argument = "json_text",
      fix = "Set json_text to TRUE or FALSE."
    )
  }
  types <- .lago_mcp_types(json_text)
  # the datasets load_data keeps, for the tools of this call only
  store <- .lago_mcp_store()
  data_args <- c("data_csv", "data_records", "dataset_id")
  model_args <- c(
    data_args, "outcome_name", "outcome_type", "intervention_components",
    "intervention_lower_bounds", "intervention_upper_bounds",
    "cost_list_of_vectors", "unit_costs", "default_cost_fxn_type",
    "outcome_goal_intention", "glm_family", "link",
    "include_center_effects", "center_effects_optimization_values",
    "center_weights_for_outcome_goal", "include_time_effects",
    "time_effect_optimization_value"
  )
  goal_args <- c(
    "outcome_goal", "power_goal", "num_centers_in_next_stage",
    "patients_per_center_in_next_stage"
  )
  set_args <- c(
    "include_confidence_set", "confidence_set_alpha",
    "confidence_set_grid_step_size"
  )
  plot_args <- "include_plot"
  suggest_types <- types[c(data_args, "outcome_name")]
  suggest_types$outcome_type <- ellmer::type_enum(c("binary", "continuous"),
    "The type of the outcome. Leave it out to read it from the data.",
    required = FALSE
  )
  suggest_types$intervention_components <- ellmer::type_array(ellmer::type_string(),
    "The names of the intervention component columns. Leave it out to use every numeric column other than the outcome.",
    required = FALSE
  )
  list(
    load_data = .lago_mcp_tool(
      "load_data", .lago_mcp_load_text, types[c("data_csv", "data_records", "example")],
      function(args) {
        data <- .lago_mcp_load(args, store)
        c(list(dataset_id = .lago_mcp_keep(store, data)), .lago_mcp_describe(data))
      }
    ),
    describe_data = .lago_mcp_tool(
      "describe_data", .lago_mcp_describe_text, types[data_args],
      function(args) .lago_mcp_describe(.lago_mcp_data(args, store))
    ),
    suggest_settings = .lago_mcp_tool(
      "suggest_settings", .lago_mcp_suggest_text, suggest_types,
      function(args) lago_as_list(do.call(lago_suggest_settings, .lago_mcp_args(args, store)))
    ),
    check_settings = .lago_mcp_tool(
      "check_settings", .lago_mcp_check_text, types[c(model_args, goal_args, set_args, "fit_model")],
      function(args) lago_as_list(do.call(lago_check_settings, .lago_mcp_args(args, store)))
    ),
    optimize = .lago_mcp_tool(
      "optimize", .lago_mcp_optimize_text, types[c(model_args, goal_args, set_args, plot_args)],
      function(args) {
        result <- do.call(lago_optimization, c(.lago_mcp_args(args, store), quiet = TRUE))
        # set as a field, since c() would drop the plot the value carries
        value <- .lago_mcp_result(result, args)
        value$result_id <- .lago_mcp_keep_result(store, result)
        value
      }
    ),
    sensitivity = .lago_mcp_tool(
      "sensitivity", .lago_mcp_sensitivity_text, types[c(model_args, goal_args, "parameter", "values", plot_args)],
      function(args) {
        .lago_mcp_result(do.call(lago_sensitivity, c(.lago_mcp_args(args, store), quiet = TRUE)), args)
      }
    ),
    budget = .lago_mcp_tool(
      "budget", .lago_mcp_budget_text, types[c(model_args, "budget", "n_grid", plot_args)],
      function(args) {
        .lago_mcp_result(do.call(lago_budget, c(.lago_mcp_args(args, store), quiet = TRUE)), args)
      }
    ),
    sensitivity_from_result = .lago_mcp_tool(
      "sensitivity_from_result", .lago_mcp_sensitivity_from_text, types[c("result_id", "parameter", "values", plot_args)],
      function(args) {
        result <- lago_sensitivity(
          .lago_mcp_kept_result(store, args$result_id),
          parameter = args$parameter, values = unlist(args$values), quiet = TRUE
        )
        .lago_mcp_result(result, args)
      }
    ),
    budget_from_result = .lago_mcp_tool(
      "budget_from_result", .lago_mcp_budget_from_text, types[c("result_id", "budget", "n_grid", plot_args)],
      function(args) {
        n_grid <- if (is.null(args$n_grid)) 25L else args$n_grid
        result <- lago_budget(
          .lago_mcp_kept_result(store, args$result_id),
          budget = args$budget, n_grid = n_grid, quiet = TRUE
        )
        .lago_mcp_result(result, args)
      }
    )
  )
}

#' Serve the LAGO tools to an AI agent over MCP
#'
#' `lago_mcp_server()` serves the tools of [lago_tools()] with the Model
#' Context Protocol, so an MCP client, such as Claude Desktop, Claude Code or
#' another AI agent, can call them. It runs in R alone, with no Python, through
#' [mcptools::mcp_server()]. The server speaks over standard input and output
#' (stdio): the client starts it as a program and talks to it through its
#' input and output. It opens no port, and it offers no tools beside the LAGO
#' tools.
#'
#' The function blocks until the client closes the server, and is not meant
#' to be called in an interactive session. To add the server to a client,
#' give the client this command in its configuration file:
#'
#' ```
#' {
#'   "mcpServers": {
#'     "lago": {
#'       "command": "Rscript",
#'       "args": ["-e", "LAGOtrials::lago_mcp_server()"]
#'     }
#'   }
#' }
#' ```
#'
#' With Claude Code, run this in a terminal instead:
#'
#' ```
#' claude mcp add lago -- Rscript -e "LAGOtrials::lago_mcp_server()"
#' ```
#'
#' The server needs the ellmer and mcptools packages. It serves tools only.
#' The Python server also serves prompts, and the example datasets, help
#' pages and error codes as resources, as mcptools serves no prompts or
#' resources.
#'
#' When the client asks for progress, by sending a progress token with a tool
#' call, the server sends progress messages while `sensitivity` and `budget`
#' run: "run 3 of 8" after each run of a sweep, and the number of runs done so
#' far for a budget search, whose total is not known in advance. It reads the
#' token from the request mcptools holds, so with a version of mcptools that
#' holds it in another way, there is no progress, and the results are the
#' same.
#'
#' @return It does not return while the server runs. It is called for its
#'   side effect.
#' @seealso [lago_tools()] for the tools and what they return.
#' @examples
#' \dontrun{
#' # run by an MCP client, not in an interactive session
#' LAGOtrials::lago_mcp_server()
#' }
#' @export
lago_mcp_server <- function() {
  .lago_need_packages(c("ellmer", "mcptools"), "lago_mcp_server()")
  mcptools::mcp_server(
    tools = lago_tools(json_text = TRUE),
    type = "stdio",
    session_tools = FALSE
  )
}

# stop with a package_missing error when a package in pkgs is not installed
.lago_need_packages <- function(pkgs, fun) {
  missing <- .lago_missing_packages(pkgs)
  if (length(missing) > 0) {
    lago_abort("package_missing",
      paste0(
        fun, " needs packages that are not installed: ",
        paste0("'", missing, "'", collapse = " and "), "."
      ),
      fix = paste0(
        "Run install.packages(c(",
        paste(encodeString(missing, quote = "\""), collapse = ", "),
        ")) and try again."
      )
    )
  }
}

# one tool: its function takes the arguments named in types, all NULL by
# default, and runs run() on the arguments given
.lago_mcp_tool <- function(name, description, types, run) {
  fun <- function() {
    args <- as.list(environment())
    .lago_mcp_call(function() run(args[!vapply(args, is.null, logical(1))]))
  }
  formals(fun) <- stats::setNames(rep(list(NULL), length(types)), names(types))
  ellmer::tool(
    fun,
    name = name,
    description = paste(description, .lago_mcp_common_text),
    arguments = types,
    annotations = ellmer::tool_annotations(
      title = .lago_mcp_titles[[name]],
      read_only_hint = TRUE, open_world_hint = FALSE, idempotent_hint = TRUE
    )
  )
}

# run a tool, and give its result, or the error it stopped with, as JSON text
# with the warnings it gave
.lago_mcp_call <- function(run) {
  warned <- character(0)
  token <- .lago_mcp_progress_token()
  if (!is.null(token)) {
    old <- options(lago.progress = function(done, total, message) {
      .lago_mcp_notify(.lago_mcp_progress_json(token, done, total, message))
    })
    on.exit(options(old), add = TRUE)
  }
  out <- tryCatch(
    {
      # anything printed would mix with the messages of a stdio server
      utils::capture.output(
        value <- withCallingHandlers(run(), warning = function(w) {
          warned <<- c(warned, conditionMessage(w))
          invokeRestart("muffleWarning")
        })
      )
      value$warnings <- as.list(unique(c(unlist(value$warnings), warned)))
      value
    },
    error = function(e) {
      coded <- inherits(e, "lago_error")
      list(
        error = conditionMessage(e),
        code = if (coded) e$code,
        argument = if (coded) e$argument,
        fix = if (coded) e$fix,
        warnings = as.list(unique(warned))
      )
    }
  )
  png <- attr(out, "lago_png")
  attr(out, "lago_png") <- NULL
  json <- .lago_json_text(out)
  if (is.null(png)) return(json)
  # mcptools sends these as a text block and an image block
  list(
    ellmer::ContentText(json),
    ellmer::ContentImageInline(type = "image/png", data = jsonlite::base64_enc(png))
  )
}

# the result of a model tool as a list, with its plot when include_plot is
# true: the PNG in the attribute lago_png, or plot_note when there is none
.lago_mcp_result <- function(result, args) {
  value <- lago_as_list(result)
  plot <- args$include_plot
  if (!is.null(plot) && !isTRUE(plot) && !isFALSE(plot)) {
    lago_abort("argument_invalid",
      "'include_plot' must be true or false.",
      argument = "include_plot",
      fix = "Set include_plot to true or false."
    )
  }
  # the code reads a CSV file the way the tool read it
  if (!is.null(args$data_csv) && !is.null(value$r_code)) {
    value$r_code <- lago_code(result, data_code = paste0("read.csv(", deparse1(args$data_csv), ", check.names = FALSE)"))
  }
  if (isTRUE(plot)) {
    drawn <- .lago_plot_png(result)
    if (length(drawn$png) > 0) {
      attr(value, "lago_png") <- drawn$png
    } else {
      value$plot_note <- drawn$note
    }
  }
  value
}

# the plot() of a LAGO result as PNG bytes, and a note on why there is none
# when it draws nothing, such as for an empty confidence set. The device is
# opened first, so a plot drawn with base graphics lands in the file too. The
# warnings of the drawing are about the picture, not the result, so they are
# dropped. draw is plot(), and a test can give another.
.lago_plot_png <- function(result, width = 7, height = 5, dpi = 100, draw = plot) {
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path))
  note <- character(0)
  # whether the drawing started a page, with base graphics or grid (ggplot).
  # On Windows the PNG device writes a blank file even when nothing is drawn,
  # so the file alone does not tell.
  started <- FALSE
  mark <- function(...) started <<- TRUE
  hooks <- list(plot.new = getHook("plot.new"), grid.newpage = getHook("grid.newpage"))
  on.exit(for (name in names(hooks)) setHook(name, hooks[[name]], "replace"), add = TRUE)
  setHook("plot.new", mark)
  setHook("grid.newpage", mark)
  grDevices::png(path, width = width * dpi, height = height * dpi, res = dpi)
  failed <- tryCatch(
    {
      withCallingHandlers(
        {
          p <- draw(result)
          if (inherits(p, "ggplot")) print(p)
        },
        message = function(m) {
          note <<- c(note, trimws(conditionMessage(m)))
          invokeRestart("muffleMessage")
        },
        warning = function(w) invokeRestart("muffleWarning")
      )
      NULL
    },
    error = function(e) conditionMessage(e),
    finally = grDevices::dev.off()
  )
  png <- if (is.null(failed) && started && file.exists(path)) readBin(path, "raw", file.info(path)$size) else raw(0)
  if (length(png) > 0) return(list(png = png, note = ""))
  note <- paste(c(note, failed), collapse = " ")
  list(png = raw(0), note = if (nzchar(note)) note else "There is nothing to plot for this result.")
}

# the progress token of the MCP tool call that runs now, or NULL. mcptools
# gives a tool its arguments only, so the token is read from the request
# mcptools holds while it runs the tool. When it cannot be found, there is
# simply no progress.
.lago_mcp_progress_token <- function() {
  if (!isNamespaceLoaded("mcptools") || length(.lago_missing_packages("nanonext")) > 0) {
    return(NULL)
  }
  ns <- asNamespace("mcptools")
  for (i in rev(seq_len(sys.nframe()))) {
    if (!identical(environment(sys.function(i)), ns)) next
    request <- get0("data", envir = sys.frame(i), inherits = FALSE)
    if (is.list(request) && identical(request$method, "tools/call")) {
      token <- request$params[["_meta"]]$progressToken
      if ((is.character(token) || is.numeric(token)) && length(token) == 1) return(token)
      return(NULL)
    }
  }
  NULL
}

# the JSON-RPC progress notification for one update
.lago_mcp_progress_json <- function(token, done, total, message) {
  params <- list(progressToken = token, progress = done)
  if (!is.na(total)) params$total <- total
  params$message <- message
  as.character(jsonlite::toJSON(
    list(jsonrpc = "2.0", method = "notifications/progress", params = params),
    auto_unbox = TRUE, digits = NA
  ))
}

# write a message to the client, on the standard output mcptools writes to.
# It is not affected by capture.output(), which keeps R's own printing out of
# the protocol. A test would write to its own output, so tests mock it.
.lago_mcp_notify <- function(text) {
  nanonext::write_stdout(text) # nocov
}

# a place to keep the datasets of load_data, by id
.lago_mcp_store <- function() {
  store <- new.env(parent = emptyenv())
  store$data <- list()
  store$results <- list()
  store
}

.lago_mcp_max_datasets <- 20L

# keep a result of optimize in the store and give its id. The ids count up,
# so they draw no random numbers, which would move the seed of the session.
# The oldest result goes when there would be more than
# .lago_mcp_max_datasets.
.lago_mcp_keep_result <- function(store, result) {
  store$n_results <- (if (is.null(store$n_results)) 0L else store$n_results) + 1L
  id <- sprintf("res_%06d", store$n_results)
  store$results[[id]] <- result
  while (length(store$results) > .lago_mcp_max_datasets) store$results[[1]] <- NULL
  id
}

# the result kept under an id, or a result_unknown error that names the ids
# kept
.lago_mcp_kept_result <- function(store, id) {
  if (!is.character(id) || length(id) != 1 || is.na(id)) {
    lago_abort("argument_invalid",
      "'result_id' must be the text optimize returned, such as \"res_000001\".",
      argument = "result_id",
      fix = "Give the result_id optimize returned."
    )
  }
  if (!id %in% names(store$results)) {
    kept <- if (length(store$results) == 0) "none" else paste(names(store$results), collapse = ", ")
    lago_abort("result_unknown",
      paste0("'result_id' \"", id, "\" is not a result this server keeps. It keeps: ", kept, "."),
      argument = "result_id",
      fix = "Call optimize again and use the result_id it returns."
    )
  }
  result <- store$results[[id]]
  store$results[[id]] <- NULL
  store$results[[id]] <- result
  result
}

# keep a data frame in the store and give its id, which is the same for the
# same data. The oldest goes when there would be more than
# .lago_mcp_max_datasets.
.lago_mcp_keep <- function(store, data) {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(data, path, row.names = FALSE)
  id <- paste0("ds_", substr(unname(tools::md5sum(path)), 1, 12))
  store$data[[id]] <- NULL
  store$data[[id]] <- data
  while (length(store$data) > .lago_mcp_max_datasets) store$data[[1]] <- NULL
  id
}

# the data frame kept under an id, or a dataset_unknown error that names the
# ids kept
.lago_mcp_kept <- function(store, id) {
  if (!is.character(id) || length(id) != 1 || is.na(id)) {
    lago_abort("argument_invalid",
      "'dataset_id' must be the text load_data returned, such as \"ds_3f2a9c1b7e04\".",
      argument = "dataset_id",
      fix = "Give the dataset_id load_data returned."
    )
  }
  if (is.null(store) || !id %in% names(store$data)) {
    kept <- if (is.null(store) || length(store$data) == 0) "none" else paste(names(store$data), collapse = ", ")
    lago_abort("dataset_unknown",
      paste0("'dataset_id' \"", id, "\" is not a dataset this server keeps. It keeps: ", kept, "."),
      argument = "dataset_id",
      fix = "Call load_data again and use the dataset_id it returns."
    )
  }
  data <- store$data[[id]]
  store$data[[id]] <- NULL
  store$data[[id]] <- data
  data
}

# the arguments of a LAGO function from the arguments of a tool: the data as
# a data frame, the costs as a list of vectors, and every other list as a
# vector, as JSON gives them
.lago_mcp_args <- function(args, store = NULL) {
  data <- .lago_mcp_data(args, store)
  if (!is.null(args$cost_list_of_vectors) && !is.null(args$unit_costs)) {
    lago_abort("costs_given_twice",
      "Give exactly one of 'cost_list_of_vectors' or 'unit_costs', not both.",
      argument = "cost_list_of_vectors",
      fix = "Drop one of cost_list_of_vectors and unit_costs."
    )
  }
  args$data_csv <- NULL
  args$data_records <- NULL
  args$dataset_id <- NULL
  args$include_plot <- NULL
  costs <- .lago_mcp_cost_list(args$cost_list_of_vectors)
  args <- lapply(args, function(x) if (is.list(x)) unlist(x) else x)
  args$cost_list_of_vectors <- costs
  c(list(data = data), args)
}

# the data of a tool call, from exactly one of data_csv, data_records and
# dataset_id, which names a data frame in the store of load_data
.lago_mcp_data <- function(args, store = NULL) {
  csv <- args$data_csv
  records <- args$data_records
  id <- args$dataset_id
  given <- !c(is.null(csv), is.null(records), is.null(id))
  if (!any(given)) {
    lago_abort("data_null",
      "Give the data as one of 'dataset_id', from load_data, 'data_csv', the path of a CSV file, or 'data_records', a list of row objects. None was given.",
      argument = "data_records",
      fix = "Give dataset_id from load_data, data_records, a list of row objects, or data_csv, the path of a CSV file."
    )
  }
  if (sum(given) > 1) {
    lago_abort("data_given_twice",
      "Give exactly one of 'data_csv', 'data_records' or 'dataset_id', not more.",
      argument = "data_csv",
      fix = "Keep one of data_csv, data_records and dataset_id, and drop the others."
    )
  }
  if (!is.null(id)) return(.lago_mcp_kept(store, id))
  if (!is.null(csv)) {
    if (!is.character(csv) || length(csv) != 1 || is.na(csv) || !file.exists(csv) || dir.exists(csv)) {
      lago_abort("data_csv_unreadable",
        "'data_csv' must be the path of a CSV file that exists.",
        argument = "data_csv",
        fix = "Give the full path of the CSV file, or give the rows as data_records."
      )
    }
    return(utils::read.csv(csv, check.names = FALSE, stringsAsFactors = FALSE))
  }
  .lago_mcp_records(records)
}

# the data load_data loads: an example dataset of the package, or the data
# the other tools take
.lago_mcp_load <- function(args, store) {
  name <- args$example
  if (is.null(name)) return(.lago_mcp_data(args, store))
  if (!is.null(args$data_csv) || !is.null(args$data_records)) {
    lago_abort("data_given_twice",
      "Give exactly one of 'data_csv', 'data_records' or 'example', not more.",
      argument = "example",
      fix = "Keep one of data_csv, data_records and example, and drop the others."
    )
  }
  if (!is.character(name) || length(name) != 1 || !name %in% .lago_mcp_examples) {
    lago_abort("argument_invalid",
      paste0(
        "'example' must be the name of an example dataset of the package: ",
        paste(.lago_mcp_examples, collapse = ", "), "."
      ),
      argument = "example",
      fix = "Give the name of one of the example datasets."
    )
  }
  getExportedValue("LAGOtrials", name)
}

# the example datasets of the package
.lago_mcp_examples <- c("BB_data", "BB_proportions", "main_pulesa_data", "new_pulesa_data")

# the title of each tool, for a person to read in the client
.lago_mcp_titles <- c(
  load_data = "Load a dataset",
  describe_data = "Describe a dataset",
  suggest_settings = "Suggest settings",
  check_settings = "Check settings",
  optimize = "Recommend an intervention package",
  sensitivity = "Sensitivity analysis",
  budget = "Best outcome within a budget",
  sensitivity_from_result = "Sensitivity analysis of a kept result",
  budget_from_result = "Best outcome within a budget, from a kept result"
)

# a data frame from rows given as a data frame, a list of row objects, or
# JSON text of one
.lago_mcp_records <- function(records) {
  if (is.data.frame(records)) return(records)
  if (is.list(records)) {
    records <- jsonlite::toJSON(records, auto_unbox = TRUE, digits = I(17), null = "null", na = "null")
  }
  if (!is.character(records) || length(records) != 1) {
    lago_abort("argument_invalid",
      "'data_records' must be a list of row objects, such as [{\"y\": 1, \"x\": 2}], or JSON text of one.",
      argument = "data_records",
      fix = "Give data_records as a list with one object per row. Through mcptools::mcp_server(), serve lago_tools(json_text = TRUE) and give it as JSON text."
    )
  }
  data <- .lago_mcp_parse(records, "data_records", simplify = TRUE)
  if (!is.data.frame(data) || nrow(data) == 0 || ncol(data) == 0) {
    lago_abort("data_empty",
      "'data_records' must be a list of one or more row objects.",
      argument = "data_records",
      fix = "Give data_records as a list with one object per row."
    )
  }
  data
}

# the cost vectors from a list of vectors, a list of lists, or JSON text of
# one
.lago_mcp_cost_list <- function(costs) {
  if (is.null(costs)) return(NULL)
  if (is.character(costs) && length(costs) == 1) {
    costs <- .lago_mcp_parse(costs, "cost_list_of_vectors", simplify = FALSE)
  }
  if (!is.list(costs)) {
    lago_abort("argument_invalid",
      "'cost_list_of_vectors' must be a list with one list of coefficients per component, such as [[0, 4], [4, 6]], or JSON text of one.",
      argument = "cost_list_of_vectors",
      fix = "Give one list of coefficients per component. Through mcptools::mcp_server(), serve lago_tools(json_text = TRUE) and give it as JSON text."
    )
  }
  lapply(costs, unlist)
}

# JSON text read into R, or an argument_invalid error that names the argument
.lago_mcp_parse <- function(text, name, simplify) {
  tryCatch(
    jsonlite::fromJSON(text, simplifyVector = simplify),
    error = function(e) {
      lago_abort("argument_invalid",
        paste0("'", name, "' is text that is not valid JSON: ", conditionMessage(e)),
        argument = name,
        fix = paste0("Give ", name, " as a list, or as valid JSON text.")
      )
    }
  )
}

# the columns of a data frame, to choose the arguments of the other tools
.lago_mcp_describe <- function(data) {
  columns <- lapply(names(data), function(name) {
    col <- data[[name]]
    values <- col[!is.na(col)]
    type <- if (is.logical(col)) "logical" else if (is.numeric(col)) "numeric" else "text"
    entry <- list(
      name = name,
      type = type,
      n_missing = sum(is.na(col)),
      n_distinct = length(unique(values)),
      binary = is.logical(col) || (is.numeric(col) && length(values) > 0 && all(values %in% c(0, 1)))
    )
    if (type == "numeric" && length(values) > 0) {
      entry$min <- min(values)
      entry$max <- max(values)
    }
    entry
  })
  list(n_rows = nrow(data), columns = columns)
}

# a type given by its JSON Schema, which an agent may leave out
.lago_mcp_schema <- function(json, description) {
  json$description <- description
  ellmer::TypeJsonSchema(description = description, required = FALSE, json = json)
}

# the type of every argument a tool can take
.lago_mcp_types <- function(json_text) {
  number <- function(text) ellmer::type_number(text, required = FALSE)
  numbers <- function(text, required = FALSE) {
    ellmer::type_array(ellmer::type_number(), text, required = required)
  }
  flag <- function(text) ellmer::type_boolean(text, required = FALSE)
  label <- function(text) .lago_mcp_schema(list(type = c("string", "number")), text)
  records_text <- "Give this or data_csv, not both."
  list(
    data_csv = ellmer::type_string(
      "The path of a CSV file with the data, one row per patient. Give this or data_records, not both.",
      required = FALSE
    ),
    data_records = if (json_text) {
      ellmer::type_string(paste(
        "The data as JSON text of a list of row objects, one per patient,",
        "such as \"[{\\\"y\\\": 1, \\\"x\\\": 2.5}]\".", records_text
      ), required = FALSE)
    } else {
      .lago_mcp_schema(
        list(type = "array", items = list(type = "object")),
        paste("The data as a list of row objects, one per patient, such as [{\"y\": 1, \"x\": 2.5}].", records_text)
      )
    },
    example = ellmer::type_enum(.lago_mcp_examples, paste(
      "The name of an example dataset of the package, such as BB_data, to",
      "load in place of data_csv or data_records."
    ), required = FALSE),
    dataset_id = ellmer::type_string(paste(
      "The id load_data returned for the data. Give it in place of data_csv or",
      "data_records, so the rows are sent once."
    ), required = FALSE),
    result_id = ellmer::type_string(paste(
      "The result_id optimize returned. The tool runs from that result, with",
      "its data and arguments, so they are not sent again."
    )),
    include_plot = flag(paste(
      "Whether to also return the plot of the result as a PNG image beside the",
      "JSON. Default false. When there is nothing to plot, plot_note says why."
    )),
    outcome_name = ellmer::type_string("The name of the outcome column."),
    outcome_type = ellmer::type_enum(c("binary", "continuous"), "The type of the outcome."),
    intervention_components = ellmer::type_array(
      ellmer::type_string(), "The names of the intervention component columns."
    ),
    intervention_lower_bounds = numbers(
      "The lowest value of each component the next stage can use, in the order of intervention_components.",
      required = TRUE
    ),
    intervention_upper_bounds = numbers(
      "The highest value of each component the next stage can use, in the order of intervention_components.",
      required = TRUE
    ),
    cost_list_of_vectors = if (json_text) {
      ellmer::type_string(paste(
        "The cost of each component as JSON text of polynomial coefficients,",
        "one list per component, such as \"[[0, 4], [4, 6]]\". The list [c0, c1, c2]",
        "means c0 + c1 x + c2 x^2. Give this or unit_costs, not both."
      ), required = FALSE)
    } else {
      ellmer::type_array(ellmer::type_array(ellmer::type_number()), paste(
        "The cost of each component as polynomial coefficients, one list per",
        "component, such as [[0, 4], [4, 6]]. The list [c0, c1, c2] means",
        "c0 + c1 x + c2 x^2. Give this or unit_costs, not both."
      ), required = FALSE)
    },
    unit_costs = numbers(
      "The cost of one unit of each component. Give this or cost_list_of_vectors, not both."
    ),
    default_cost_fxn_type = ellmer::type_enum(c("linear", "cubic"),
      "How unit_costs become a cost: linear, or cubic, the default.",
      required = FALSE
    ),
    outcome_goal = number("The mean outcome the next stage should reach."),
    power_goal = number(paste(
      "The power the next stage should reach, such as 0.8. It needs a binary",
      "outcome, a group column in the data, num_centers_in_next_stage and",
      "patients_per_center_in_next_stage."
    )),
    num_centers_in_next_stage = ellmer::type_integer(
      "The number of centers in the next stage, for a power goal.",
      required = FALSE
    ),
    patients_per_center_in_next_stage = ellmer::type_integer(
      "The number of patients per center in the next stage, for a power goal.",
      required = FALSE
    ),
    outcome_goal_intention = ellmer::type_enum(c("maximize", "minimize"),
      "Whether a higher outcome is better (maximize, the default) or a lower one (minimize).",
      required = FALSE
    ),
    glm_family = ellmer::type_string(
      "The family of the outcome model, such as binomial or gaussian. Leave it out for the default of the outcome type.",
      required = FALSE
    ),
    link = ellmer::type_enum(c("default", "logit", "identity"),
      "The link of the outcome model. Leave it out for the default of the outcome type.",
      required = FALSE
    ),
    include_center_effects = flag(
      "Whether the model has a fixed effect for each center. The data needs a center column."
    ),
    center_effects_optimization_values = label(
      "The center to plan the next stage for, by its label. Give this or center_weights_for_outcome_goal."
    ),
    center_weights_for_outcome_goal = .lago_mcp_schema(
      list(anyOf = list(
        list(type = "array", items = list(type = "number")),
        list(type = "object", additionalProperties = list(type = "number"))
      )),
      paste(
        "One weight per center, summing to 1, best as an object such as",
        "{\"north\": 0.6, \"south\": 0.4}. A list is matched to the centers in",
        "the order R sorts them."
      )
    ),
    include_time_effects = flag(
      "Whether the model has a fixed effect for each period. The data needs a period column."
    ),
    time_effect_optimization_value = label("The period to plan the next stage for."),
    include_confidence_set = flag(paste(
      "Whether to compute the confidence set, the interventions whose interval",
      "includes the goal. Default true. It is the slow part."
    )),
    confidence_set_alpha = number(
      "The error rate of the interval and the confidence set. The default 0.05 gives 95%."
    ),
    confidence_set_grid_step_size = numbers(
      "The grid step of each component for the confidence set."
    ),
    fit_model = flag("Whether to also fit the outcome model. Default true."),
    parameter = ellmer::type_string(paste(
      "The input to sweep: the name of a numeric argument, such as outcome_goal",
      "or power_goal, or cost_multiplier to scale every cost."
    )),
    values = numbers("The values of the parameter, one run per value.", required = TRUE),
    budget = ellmer::type_number("The most the intervention may cost, in the units of the costs."),
    n_grid = ellmer::type_integer(
      "How many outcome goals the search tries. Default 25. More are slower and closer to the best.",
      required = FALSE
    )
  )
}

.lago_mcp_common_text <- paste(
  "Call the tools in this order: load_data, describe_data, suggest_settings,",
  "check_settings, then optimize. Give the data as exactly one of dataset_id",
  "(from load_data), data_csv and data_records. When the inputs have a problem, the tool returns a JSON",
  "object with error, code, argument, fix and warnings instead of a result.",
  "Act on code and fix. The results of optimize, sensitivity and budget have",
  "r_code, the R code that computes them again, and every result has about,",
  "the package version and how to cite it. Give both to the user with the",
  "numbers."
)

.lago_mcp_load_text <- paste(
  "Load a data set once, and get a dataset_id to give the other tools in",
  "place of the data, so the rows are sent once. Give the data as data_csv or",
  "data_records, or give example to load an example dataset of the package.",
  "Loading the same data again",
  "gives the same id. The server keeps the 20 data sets used last. It returns",
  "JSON with dataset_id, and n_rows, columns and warnings as describe_data",
  "gives them."
)

.lago_mcp_describe_text <- paste(
  "Describe the columns of a data set, to choose the arguments of the other",
  "tools. Call it first. It returns JSON with n_rows, one entry per column",
  "with its name, type (numeric, logical or text), n_missing, n_distinct,",
  "whether it is binary, and for a numeric column its min and max, and a",
  "warnings list. Use the ranges for the bounds of the components."
)

.lago_mcp_suggest_text <- paste(
  "Suggest starting arguments for optimize, read from the data. Call it after",
  "describe_data. It returns JSON with arguments (the outcome type, the",
  "components, their bounds from the data and their grid steps), goal_range",
  "(the observed mean, and the lowest and highest outcome the model reaches",
  "within the bounds, or null), special_columns, needed (what you still need",
  "from the user, always the costs and the goal), notes, summary and",
  "warnings. The bounds are the range of the data, so ask the user what the",
  "next stage can deliver."
)

.lago_mcp_check_text <- paste(
  "Check the arguments of optimize without running it. It is fast, so call it",
  "before optimize. It takes the arguments of optimize, plus fit_model. It",
  "stops at the first problem. It returns JSON with ok (true when optimize",
  "would run), problem (null, or code, argument, fix and message), warnings,",
  "notes, settings (what optimize would use after it fills in its defaults)",
  "and summary. A problem with the arguments is in problem, not an error.",
  "Fix it and check again until ok is true."
)

.lago_mcp_optimize_text <- paste(
  "Run one LAGO optimization and return the recommended intervention for the",
  "next stage: the cheapest setting of the components that is estimated to",
  "reach the goal. Give the outcome, the components with their bounds, the",
  "costs as exactly one of cost_list_of_vectors and unit_costs, and",
  "outcome_goal or power_goal. Call check_settings first. It returns JSON",
  "with result_id, summary, inputs, recommendation (interventions by",
  "component, cost, estimated_outcome, outcome_ci, goal, goal_reached and",
  "shrinking_method_used), confidence_set, model and warnings. Give result_id",
  "to sensitivity_from_result or budget_from_result, so the data and the",
  "arguments are not sent again. Report every",
  "warning with the numbers. When shrinking_method_used is true, the goal",
  "cannot be reached within the bounds, so say so."
)

.lago_mcp_sensitivity_text <- paste(
  "Sweep one input and report how the recommendation moves. It takes the",
  "arguments of optimize without the confidence set ones, plus parameter and",
  "values. It returns JSON with summary, parameter, components and runs, one",
  "entry per value with its status, interventions, cost, estimated_outcome,",
  "shrinking_method_used, error_message and error_code, and warnings."
)

.lago_mcp_sensitivity_from_text <- paste(
  "Sweep one input of a result of optimize, by its result_id, without sending",
  "the data and the arguments again. It takes result_id, parameter and",
  "values, and returns what sensitivity returns."
)

.lago_mcp_budget_from_text <- paste(
  "Find the best outcome a budget can buy for a result of optimize, by its",
  "result_id, without sending the data and the arguments again. It takes",
  "result_id, budget and n_grid, and returns what budget returns."
)

.lago_mcp_budget_text <- paste(
  "Find the best outcome a budget can buy, and the intervention that buys it.",
  "It takes the data and model arguments of optimize without a goal, which",
  "the search sweeps, plus budget and n_grid. It returns JSON with summary,",
  "budget, intention, feasible, binding, recommendation (interventions, cost",
  "and estimated_outcome), run_error, frontier and warnings."
)

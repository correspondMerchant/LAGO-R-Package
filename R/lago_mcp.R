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
#' * `describe_data`: the columns of the data, with their types and ranges.
#' * `suggest_settings`: starting arguments read from the data, as
#'   [lago_suggest_settings()] gives them.
#' * `check_settings`: a fast check of the arguments of `optimize`, as
#'   [lago_check_settings()] gives it.
#' * `optimize`: one optimization, as [lago_optimization()] runs it.
#' * `sensitivity`: how the recommendation moves when one input changes, as
#'   [lago_sensitivity()] gives it.
#' * `budget`: the best outcome a budget can buy, as [lago_budget()] gives it.
#'
#' Each tool takes the data as `data_csv`, the path of a CSV file, or as
#' `data_records`, a list of row objects. The model tools take the common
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
  data_args <- c("data_csv", "data_records")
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
    describe_data = .lago_mcp_tool(
      "describe_data", .lago_mcp_describe_text, types[data_args],
      function(args) .lago_mcp_describe(.lago_mcp_data(args))
    ),
    suggest_settings = .lago_mcp_tool(
      "suggest_settings", .lago_mcp_suggest_text, suggest_types,
      function(args) lago_as_list(do.call(lago_suggest_settings, .lago_mcp_args(args)))
    ),
    check_settings = .lago_mcp_tool(
      "check_settings", .lago_mcp_check_text, types[c(model_args, goal_args, set_args, "fit_model")],
      function(args) lago_as_list(do.call(lago_check_settings, .lago_mcp_args(args)))
    ),
    optimize = .lago_mcp_tool(
      "optimize", .lago_mcp_optimize_text, types[c(model_args, goal_args, set_args)],
      function(args) {
        lago_as_list(do.call(lago_optimization, c(.lago_mcp_args(args), quiet = TRUE)))
      }
    ),
    sensitivity = .lago_mcp_tool(
      "sensitivity", .lago_mcp_sensitivity_text, types[c(model_args, goal_args, "parameter", "values")],
      function(args) {
        lago_as_list(do.call(lago_sensitivity, c(.lago_mcp_args(args), quiet = TRUE)))
      }
    ),
    budget = .lago_mcp_tool(
      "budget", .lago_mcp_budget_text, types[c(model_args, "budget", "n_grid")],
      function(args) {
        lago_as_list(do.call(lago_budget, c(.lago_mcp_args(args), quiet = TRUE)))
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
#' The server needs the ellmer and mcptools packages.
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
      read_only_hint = TRUE, open_world_hint = FALSE, idempotent_hint = TRUE
    )
  )
}

# run a tool, and give its result, or the error it stopped with, as JSON text
# with the warnings it gave
.lago_mcp_call <- function(run) {
  warned <- character(0)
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
  .lago_json_text(out)
}

# the arguments of a LAGO function from the arguments of a tool: the data as
# a data frame, the costs as a list of vectors, and every other list as a
# vector, as JSON gives them
.lago_mcp_args <- function(args) {
  data <- .lago_mcp_data(args)
  if (!is.null(args$cost_list_of_vectors) && !is.null(args$unit_costs)) {
    lago_abort("costs_given_twice",
      "Give exactly one of 'cost_list_of_vectors' or 'unit_costs', not both.",
      argument = "cost_list_of_vectors",
      fix = "Drop one of cost_list_of_vectors and unit_costs."
    )
  }
  args$data_csv <- NULL
  args$data_records <- NULL
  costs <- .lago_mcp_cost_list(args$cost_list_of_vectors)
  args <- lapply(args, function(x) if (is.list(x)) unlist(x) else x)
  args$cost_list_of_vectors <- costs
  c(list(data = data), args)
}

# the data of a tool call, from exactly one of data_csv and data_records
.lago_mcp_data <- function(args) {
  csv <- args$data_csv
  records <- args$data_records
  if (is.null(csv) && is.null(records)) {
    lago_abort("data_null",
      "Give the data as one of 'data_csv', the path of a CSV file, or 'data_records', a list of row objects. Neither was given.",
      argument = "data_records",
      fix = "Give data_records, a list of row objects, or data_csv, the path of a CSV file."
    )
  }
  if (!is.null(csv) && !is.null(records)) {
    lago_abort("data_given_twice",
      "Give exactly one of 'data_csv' or 'data_records', not both.",
      argument = "data_csv",
      fix = "Drop one of data_csv and data_records."
    )
  }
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
  "Call the tools in this order: describe_data, suggest_settings,",
  "check_settings, then optimize. Give the data as exactly one of data_csv",
  "and data_records. When the inputs have a problem, the tool returns a JSON",
  "object with error, code, argument, fix and warnings instead of a result.",
  "Act on code and fix."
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
  "with summary, inputs, recommendation (interventions by component, cost,",
  "estimated_outcome, outcome_ci, goal, goal_reached and",
  "shrinking_method_used), confidence_set, model and warnings. Report every",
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

.lago_mcp_budget_text <- paste(
  "Find the best outcome a budget can buy, and the intervention that buys it.",
  "It takes the data and model arguments of optimize without a goal, which",
  "the search sweeps, plus budget and n_grid. It returns JSON with summary,",
  "budget, intention, feasible, binding, recommendation (interventions, cost",
  "and estimated_outcome), run_error, frontier and warnings."
)

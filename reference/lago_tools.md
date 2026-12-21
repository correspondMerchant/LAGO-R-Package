# LAGO tools for AI agents

`lago_tools()` gives the LAGO functions as tools an AI agent can call,
made with
[`ellmer::tool()`](https://ellmer.tidyverse.org/reference/tool.html).
Register them with a chat, as in `chat$register_tools(lago_tools())`, or
serve them to an MCP client with
[`lago_mcp_server()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_mcp_server.md).
They mirror the tools of the Python MCP server in the `python/` folder
of the source, so an agent reads both the same way.

## Usage

``` r
lago_tools(json_text = FALSE)
```

## Arguments

- json_text:

  A boolean. Whether `data_records` and `cost_list_of_vectors`, which
  hold nested lists, take JSON text instead. Default `FALSE`. Use `TRUE`
  to serve the tools with
  [`mcptools::mcp_server()`](https://posit-dev.github.io/mcptools/reference/server.html),
  which flattens a nested list before a tool sees it.
  [`lago_mcp_server()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_mcp_server.md)
  sets it. A tool takes a list or JSON text either way, and `json_text`
  only changes what the tool asks for.

## Value

A named list of
[`ellmer::tool()`](https://ellmer.tidyverse.org/reference/tool.html)
definitions, one per tool.

## Details

The tools are, in the order an agent should call them:

- `load_data`: keeps the data, and gives a `dataset_id` the other tools
  take in place of the rows, so an agent sends the rows once. It also
  takes `example`, the name of an example dataset of the package, such
  as `"BB_data"`, to load in place of the data.

- `describe_data`: the columns of the data, with their types and ranges.

- `suggest_settings`: starting arguments read from the data, as
  [`lago_suggest_settings()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_suggest_settings.md)
  gives them.

- `check_settings`: a fast check of the arguments of `optimize`, as
  [`lago_check_settings()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_check_settings.md)
  gives it.

- `optimize`: one optimization, as
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
  runs it.

- `sensitivity`: how the recommendation moves when one input changes, as
  [`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md)
  gives it.

- `budget`: the best outcome a budget can buy, as
  [`lago_budget()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_budget.md)
  gives it.

- `sensitivity_from_result` and `budget_from_result`: the same as
  `sensitivity` and `budget`, for the result of an `optimize` call,
  named by the `result_id` it returned. They take `result_id` in place
  of the data and the model arguments, so those are not sent again. The
  tools of one call of `lago_tools()` keep the 20 results made last, and
  an id they do not keep gives the error code `result_unknown`.

Each other tool takes the data as `data_csv`, the path of a CSV file, as
`data_records`, a list of row objects, or as `dataset_id`, the id
`load_data` gave. The tools of one call of `lago_tools()` share the data
`load_data` keeps, the 20 data sets used last, while the R session runs.
An id they do not keep gives the error code `dataset_unknown`. The model
tools take the common arguments of
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md):
the outcome, the components and their bounds, the costs as
`cost_list_of_vectors` or `unit_costs`, the goals and their intention,
the family and link, center and time effects, the center weights and,
for `optimize` and `check_settings`, the confidence set.

Each tool returns JSON text. A result has the shape
[`lago_as_list()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
gives, plus `warnings`, the warnings of the package, so an agent can
pass them on with the numbers. `describe_data` gives `n_rows`, `columns`
and `warnings`. When the package refuses the inputs, the tool does not
fail: it returns a JSON object with `error` (the message), `code` (from
[`lago_error_codes()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_error_codes.md)),
`argument` (the argument to change), `fix` (one sentence on how to fix
it) and `warnings`. `code`, `argument` and `fix` are `null` for an error
that has none.

`optimize`, `sensitivity` and `budget` also take `include_plot`. When it
is true, the tool returns a list of two
[`ellmer::ContentText()`](https://ellmer.tidyverse.org/reference/Content.html)
and
[`ellmer::ContentImageInline()`](https://ellmer.tidyverse.org/reference/Content.html)
objects instead: the JSON text, and the plot of the result as a PNG
image, which an MCP client gets as an image. When there is nothing to
plot, such as an empty confidence set, the tool returns the JSON text
alone, and its `plot_note` says why.

Each tool has a title, and is marked as one that only reads, gives the
same answer to the same call and reaches no network, so a client may run
it without asking each time.

A tool object can be called as a function, with the arguments of the
tool, as in `lago_tools()$describe_data(data_records = rows)`.

## See also

[`lago_mcp_server()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_mcp_server.md)
to serve the tools to an MCP client.

## Examples

``` r
if (requireNamespace("ellmer", quietly = TRUE)) {
  tools <- lago_tools()
  print(names(tools))
  rows <- unname(split(mtcars[1:5, c("mpg", "gear")], seq_len(5)))
  rows <- lapply(rows, as.list)
  tools$describe_data(data_records = rows)
}
#> [1] "load_data"               "describe_data"          
#> [3] "suggest_settings"        "check_settings"         
#> [5] "optimize"                "sensitivity"            
#> [7] "budget"                  "sensitivity_from_result"
#> [9] "budget_from_result"     
#> {"n_rows":5,"columns":[{"name":"mpg","type":"numeric","n_missing":0,"n_distinct":4,"binary":false,"min":18.699999999999999,"max":22.800000000000001},{"name":"gear","type":"numeric","n_missing":0,"n_distinct":2,"binary":false,"min":3,"max":4}],"warnings":[]} 
```

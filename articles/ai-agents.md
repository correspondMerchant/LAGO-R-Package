# Using LAGOtrials from a program or an AI agent

This page is for programs, such as AI agents, that call LAGOtrials and
read its results. A person can read it too: it says which functions to
call, in which order, and how to read what they return.

``` r

library(LAGOtrials)
```

## The workflow

1.  **Suggest a start.**
    [`lago_suggest_settings()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_suggest_settings.md)
    reads the data and proposes the outcome type, the intervention
    components, their bounds and grid steps, and the range of goals the
    model can reach. It never guesses the costs or the goal: those must
    come from the people who run the trial.
2.  **Check the settings.**
    [`lago_check_settings()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_check_settings.md)
    takes the arguments of
    [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
    and checks them, and fits the outcome model, without the slow search
    for the recommendation. It returns the first problem with a code and
    a fix. Fix it and check again until `ok` is TRUE.
3.  **Optimize.**
    [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
    gives the recommendation.
    [`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md)
    shows how it moves when one input changes, and
    [`lago_budget()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_budget.md)
    finds the best outcome a budget buys.
4.  **Read the result** with
    [`lago_to_json()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
    or
    [`lago_as_list()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md),
    which have a fixed shape, and quote
    [`lago_summary_text()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
    to a person.

``` r

s <- lago_suggest_settings(mtcars, "mpg", intervention_components = c("gear", "qsec"))
s
#> Suggested start: a continuous outcome 'mpg', with gear from 3 to 5, qsec from 14.5 to 22.9. The outcome averages 20.091, and within these bounds the model reaches 10.58 to 35.778, so a goal should lie in that range. Still needed: the costs and the goal.
```

Add the costs and a goal inside the reachable range, then check:

``` r

args <- c(
  list(data = mtcars), s$arguments,
  list(cost_list_of_vectors = list(c(0, 4), c(4, 6)), outcome_goal = 25)
)
chk <- do.call(lago_check_settings, args)
chk$ok
#> [1] TRUE
```

``` r

res <- do.call(lago_optimization, c(args, quiet = TRUE))
lago_summary_text(res)
#> [1] "The cheapest intervention estimated to bring mpg to at least 25 sets gear = 5 and qsec = 17.0422. It costs 126.25, and the estimated outcome is 25 (95% interval 21.891 to 28.109). The 95% confidence set, the interventions whose interval includes the goal, covers 35.83% of the searched grid."
```

## Reading errors

Every refusal is an error of class `"lago_error"` with a `code`, the
`argument` to change and a `fix`. Act on the code and the fix, not on
the text of the message.
[`lago_error_codes()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_error_codes.md)
lists every code.

``` r

e <- tryCatch(
  lago_optimization(
    data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
    intervention_components = c("gear", "qsec"),
    intervention_lower_bounds = c(5, 14), intervention_upper_bounds = c(3, 23),
    cost_list_of_vectors = list(c(0, 4), c(4, 6)), outcome_goal = 25,
    quiet = TRUE
  ),
  lago_error = function(e) e
)
e$code
#> [1] "bounds_order"
e$argument
#> [1] "intervention_upper_bounds"
e$fix
#> [1] "Give each upper bound at or above its lower bound."
```

The failed runs of a sweep keep their codes:
`attr(sweep, "error_codes")` for
[`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md),
and `run_error_code` for
[`lago_budget()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_budget.md).

## Reading results

[`lago_to_json()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
writes a result with a fixed shape, described by the JSON Schema at
`system.file("schema", "lago-result.schema.json", package = "LAGOtrials")`.
Numbers keep all their digits. `kind` says which function made it.

``` r

str(lago_as_list(res, confidence_set_rows = FALSE)$recommendation)
#> List of 7
#>  $ interventions        :List of 2
#>   ..$ gear: num 5
#>   ..$ qsec: num 17
#>  $ cost                 : num 126
#>  $ estimated_outcome    : num 25
#>  $ outcome_ci           :List of 2
#>   ..$ lower: num 21.9
#>   ..$ upper: num 28.1
#>  $ goal                 : num 25
#>  $ goal_reached         : logi TRUE
#>  $ shrinking_method_used: logi FALSE
```

Give the user two more fields with the numbers. `r_code` is the R code
that computes the result again, as
[`lago_code()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_code.md)
writes it, so the user can run the analysis without the agent or keep it
with a report. `about` names the package version and the text to cite
the software and the method paper.

``` r

cat(lago_code(res, data_code = "mtcars"))
#> library(LAGOtrials)
#> data <- mtcars
#> result <- lago_optimization(
#>   data = data,
#>   outcome_name = "mpg",
#>   outcome_type = "continuous",
#>   intervention_components = c("gear", "qsec"),
#>   intervention_lower_bounds = c(gear = 3, qsec = 14.5),
#>   intervention_upper_bounds = c(gear = 5, qsec = 22.9),
#>   outcome_goal = 25,
#>   cost_list_of_vectors = list(c(0, 4), c(4, 6)),
#>   confidence_set_grid_step_size = c(gear = 0.1, qsec = 0.42)
#> )
lago_as_list(res)$about$version
#> [1] "1.3.0.9000"
```

## Things to know

- **Warnings are part of the answer.** They say when a component has no
  clear effect, when a recommendation is outside the data, or when the
  inputs were read in a way the caller may not expect. Report them with
  the numbers.
- **The goal may be out of reach.** When `shrinking_method_used` is
  TRUE, or `goal_reached` is false in the JSON, no intervention within
  the bounds is estimated to reach the goal. The recommendation then
  falls short of it, and there is no confidence set. Say so.
- **Bounds are what the next stage can deliver.** Suggested bounds are
  the range of the data. A bound outside the data asks the model to
  extrapolate. Lower bounds must be 0 or more.
- **A binary outcome is a probability.** On the logit link the estimate
  and its interval are between 0 and 1.
- **Interaction terms need their column.** With
  `include_interaction_terms`, each term such as `"x1:x2"` must be a
  column of the data that holds the product, and `main_components` lists
  the main components.
- **Names are matched by name.** Named bounds, costs and center weights
  are matched to the components and centers by name, so their order does
  not matter.

## As an MCP server

An MCP client, such as Claude Desktop or Claude Code, can use LAGOtrials
as a set of tools in three ways. Each runs over stdio and opens no port.

- **From R alone:**
  [`lago_mcp_server()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_mcp_server.md)
  serves the tools of
  [`lago_tools()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_tools.md)
  with the ellmer and mcptools packages. Add
  `{"command": "Rscript", "args": ["-e", "LAGOtrials::lago_mcp_server()"]}`
  to the client’s config.
- **With docker:** the image `ghcr.io/correspondmerchant/lagotrials-mcp`
  has R, the package and the Python server inside. See
  `python/README.md` for its client config.
- **From Python:** the server in the Python package, described below.

Each server has a `load_data` tool, which keeps a dataset and returns a
`dataset_id` to pass instead of the rows, and an `include_plot`
argument, which returns the plot of a result as an image. Each also
sends progress messages during `sensitivity` and `budget`, when the
client asks for them, so a slow call shows that it is still working.
`optimize` returns a `result_id`, which the tools
`sensitivity_from_result` and `budget_from_result` take in place of the
data and the arguments. `load_data` also takes `example`, such as
`"BB_data"`, to load an example dataset of the package and try the tools
without data of your own. Each tool is marked as read only, so a client
may run it without asking each time. The Python server, and so the
Docker image, also serves the example datasets, the help pages and the
error codes as resources, and has prompts for the usual tasks, such as
`design_next_stage`.

## From Python, and the MCP server

The Python wrapper in `python/` has the same functions:
`lago.suggest_settings()`, `lago.check_settings()`, `lago.optimize()`,
`lago.sensitivity()` and `lago.budget()`. An error is a `lago.LagoError`
with `code`, `argument` and `fix`. Its MCP server gives an agent the
tools `describe_data`, `suggest_settings`, `check_settings`, `optimize`,
`sensitivity` and `budget`, over stdio. See `python/README.md` in the
repository for how to install and start it.

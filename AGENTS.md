# Notes for coding agents working on LAGOtrials

LAGOtrials is an R package for Learn-As-you-GO (LAGO) trials, with a
Python wrapper and an MCP server in `python/`. This file is for agents
that change the code. To use the package from an agent, read the article
`vignettes/articles/ai-agents.Rmd` instead.

## Layout

- `R/`: the package.
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
  is the entry point. `validate_inputs()` checks every argument,
  `outcome_model_fitting()` fits the model,
  [`get_recommended_interventions()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/get_recommended_interventions.md)
  runs the search, and
  [`get_confidence_set()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/get_confidence_set.md)
  builds the confidence set.
- `R/errors_*.R` and `R/lago_error_catalog.R`: the catalog of error
  codes.
- `inst/js/`: the JavaScript of the report and the cost designer.
  `lago-report.js` and `cost-curves.js` share formatter functions that
  must stay identical to each other and to the R formatters in
  `R/lago_presentation.R`.
- `tests/testthat/`: the R tests. `tests/js/`: the JavaScript tests, run
  with node.
- `python/`: the Python wrapper (`lago`) and the MCP server
  (`lago/mcp_server.py`), with tests in `python/tests/`.

## Build and test

- `devtools::load_all()`, then
  `testthat::test_file("tests/testthat/<file>")` for one file, or
  `devtools::test()` for all.
- `devtools::document()` after any roxygen change. Never edit `man/` or
  `NAMESPACE` by hand.
- `node tests/js/<file>.js` for each JavaScript test.
- Python: install the R package into a library, then run `pytest` in
  `python/` with that library on `R_LIBS`.
- Before a pull request, `R CMD check --as-cran` must give no ERRORs or
  WARNINGs, and every changed line must be covered by a test.

## Rules

- **Errors:** refuse an input with
  `lago_abort(code, message, argument, fix)`, never a bare
  [`stop()`](https://rdrr.io/r/base/stop.html). Reuse a code for the
  same kind of problem. A new code gets one row in the `R/errors_*.R`
  file of its area. The tests check that every code used is listed once,
  and that every listed code is used.
- **Tests:** a fix comes with a test that fails without it. Never test
  how long something takes: CRAN runs the tests on slow machines and
  under valgrind, and a test fails if any test file times a call.
  Compare two separate fits with a tolerance of about 1e-5, since BLAS
  libraries differ in the last digits.
- **Results:** a new result field also goes into
  [`lago_as_list()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
  and the JSON Schema in `inst/schema/lago-result.schema.json`.
- **MCP server:** a refusal of the server itself raises
  `_Refusal(code, ...)` with a code listed in `R/errors_python.R`, so
  every error an agent gets has a code and a fix.
  `python/tests/test_agent_tasks.py` runs realistic agent tasks against
  the server; a change that breaks one makes the server harder for an
  agent to use.
- **Apps:**
  [`lago_app()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_app.md)
  and
  [`visualize_cost()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/visualize_cost.md)
  listen on 127.0.0.1 only. In tests, never start an app: mock
  [`shiny::runApp`](https://rdrr.io/pkg/shiny/man/runApp.html) and use
  [`shiny::testServer()`](https://rdrr.io/pkg/shiny/man/testServer.html).
- **NEWS:** every user-facing change gets a bullet in the development
  section of `NEWS.md`.
- **Writing:** messages, comments, docs and NEWS use complete sentences
  and simple words, with no semicolons and no dashes in prose, and US
  spelling. Words the spelling check does not know go in
  `inst/WORDLIST`.

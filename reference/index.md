# Package index

## Optimization

Main user-facing functions.

- [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
  : Run a LAGO optimization
- [`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md)
  : Sensitivity analysis for a LAGO recommendation
- [`lago_budget()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_budget.md)
  : Budget-constrained LAGO optimization
- [`visualize_cost()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/visualize_cost.md)
  : Visualize and choose intervention cost functions
- [`lago_app()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_app.md)
  : Run a LAGO optimization in a point and click app

## Reporting

Generate a shareable report from an optimization result.

- [`lago_report()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_report.md)
  : Generate an HTML report for a LAGO optimization result

## For programs and AI agents

Results as JSON with a fixed shape, a summary in plain words, and the
codes of the errors.

- [`lago_suggest_settings()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_suggest_settings.md)
  : Suggest starting settings for a LAGO optimization
- [`lago_check_settings()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_check_settings.md)
  : Check the settings of a LAGO optimization without running it
- [`lago_as_list()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
  [`lago_to_json()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
  [`lago_summary_text()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
  : A LAGO result as a plain list, as JSON, or as a short summary
- [`lago_code()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_code.md)
  : The R code that computes a LAGO result again
- [`lago_error_codes()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_error_codes.md)
  : The codes of the errors LAGOtrials gives
- [`lago_tools()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_tools.md)
  : LAGO tools for AI agents
- [`lago_mcp_server()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_mcp_server.md)
  : Serve the LAGO tools to an AI agent over MCP

## Methods

Methods for the objects returned by the functions above.

- [`print(`*`<lago>`*`)`](https://correspondmerchant.github.io/LAGO-R-Package/reference/print.lago.md)
  : Print a LAGO optimization result
- [`summary(`*`<lago>`*`)`](https://correspondmerchant.github.io/LAGO-R-Package/reference/summary.lago.md)
  : Summarize a LAGO optimization result
- [`plot(`*`<lago>`*`)`](https://correspondmerchant.github.io/LAGO-R-Package/reference/plot.lago.md)
  : Plot a LAGO optimization result
- [`print(`*`<lago_sensitivity>`*`)`](https://correspondmerchant.github.io/LAGO-R-Package/reference/print.lago_sensitivity.md)
  : Print a LAGO sensitivity analysis
- [`plot(`*`<lago_sensitivity>`*`)`](https://correspondmerchant.github.io/LAGO-R-Package/reference/plot.lago_sensitivity.md)
  : Plot a LAGO sensitivity analysis
- [`print(`*`<lago_budget>`*`)`](https://correspondmerchant.github.io/LAGO-R-Package/reference/print.lago_budget.md)
  : Print a budget-constrained LAGO result
- [`plot(`*`<lago_budget>`*`)`](https://correspondmerchant.github.io/LAGO-R-Package/reference/plot.lago_budget.md)
  : Plot a budget-constrained LAGO result

## Datasets

Datasets included with the package.

- [`BB_data`](https://correspondmerchant.github.io/LAGO-R-Package/reference/BB_data.md)
  : BetterBirth Data (for binary outcome analysis)
- [`BB_proportions`](https://correspondmerchant.github.io/LAGO-R-Package/reference/BB_proportions.md)
  : BetterBirth Data (for continuous outcome analysis, using EBP
  proportions as a continuous outcome).
- [`main_pulesa_data`](https://correspondmerchant.github.io/LAGO-R-Package/reference/main_pulesa_data.md)
  : PULESA hypertension-care data (main model)
- [`new_pulesa_data`](https://correspondmerchant.github.io/LAGO-R-Package/reference/new_pulesa_data.md)
  : PULESA hypertension-care data (new model)

# A LAGO result as a plain list, as JSON, or as a short summary

`lago_as_list()` turns a result of
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md),
[`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md)
or
[`lago_budget()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_budget.md)
into a plain list with a fixed shape, `lago_to_json()` writes that list
as JSON text, and `lago_summary_text()` gives a short summary of the
result in plain words. They are meant for programs, such as AI agents,
that read a result instead of its printout.

## Usage

``` r
lago_as_list(x, ...)

lago_to_json(x, ..., pretty = FALSE)

lago_summary_text(x)
```

## Arguments

- x:

  A result of
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md),
  [`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md)
  or
  [`lago_budget()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_budget.md).

- ...:

  For a
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
  result, `confidence_set_rows`, a boolean: whether to include the rows
  of the confidence set, which can be many. Default `TRUE`.
  `lago_to_json()` passes `...` on to `lago_as_list()`.

- pretty:

  A boolean. Whether to indent the JSON text. Default `FALSE`.

## Value

`lago_as_list()` gives a list, `lago_to_json()` a JSON string of class
`"json"`, and `lago_summary_text()` a character string.

## Details

The list has the fields `schema_version`, `kind` (`"lago_optimization"`,
`"lago_sensitivity"` or `"lago_budget"`) and `summary` (the text of
`lago_summary_text()`), and then the fields of the result:

- a
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
  result has `inputs` (the outcome, the goal, the components and their
  bounds and costs), `recommendation` (the interventions by component,
  the cost, the estimated outcome and its interval, and whether the goal
  was reached), `confidence_set` (its size, and its rows when
  `confidence_set_rows = TRUE`) and `model` (the coefficients and their
  standard errors).

- a
  [`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md)
  result has `parameter` and `runs`, one entry per swept value.

- a
  [`lago_budget()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_budget.md)
  result has the budget, whether it is feasible and binding, the
  recommendation, and the `frontier`.

These three also have `r_code`, the R code of
[`lago_code()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_code.md)
that computes the result again, or `null` for a result made by an older
version of the package. Every result has `about`: the `package`, its
`version`, and `cite`, the text to cite the `software` and the `method`
paper.

Numbers are not rounded, and `lago_to_json()` writes them with 17
significant digits, so they read back as the same numbers. A missing
value is `null`. The shape is described by the JSON Schema in
`system.file("schema", "lago-result.schema.json", package = "LAGOtrials")`,
and `schema_version` changes only when a field is renamed or removed.

## Examples

``` r
# \donttest{
res <- lago_optimization(
  data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
  glm_family = "gaussian", link = "identity",
  intervention_components = c("gear", "qsec"),
  intervention_lower_bounds = c(3, 14), intervention_upper_bounds = c(5, 23),
  cost_list_of_vectors = list(c(0, 4), c(4, 6)), outcome_goal = 25,
  quiet = TRUE
)
lago_summary_text(res)
#> [1] "The cheapest intervention estimated to bring mpg to at least 25 sets gear = 5 and qsec = 17.0422. It costs 126.25, and the estimated outcome is 25 (95% interval 21.891 to 28.109). The 95% confidence set, the interventions whose interval includes the goal, covers 33.95% of the searched grid."
str(lago_as_list(res, confidence_set_rows = FALSE), max.level = 1)
#> List of 9
#>  $ schema_version: chr "1"
#>  $ kind          : chr "lago_optimization"
#>  $ summary       : chr "The cheapest intervention estimated to bring mpg to at least 25 sets gear = 5 and qsec = 17.0422. It costs 126."| __truncated__
#>  $ inputs        :List of 20
#>  $ recommendation:List of 7
#>  $ confidence_set:List of 4
#>  $ model         :List of 2
#>  $ r_code        : chr "library(LAGOtrials)\n# `data` is the data frame of the analysis\nresult <- lago_optimization(\n  data = data,\n"| __truncated__
#>  $ about         :List of 3
lago_to_json(res, confidence_set_rows = FALSE, pretty = TRUE)
#> {
#>   "schema_version": "1",
#>   "kind": "lago_optimization",
#>   "summary": "The cheapest intervention estimated to bring mpg to at least 25 sets gear = 5 and qsec = 17.0422. It costs 126.25, and the estimated outcome is 25 (95% interval 21.891 to 28.109). The 95% confidence set, the interventions whose interval includes the goal, covers 33.95% of the searched grid.",
#>   "inputs": {
#>     "outcome_name": "mpg",
#>     "outcome_type": "continuous",
#>     "family": "gaussian",
#>     "link": "identity",
#>     "outcome_goal_intention": "maximize",
#>     "outcome_goal": 25,
#>     "power_goal": null,
#>     "effective_outcome_goal": null,
#>     "intervention_components": [
#>       "gear",
#>       "qsec"
#>     ],
#>     "main_components": null,
#>     "intervention_lower_bounds": {
#>       "gear": 3,
#>       "qsec": 14
#>     },
#>     "intervention_upper_bounds": {
#>       "gear": 5,
#>       "qsec": 23
#>     },
#>     "cost_coefficients": {
#>       "gear": [
#>         0,
#>         4
#>       ],
#>       "qsec": [
#>         4,
#>         6
#>       ]
#>     },
#>     "include_center_effects": false,
#>     "include_time_effects": false,
#>     "include_interaction_terms": false,
#>     "center_characteristics": [],
#>     "confidence_level": 0.94999999999999996,
#>     "optimization_method": "numerical",
#>     "n_rows": 32
#>   },
#>   "recommendation": {
#>     "interventions": {
#>       "gear": 5,
#>       "qsec": 17.042222719289793
#>     },
#>     "cost": 126.25333631573875,
#>     "estimated_outcome": 24.999999983427127,
#>     "outcome_ci": {
#>       "lower": 21.890999999999998,
#>       "upper": 28.109000000000002
#>     },
#>     "goal": 25,
#>     "goal_reached": true,
#>     "shrinking_method_used": false
#>   },
#>   "confidence_set": {
#>     "computed": true,
#>     "size_fraction": 0.33954451345755693,
#>     "n_rows": 164,
#>     "rows": null
#>   },
#>   "model": {
#>     "coefficients": [
#>       {
#>         "term": "(Intercept)",
#>         "estimate": -30.710845108268433,
#>         "std_error": 9.670228240457087
#>       },
#>       {
#>         "term": "gear",
#>         "estimate": 4.8710712521067014,
#>         "std_error": 1.0813672386036801
#>       },
#>       {
#>         "term": "qsec",
#>         "estimate": 1.8398708518033464,
#>         "std_error": 0.4464815269790896
#>       }
#>     ],
#>     "standard_errors": "Standard errors are model based, as the confidence set uses them."
#>   },
#>   "r_code": "library(LAGOtrials)\n# `data` is the data frame of the analysis\nresult <- lago_optimization(\n  data = data,\n  outcome_name = \"mpg\",\n  outcome_type = \"continuous\",\n  intervention_components = c(\"gear\", \"qsec\"),\n  intervention_lower_bounds = c(3, 14),\n  intervention_upper_bounds = c(5, 23),\n  outcome_goal = 25,\n  cost_list_of_vectors = list(c(0, 4), c(4, 6)),\n  glm_family = \"gaussian\",\n  link = \"identity\"\n)",
#>   "about": {
#>     "package": "LAGOtrials",
#>     "version": "1.3.0.9000",
#>     "cite": {
#>       "software": "Bing A, Bui M, Cui J. LAGOtrials: Learn-as-You-Go Adaptive Trial Optimization. R package version 1.3.0.9000. https://CRAN.R-project.org/package=LAGOtrials",
#>       "method": "Bing A, Spiegelman D, Nevo D, Lok JJ. Learn-As-you-GO (LAGO) Trials: Optimizing Treatments and Preventing Trial Failure Through Ongoing Learning. Biometrics. 2025;81(2):ujaf061. https://doi.org/10.1093/biomtc/ujaf061"
#>     }
#>   }
#> } 
# }
```

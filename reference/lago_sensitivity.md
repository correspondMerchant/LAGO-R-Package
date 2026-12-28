# Sensitivity analysis for a LAGO recommendation

Trial designers often are unsure about some of the inputs to
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md),
chiefly the outcome goal and the assumed intervention costs.
`lago_sensitivity()` answers "how much does the recommendation move if
that input is different?" by re-running
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
across a sweep of one input and reporting how the recommended
intervention, its cost, and the estimated outcome change. This turns a
single point recommendation into a robustness picture: a stringency
curve for the outcome goal, or a straight line for a uniform cost
rescaling.

The confidence set is the slow part of
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
and is not needed to see how a recommendation moves, so every run is
forced to `include_confidence_set = FALSE` for speed. A single run
failing does not abort the sweep: its outputs are recorded as `NA` and a
single warning names the failed values afterwards.

## Usage

``` r
lago_sensitivity(object = NULL, ..., parameter, values, quiet = TRUE)
```

## Arguments

- object:

  An optional `lago` result from
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md).
  When supplied, the baseline optimization arguments are taken from the
  call it carries (so the whole call need not be retyped), and any
  arguments in `...` override those stored values. When `NULL` (the
  default), the baseline arguments come from `...`. Passing an object
  that is not a `lago` result is an error, as is passing a `lago` result
  from an older version of the package that did not record its call
  arguments. A data frame given as the first, unnamed argument is
  refused with a note to name it `data`.

- ...:

  The baseline
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
  arguments (the user's own optimization call). They are forwarded
  unchanged to every run. When `object` is not supplied, these are the
  baseline arguments and the user typically copies their
  `lago_optimization(...)` call in and simply adds `parameter` and
  `values`. When `object` is supplied, anything here overrides the
  arguments stored on the object, so every argument here must then be
  named. `include_confidence_set` and `quiet` supplied here are
  overridden (see Details).

- parameter:

  A single character string naming what to vary. Two modes:

  1.  The name of a scalar numeric argument of
      [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
      that affects the recommendation (for example `"outcome_goal"`,
      `"power_goal"`, or `"icc"`). Each run overrides that argument with
      one element of `values`. Vector-valued arguments such as
      `intervention_lower_bounds`, and confidence-set-only arguments
      such as `confidence_set_alpha` (the confidence set is not computed
      during a sweep), are rejected. So is `"shrinkage_threshold"`,
      which
      [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
      does not use. So are `"time_effect_optimization_value"` without
      `include_time_effects = TRUE`, and `"icc"`,
      `"num_centers_in_next_stage"` and
      `"patients_per_center_in_next_stage"` without a `power_goal`,
      since they would not change the recommendation.

  2.  The special string `"cost_multiplier"`: each run multiplies every
      coefficient of every vector in the baseline `cost_list_of_vectors`
      by one element of `values`, so `values = c(0.8, 1, 1.2)` evaluates
      the costs at 80%, 100%, and 120%. When the baseline gives
      `unit_costs` instead of `cost_list_of_vectors`, each run
      multiplies `unit_costs` by the value, which scales the linear or
      cubic cost built from them in the same way. This mode requires
      `cost_list_of_vectors` or `unit_costs` (in `...` or stored on
      `object`), and all `values` must be positive.

- values:

  A non-empty numeric vector, all finite. One run per element. For
  `parameter = "time_effect_optimization_value"` it can also be a
  character vector of period labels, a factor, a Date vector, or a
  date-time (`POSIXct`) vector. It can hold `NA`, or be a lone `NA`,
  only when the `period` column is a factor with an explicit `NA` level,
  made with [`addNA()`](https://rdrr.io/r/base/factor.html), and `NA`
  then selects that level. The other values must then be finite. A
  factor or a date-time is matched by its label, as in
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md),
  and the `value` column then holds the labels. A date-time is labeled
  in the time zone of a date-time `period` column.

- quiet:

  A boolean forwarded to
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md).
  Defaults to `TRUE` so the sweep is not noisy. Genuine warnings about
  the data or model fit are still shown. The runs share one model fit,
  so each distinct warning from that fit is shown once per sweep.

## Value

An object of class `"lago_sensitivity"`, which is a `data.frame` with
one row per element of `values` and columns:

- value:

  The swept value for that run.

- *component*:

  One numeric column per intervention component, named by the component,
  holding its recommended value for that run.

- rec_int_cost:

  The cost of the recommended intervention.

- est_outcome_goal:

  The estimated outcome at the recommendation.

- status:

  `"ok"` for a successful run, otherwise `"error"`.

The object carries attributes `parameter` (the swept string),
`component_names` (the component column names), `baseline` (the full
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
result at the baseline value, i.e. multiplier 1 for `"cost_multiplier"`
or the value supplied in `...` for a named parameter, or `NULL` if not
present; for a numeric value, the closest run within a tolerance of
about 1.5e-8 times the baseline, and only an exact match for a baseline
of 0), `effective_outcome_goal` (one value per run: the outcome goal the
run targeted, which a power goal can raise above the outcome goal, or
`NA` for a failed run and for a run without a power goal),
`shrinking_method_used` (one value per run: `TRUE` when the goal was out
of reach and the shrinking method gave the recommendation, `FALSE` when
it was not used, or `NA` for a failed run), and, when any run failed,
`error_messages` (the error text named by the failed values) and
`error_codes` (named the same way, the code of each failed run's error
from
[`lago_error_codes()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_error_codes.md),
or `NA` when the error was not a LAGO error).

## Details

Each run builds the modified argument list from `...`, forces
`include_confidence_set = FALSE`, sets `quiet = quiet`, and calls
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
inside [`tryCatch()`](https://rdrr.io/r/base/conditions.html). A run
that errors contributes a row of `NA` outputs with a non-`"ok"` status
instead of stopping the sweep.

## See also

[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)

Other LAGO functions:
[`get_confidence_set()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/get_confidence_set.md),
[`lago_budget()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_budget.md),
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md),
[`lago_report()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_report.md),
[`visualize_cost()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/visualize_cost.md)

## Examples

``` r
# \donttest{
# Recommended flow: fit once, then sweep the fitted result. Passing the
# `lago` result reuses its call, so there is no need to retype the
# arguments. Each run is a separate optimization, so this is wrapped in
# \donttest to keep automated checks fast; the confidence set is off
# internally so the sweep still runs quickly.
opt <- lago_optimization(
  data = mtcars,
  outcome_name = "mpg",
  outcome_type = "continuous",
  glm_family = "gaussian",
  link = "identity",
  intervention_components = c("gear", "qsec"),
  intervention_lower_bounds = c(0, 0),
  intervention_upper_bounds = c(10, 350),
  cost_list_of_vectors = list(c(0, 4), c(4, 6)),
  outcome_goal = 30,
  outcome_goal_intention = "maximize",
  include_confidence_set = FALSE,
  quiet = TRUE
)
sens <- lago_sensitivity(
  opt,
  parameter = "outcome_goal",
  values = c(30, 35, 40)
)
sens
#> 
#> ── LAGO sensitivity analysis ──
#> 
#> Varied outcome_goal across 3 runs; 0 failed.
#>   value gear     qsec rec_int_cost est_outcome_goal status
#> 1    30   10 6.522269       83.134               30     ok
#> 2    35   10 9.239845       99.439               35     ok
#> 3    40   10 11.95743       115.74               40     ok
#> rec_int_cost is 83.134 at outcome_goal = 30 and 115.74 at outcome_goal = 40.
plot(sens)


# The same sweep spelled out directly (no fitted object). This is the
# equivalent long form and gives the same result.
sens2 <- lago_sensitivity(
  data = mtcars,
  outcome_name = "mpg",
  outcome_type = "continuous",
  glm_family = "gaussian",
  link = "identity",
  intervention_components = c("gear", "qsec"),
  intervention_lower_bounds = c(0, 0),
  intervention_upper_bounds = c(10, 350),
  cost_list_of_vectors = list(c(0, 4), c(4, 6)),
  outcome_goal_intention = "maximize",
  parameter = "outcome_goal",
  values = c(30, 35, 40)
)

# How sensitive is it to the assumed costs? A uniform rescaling never changes
# which intervention is cheapest, so the recommendation is unchanged and the
# cost scales linearly with the multiplier. Only the fitted object is
# passed, so every other argument is reused from the original call.
cost_sens <- lago_sensitivity(
  opt,
  parameter = "cost_multiplier",
  values = c(0.8, 1, 1.2)
)
cost_sens
#> 
#> ── LAGO sensitivity analysis ──
#> 
#> Varied cost_multiplier across 3 runs; 0 failed.
#>   value gear     qsec rec_int_cost est_outcome_goal status
#> 1   0.8   10 6.522267       66.507               30     ok
#> 2     1   10 6.522269       83.134               30     ok
#> 3   1.2   10 6.522269        99.76               30     ok
#> rec_int_cost is 66.507 at cost_multiplier = 0.8 and 99.76 at cost_multiplier =
#> 1.2.
# }
```

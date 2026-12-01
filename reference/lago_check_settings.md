# Check the settings of a LAGO optimization without running it

`lago_check_settings()` takes the arguments of
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
and checks them, as
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
would, but stops before the search for the recommendation, which is the
slow part. By default it also fits the outcome model, since a model that
cannot be fitted is a common problem. It is meant for programs, such as
AI agents, that want to know whether a call will run, and what it will
use, before they run it.

## Usage

``` r
lago_check_settings(..., fit_model = TRUE)
```

## Arguments

- ...:

  The arguments of
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md).
  `quiet` is always TRUE.

- fit_model:

  A boolean. Whether to also fit the outcome model. Default TRUE. With
  FALSE, only the inputs are checked, which is faster.

## Value

A list of class `"lago_check"` with:

- ok:

  TRUE when the settings would run.

- problem:

  NULL, or the first problem: a list with `code`, `argument`, `fix` and
  `message`, as in
  [`lago_error_codes()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_error_codes.md).
  `code`, `argument` and `fix` are NULL for an error that has no code.

- warnings:

  The warnings the settings give, as text.

- notes:

  The notes on how the inputs were read, as text.

- settings:

  When `ok`, the settings
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
  would use after it fills in its defaults: the family and link, the
  goal and its intention, the components and their bounds and cost
  coefficients, the center weights, and, when the model was fitted, the
  number of rows it used and its coefficients.

[`lago_as_list()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md),
[`lago_to_json()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
and
[`lago_summary_text()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
also take it.

## Details

The check stops at the first problem, as
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
does. Fix that problem and check again to find the next one.

## Examples

``` r
chk <- lago_check_settings(
  data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
  intervention_components = c("gear", "qsec"),
  intervention_lower_bounds = c(3, 14), intervention_upper_bounds = c(5, 23),
  cost_list_of_vectors = list(c(0, 4), c(4, 6)), outcome_goal = 25
)
chk$ok
#> [1] TRUE
lago_summary_text(chk)
#> [1] "The settings are ready to run, and the outcome model fits on 32 rows."
bad <- lago_check_settings(
  data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
  intervention_components = c("gear", "qsec"),
  intervention_lower_bounds = c(5, 14), intervention_upper_bounds = c(3, 23),
  cost_list_of_vectors = list(c(0, 4), c(4, 6)), outcome_goal = 25
)
bad$problem$code
#> [1] "bounds_order"
bad$problem$fix
#> [1] "Give each upper bound at or above its lower bound."
```

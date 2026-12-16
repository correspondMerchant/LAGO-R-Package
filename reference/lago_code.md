# The R code that computes a LAGO result again

`lago_code()` gives the R code that computes a result of
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md),
[`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md)
or
[`lago_budget()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_budget.md)
again: the call with the arguments the result was made with. Arguments
left at their default are left out. Give the code to someone who wants
to run the analysis themselves, or keep it with a report.

## Usage

``` r
lago_code(x, data_code = NULL)
```

## Arguments

- x:

  A result of
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md),
  [`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md)
  or
  [`lago_budget()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_budget.md).

- data_code:

  A string or `NULL`. R code that gives the data, such as
  `"read.csv(\"trial.csv\")"`. Default `NULL`.

## Value

A character string: the lines of the code, joined by new lines. Print it
with [`cat()`](https://rdrr.io/r/base/cat.html).

## Details

The data is not written into the code. The code uses a data frame named
`data`. With `data_code`, the code starts by making it, as in
`data <- read.csv("trial.csv")`. Without it, the code starts with a
comment that `data` must be the data frame of the analysis.

[`lago_as_list()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
and
[`lago_to_json()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
give this code as `r_code`, so an AI agent can pass it on with the
numbers.

## See also

[`lago_as_list()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md),
which gives the code as `r_code`.

## Examples

``` r
# \donttest{
res <- lago_optimization(
  data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
  glm_family = "gaussian", link = "identity",
  intervention_components = c("gear", "qsec"),
  intervention_lower_bounds = c(3, 14), intervention_upper_bounds = c(5, 23),
  cost_list_of_vectors = list(c(0, 4), c(4, 6)), outcome_goal = 25,
  include_confidence_set = FALSE, quiet = TRUE
)
cat(lago_code(res, data_code = "mtcars"))
#> library(LAGOtrials)
#> data <- mtcars
#> result <- lago_optimization(
#>   data = data,
#>   outcome_name = "mpg",
#>   outcome_type = "continuous",
#>   intervention_components = c("gear", "qsec"),
#>   intervention_lower_bounds = c(3, 14),
#>   intervention_upper_bounds = c(5, 23),
#>   outcome_goal = 25,
#>   cost_list_of_vectors = list(c(0, 4), c(4, 6)),
#>   glm_family = "gaussian",
#>   link = "identity",
#>   include_confidence_set = FALSE
#> )
# }
```

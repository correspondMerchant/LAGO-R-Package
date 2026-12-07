# The codes of the errors LAGOtrials gives

Every refusal of the package is an error of class `"lago_error"`. Beside
its message it carries a `code` from this table, the `argument` to
change (when there is one) and a `fix`, one sentence on how to fix the
problem. A program, such as an AI agent, can read these fields with
`tryCatch(..., lago_error = function(e) e$code)` instead of reading the
message. The codes are stable: a code is never reused for another
problem.

## Usage

``` r
lago_error_codes()
```

## Value

A data frame with one row per code and the columns `code` and
`description`.

## Examples

``` r
head(lago_error_codes())
#>                 code
#> 1 alpha_out_of_range
#> 2   app_data_invalid
#> 3   argument_invalid
#> 4      bounds_length
#> 5    bounds_negative
#> 6  bounds_not_finite
#>                                                                                              description
#> 1                                       The confidence set alpha is not a single number between 0 and 1.
#> 2                                  The data given to the app is not a data frame, a lago result or NULL.
#> 3 An argument of an MCP tool call is not one the tool takes, or does not have the type its schema gives.
#> 4                                      The intervention bounds do not have one value for each component.
#> 5                                                A lower bound of an intervention component is negative.
#> 6                                                        An intervention bound is missing or not finite.
e <- tryCatch(
  lago_optimization(data = NULL, outcome_name = "y", outcome_type = "binary"),
  lago_error = function(e) e
)
#> ℹ Starting LAGO Optimization
#> ℹ Validating inputs...
e$code
#> [1] "data_null"
e$fix
#> [1] "Pass your trial data as a data frame in data."
```

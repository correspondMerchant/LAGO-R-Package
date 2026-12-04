# Suggest starting settings for a LAGO optimization

`lago_suggest_settings()` reads the data and proposes arguments for
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md):
the outcome type, the intervention components, their bounds and grid
steps, and the range of outcomes a goal can take. It is meant for
programs, such as AI agents, that need a reasonable start. Every
suggestion is only a start: the bounds should be what the next stage can
deliver, and the costs and the goal must come from the people who run
the trial, so the result lists what is still needed.

## Usage

``` r
lago_suggest_settings(
  data,
  outcome_name,
  outcome_type = NULL,
  intervention_components = NULL
)
```

## Arguments

- data:

  A data frame.

- outcome_name:

  The name of the outcome column.

- outcome_type:

  `"binary"` or `"continuous"`, or `NULL` to read it from the outcome.

- intervention_components:

  The names of the component columns, or `NULL` to suggest them.

## Value

A list of class `"lago_suggestion"` with:

- arguments:

  The suggested arguments of
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md),
  as a named list, without the costs and the goal.

- goal_range:

  `NULL`, or a list with `observed_mean`, `lowest_reachable` and
  `highest_reachable`.

- special_columns:

  The columns the package reads by name that the data has.

- needed:

  What is still needed before a run, as text.

- notes:

  How each suggestion was made, as text.

[`lago_as_list()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md),
[`lago_to_json()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
and
[`lago_summary_text()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_as_list.md)
also take it.

## Details

The suggestions are:

- the outcome type: binary when the outcome holds only 0 and 1, or TRUE
  and FALSE, and continuous otherwise, unless `outcome_type` is given.

- the components: the numeric columns other than the outcome and the
  columns the package reads by name (center, period, group,
  center_sample_size and proportion), unless `intervention_components`
  is given.

- the bounds: the range of each component on the rows with an observed
  outcome, with a lower bound of at least 0, since a bound outside the
  data asks the model to extrapolate.

- the grid steps: a twentieth of each range.

- the goal range: the observed mean of the outcome, and the lowest and
  highest outcome the fitted model gives at the corners of the bounds,
  so a goal can be picked inside what is reachable. It needs the model
  to fit, and is `NULL` when it does not.

- the columns the package would use for fixed center or time effects, a
  group or center level data, when the data has them.

## Examples

``` r
s <- lago_suggest_settings(mtcars, "mpg", intervention_components = c("gear", "qsec"))
s$arguments$intervention_upper_bounds
#> gear qsec 
#>  5.0 22.9 
s$goal_range
#> $observed_mean
#> [1] 20.09062
#> 
#> $lowest_reachable
#> [1] 10.5805
#> 
#> $highest_reachable
#> [1] 35.77755
#> 
lago_summary_text(s)
#> [1] "Suggested start: a continuous outcome 'mpg', with gear from 3 to 5, qsec from 14.5 to 22.9. The outcome averages 20.091, and within these bounds the model reaches 10.58 to 35.778, so a goal should lie in that range. Still needed: the costs and the goal."
```

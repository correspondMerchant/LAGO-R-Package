# Budget-constrained LAGO optimization

Answers the reverse of the usual LAGO question. Instead of "what is the
least costly intervention that reaches an outcome goal?"
([`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)),
`lago_budget()` asks "given a fixed budget, what is the best outcome I
can reach, and with which intervention?".

The best-outcome-within-budget intervention always lies on the same
least-cost frontier that
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
traces out (for any target outcome, the cheapest way to reach it is what
the optimizer already finds), so `lago_budget()` sweeps the outcome goal
across the outcome's range with
[`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md),
reads the recommended cost and estimated outcome at each goal, and
returns the reachable goal whose recommended cost is highest without
exceeding the budget (for `outcome_goal_intention = "maximize"`; the
lowest reachable outcome within budget for `"minimize"`). It does not
touch the optimizer internals, so it inherits the same model, cost
functions and bounds.

## Usage

``` r
lago_budget(object = NULL, ..., budget, n_grid = 25L, quiet = TRUE)
```

## Arguments

- object:

  An optional `lago` result from
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md).
  When supplied, the baseline optimization arguments are read from the
  call it carries, so the whole call need not be retyped, and anything
  in `...` overrides those stored values. When `NULL` (the default), the
  baseline arguments come from `...`. Passing a non-`lago` object, or a
  `lago` result from a version that did not record its call arguments,
  is an error.

- ...:

  The baseline
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
  arguments (the user's own optimization call), forwarded unchanged to
  every run. `outcome_goal` is swept and so need not be supplied;
  `include_confidence_set` and `quiet` are overridden (the confidence
  set is never computed during the search).

- budget:

  A single positive, finite numeric value. The maximum total cost
  allowed, in the same units as the supplied `cost_list_of_vectors` (or
  `unit_costs`).

- n_grid:

  A single whole number (\>= 2) giving how many outcome goals to try
  across the outcome's range. Larger values give a finer, more precise
  answer at the cost of more optimization runs. A second refinement pass
  tries `n_grid` more goals strictly inside the gap at the affordability
  boundary, and that gap is then halved one run at a time until it is
  narrower than 1/10000 of the range of the reached estimated outcomes
  and the cost at the boundary is known to within 1/10000 of the spread
  of the reached costs, so the answer does not depend much on `n_grid`.
  These tolerances are never looser than 1/10000 of the goal range and
  of the budget. Near the best reachable outcome, where the cost is not
  known until the goal gets very close to that outcome, the halving goes
  on until the gap is narrower than 1e-9 of that range of reached
  outcomes. Default 25.

- quiet:

  A boolean forwarded to
  [`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
  via
  [`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md).
  Defaults to `TRUE` so the search is not noisy.

## Value

An object of class `"lago_budget"`, a list with:

- budget:

  The supplied budget.

- feasible:

  `TRUE` if at least one reachable intervention was affordable.

- binding:

  `TRUE` if the budget constrained the choice: an outcome at least as
  good, up to round off, was reachable with another intervention that
  cost more than the budget. `FALSE` if the best reachable outcome was
  already affordable.

- rec_int:

  The recommended intervention (one value per component), or `NA` when
  not `feasible`.

- rec_int_cost:

  Its cost (at most `budget`), or `NA`.

- est_outcome:

  Its estimated outcome, or `NA`.

- outcome_goal:

  The outcome goal that produced the recommendation (equal to
  `est_outcome` up to the grid resolution), or `NA`.

- frontier:

  A `data.frame` of the reachable goals searched (the cost/outcome
  tradeoff curve): `outcome_goal`, `rec_int_cost`, `est_outcome`,
  `affordable`, `status`.

- component_names:

  The intervention component names.

- intention:

  The `outcome_goal_intention` used.

- run_error:

  The error of the first failed run when every run of a sweep failed,
  otherwise `NULL`.

- run_error_code:

  The code of that error from
  [`lago_error_codes()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_error_codes.md),
  `NA` when it was not a LAGO error, or `NULL` when `run_error` is
  `NULL`.

The object carries the attribute `power_goal_used`, `TRUE` when the
search had a power goal. Every run then has to reach the outcome the
power goal implies, so the cheapest intervention named when no
recommendation fits the budget is the cheapest one that reaches that
outcome.

## Details

The candidate outcome goals span the outcome's range: `(0, 1)` for a
binary outcome, or the observed range of the outcome column (padded by
half a span on each side) for a continuous one. Each goal is one
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
run with the confidence set off. A goal beyond the reachable range does
not error: the optimizer's shrinking method returns a recommendation
whose estimated outcome falls short of the goal, so such a goal is not
counted as genuinely reached and does not become a candidate (only goals
the recommendation actually delivers are considered). Among the reached
goals whose recommended cost is at most `budget`, the one with the best
estimated outcome is chosen (largest for `"maximize"`, smallest for
`"minimize"`). Goals that tie on the estimated outcome return the same
intervention, and the one furthest in the improving direction is taken.
The grid is extended in the improving direction until goals stop being
reached or affordable, up to 30 times with a warning if that is not
enough. When no reached goal is affordable, the grid is also extended in
the other direction, towards the cheaper and worse outcomes, until a
reached goal is affordable or the cheapest reached goal stops getting
cheaper. A refinement sweep and a bisection are then run near the
affordability boundary to tighten the estimate.

If no reachable goal is affordable (the budget is below the cost of even
the cheapest reachable intervention), the result has `feasible = FALSE`
and `NA` recommendation fields. If every reachable goal is affordable,
the budget does not bind (`binding = FALSE`) and the maximum reachable
outcome is returned. If
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md)
fails for every goal of a sweep, for example because the outcome model
cannot be fitted or the outcome has no finite value, the result has
`feasible = FALSE`, the warning and the printed result give the error of
the first failed run, and `run_error` holds it.

## See also

[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md),
[`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md)

Other LAGO functions:
[`get_confidence_set()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/get_confidence_set.md),
[`lago_optimization()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_optimization.md),
[`lago_report()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_report.md),
[`lago_sensitivity()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_sensitivity.md),
[`visualize_cost()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/visualize_cost.md)

## Examples

``` r
# \donttest{
# How good an outcome can a budget of 100 buy? (mtcars, continuous.)
b <- lago_budget(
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
  budget = 100
)
b
#> 
#> ── LAGO budget-constrained optimization ──
#> 
#> Budget: 100 (maximize).
#> Recommended intervention: gear = 10, qsec = 9.3328
#> Cost: 99.997 (of 100).
#> Estimated outcome: 35.171.
plot(b)


# Reuse a fitted result's call instead of retyping it.
opt <- lago_optimization(
  data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
  glm_family = "gaussian", link = "identity",
  intervention_components = c("gear", "qsec"),
  intervention_lower_bounds = c(0, 0),
  intervention_upper_bounds = c(10, 350),
  cost_list_of_vectors = list(c(0, 4), c(4, 6)),
  outcome_goal = 30, outcome_goal_intention = "maximize",
  include_confidence_set = FALSE, quiet = TRUE
)
lago_budget(opt, budget = 100)
#> 
#> ── LAGO budget-constrained optimization ──
#> 
#> Budget: 100 (maximize).
#> Recommended intervention: gear = 10, qsec = 9.3328
#> Cost: 99.997 (of 100).
#> Estimated outcome: 35.171.
# }
```

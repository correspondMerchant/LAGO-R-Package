# The LAGO error codes of the sweeps, lago_sensitivity() and lago_budget().
# See R/lago_error_catalog.R for how the catalog is built.
.lago_errors_sweeps <- data.frame(
  code = c(
    "sweep_parameter_invalid",
    "sweep_parameter_unknown",
    "sweep_parameter_not_scalar",
    "sweep_parameter_no_effect",
    "sweep_values_invalid",
    "sweep_values_not_finite",
    "sweep_costs_missing",
    "sweep_multiplier_not_positive",
    "component_name_reserved",
    "object_is_data_frame",
    "object_not_lago",
    "object_without_call_args",
    "dots_unnamed",
    "budget_invalid",
    "n_grid_invalid",
    "budget_inputs_missing",
    "budget_outcome_not_in_data"
  ),
  description = c(
    "The parameter to sweep is not a single name.",
    "The parameter to sweep is not an argument of lago_optimization().",
    "The parameter to sweep is an argument that is not a single number.",
    "The parameter to sweep would not change the recommendation, so every run would be the same.",
    "The values to sweep are missing, empty or of the wrong type.",
    "The values to sweep contain NA, NaN or Inf.",
    "A cost multiplier sweep has no baseline costs to scale.",
    "A cost multiplier to sweep is zero or negative.",
    "An intervention component has the name of a column the result uses.",
    "A data frame was given where a lago_optimization() result was expected.",
    "The object is not a result of lago_optimization().",
    "The lago_optimization() result was made by an older version and does not carry its call arguments.",
    "An argument given next to a lago_optimization() result has no name.",
    "The budget is not a single positive finite number.",
    "The number of grid points is not a whole number of 2 or more.",
    "The data, outcome name or outcome type is missing for a budget search.",
    "The outcome name of a budget search is not a column of the data."
  ),
  stringsAsFactors = FALSE
)

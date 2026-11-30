# Align the center weights with the centers glm() fitted (it drops any it cannot use).
align_center_weights_to_fit <- function(center_weights,
                                        data,
                                        model,
                                        user_weights = NULL,
                                        center_name = NULL) {
  # the validated factor's own levels, which can include an explicit NA level
  all_centers <- levels(data$center)
  fitted_centers <- levels(droplevels(stats::model.frame(model)$center))
  kept <- all_centers %in% fitted_centers
  if (all(kept)) {
    return(center_weights)
  }
  lost <- all_centers[!kept]
  if (length(center_weights) != length(all_centers)) {
    lago_abort("internal", paste0(
      "Internal error: ", length(center_weights), " center weights for ",
      length(all_centers), " centers, so they cannot be matched to the centers."
    ),
      argument = NULL,
      fix = "Please report this problem to the package authors."
    )
  }
  why <- paste0(
    "no row the outcome model could use (one with every model variable observed ",
    "and a positive glm weight, which is center_sample_size for center level data)"
  )
  # user weights win over a named center, as in validate_inputs()
  if (!is.null(center_name) && is.null(user_weights)) {
    if (center_name %in% lost) {
      lago_abort("center_not_fitted", paste0(
        "The center '", center_name, "' named in ",
        "'center_effects_optimization_values' has ", why, ", so the model ",
        "cannot fit its effect. Pick another center, or fill in the missing ",
        "values."
      ),
        argument = "center_effects_optimization_values",
        fix = "Pick a center with a usable row, or fill in the missing values."
      )
    }
    return(as.numeric(fitted_centers %in% center_name))
  }
  if (!is.null(user_weights)) {
    weighted_lost <- lost[center_weights[!kept] != 0]
    if (length(weighted_lost) > 0) {
      lago_abort("center_not_fitted", paste0(
        "The center(s) ", paste0("'", weighted_lost, "'", collapse = ", "),
        " have ", why, ", so the model cannot fit their effects, but ",
        "'center_weights_for_outcome_goal' gives them a non-zero weight. Set ",
        "their weights to 0 and rescale the others to sum to 1, or fill in the ",
        "missing values."
      ),
        argument = "center_weights_for_outcome_goal",
        fix = "Give the centers with no usable row a weight of 0, or fill in the missing values."
      )
    }
  } else if (!all(lost %in% attr(model, "lago_zero_weight_levels")$center)) {
    # a center left out for its zero weights was already warned about
    warning(paste0(
      "The center(s) ", paste0("'", lost, "'", collapse = ", "), " have ", why,
      ", so the model could not fit them and they are left out of the average ",
      "center."
    ))
  }
  # match() pairs an NA level with NA, where indexing by name would not
  weights <- center_weights[match(fitted_centers, all_centers)]
  unname(weights / sum(weights))
}

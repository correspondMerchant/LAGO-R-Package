get_power_desired_outcome <- function(
    data,
    intervention_components_coeff,
    power_goal,
    power_goal_approach,
    num_centers_in_next_stage,
    patients_per_center_in_next_stage,
    outcome_name,
    icc = NULL,
    power_goal_cluster_id = NULL,
    control_rate = NULL,
    row_sizes = NULL) {
  # The next-stage control arm gets no intervention, at the same planning values
  # (center weights, characteristics, period) as the outcome goal. The caller
  # passes that rate. expit(intercept), the default for direct callers, is the
  # rate only on the logit link for a model without other terms.
  if (is.null(control_rate)) {
    control_rate <- rje::expit(intervention_components_coeff[1])
  }
  # On the identity link the fitted rate can fall outside 0 to 1, where
  # p(1 - p) is negative and the variances below are not defined. A rate is a
  # probability, so it is held within 0 to 1.
  control_rate <- min(max(control_rate, 0), 1)
  # patients per row: 1 for individual level data, center_sample_size for
  # center level data, whose outcome is a proportion
  if (is.null(row_sizes)) row_sizes <- rep(1, nrow(data))
  # ---------------------------------------------------------------------------
  # Design effects (issue #29). When icc is NULL the design effects are all 1
  # and every variance below reduces bit-for-bit to the independent-binomial
  # p(1-p)/N form, preserving the pre-icc behavior.
  #
  # Each arm's variance uses stage-specific design effects:
  #   DE1 = 1 + (m1 - 1) * icc   (stage-1 cluster size m1, size-biased mean)
  #   DE2 = 1 + (n2j - 1) * icc  (planned next-stage cluster size n2j)
  # applied per the LAGO power paper (arXiv 2509.11479):
  #   - unconditional (Theorem 1, stage-1 random): both stages are clustered,
  #     Var_a = p_a(1-p_a) * (DE1_a*n_a1 + DE2_a*n_a2) / N_a^2
  #   - conditional (Theorem 2, stage-1 fixed): the stage-2 prediction variance
  #     (sigma_hat_x_2) clusters stage-2 only, while the rejection-threshold
  #     term uses the final pooled (both-stage) proportion SE.
  # ---------------------------------------------------------------------------
  n2j <- patients_per_center_in_next_stage

  # Use only rows with an observed outcome and group, the rows the final
  # two-arm test (test_processor) uses. Rows with a missing predictor are
  # kept, unlike in glm(). A missing outcome would otherwise count toward its
  # arm's size but make the arm's sum NA, which crashes the unconditional path
  # and makes the conditional path silently return 0 (dropping the goal).
  # a center level row without center_sample_size is dropped, as glm() drops it
  usable <- !is.na(data[[outcome_name]]) & !is.na(data$group) & !is.na(row_sizes)
  data <- data[usable, , drop = FALSE]
  row_sizes <- row_sizes[usable]
  # validate_inputs() checks this too; kept here for direct callers
  for (grp in c("control", "treatment")) {
    if (!any(data$group == grp)) {
      lago_abort("power_arm_empty", paste0(
        "A power goal needs stage-1 data in both arms, but the '", grp,
        "' arm of the 'group' column has no rows with an observed outcome."
      ),
        argument = "data",
        fix = "Give both arms of the group column rows with an observed outcome."
      )
    }
  }

  # icc may be a scalar (shared) or length-2 c(control, treatment).
  if (is.null(icc)) {
    icc_ctl <- 0
    icc_int <- 0
  } else if (length(icc) == 1) {
    icc_ctl <- icc
    icc_int <- icc
  } else {
    icc_ctl <- icc[1]
    icc_int <- icc[2]
  }

  # Size-biased (variance-appropriate) mean stage-1 cluster size for one arm:
  # m1 = sum(m_i^2) / sum(m_i). Returns NA for a degenerate single-center arm.
  size_biased_cluster_size <- function(arm_data) {
    if (is.null(power_goal_cluster_id)) {
      return(NA_real_)
    }
    m <- as.numeric(tapply(arm_data$.lago_row_size, arm_data[[power_goal_cluster_id]], sum))
    m <- m[!is.na(m) & m > 0]
    if (length(m) < 2) {
      return(NA_real_)
    }
    sum(m^2) / sum(m)
  }

  # the patients and events of each arm, so a center level row counts its
  # center_sample_size patients rather than one
  data$.lago_row_size <- row_sizes
  data$.lago_events <- row_sizes * data[[outcome_name]]
  ctl_stage1_all <- data[data$group == "control", ]
  int_stage1_all <- data[data$group == "treatment", ]
  m1_ctl <- size_biased_cluster_size(ctl_stage1_all)
  m1_int <- size_biased_cluster_size(int_stage1_all)

  # When a design effect is requested we need a stage-1 cluster size. This is a
  # hard dependency for the unconditional path (stage-1 is random there) and for
  # the conditional rejection threshold (both-stage pooled SE). Fail loudly
  # rather than silently under-clustering stage-1.
  needs_stage1_de <- !is.null(icc) && (icc_ctl > 0 || icc_int > 0)
  if (needs_stage1_de && (is.na(m1_ctl) || is.na(m1_int))) {
    lago_abort("power_cluster_id_needed", paste(
      "A non-zero 'icc' requires a valid 'power_goal_cluster_id' column that",
      "identifies stage-1 centers, with at least two centers with an observed",
      "outcome per arm, so the stage-1 design effect can be computed. Please",
      "provide it, or set icc = NULL / icc = 0."
    ),
      argument = "power_goal_cluster_id",
      fix = "Name the center column in power_goal_cluster_id, or set icc to NULL or 0."
    )
  }

  # Design effects per arm. m1 is only used when a design effect is requested;
  # guard the NA case (icc == 0 / NULL) so DE1 stays 1.
  de1_ctl <- if (is.na(m1_ctl)) 1 else 1 + (m1_ctl - 1) * icc_ctl
  de1_int <- if (is.na(m1_int)) 1 else 1 + (m1_int - 1) * icc_int
  de2_ctl <- 1 + (n2j - 1) * icc_ctl
  de2_int <- 1 + (n2j - 1) * icc_int

  ##################################
  ## unconditional power approach ##
  ##################################
  # the power goal cannot be met by any outcome, so it is set to the
  # unreachable 1 and the shrinking method then takes over
  warn_power_goal_unreachable <- function() {
    warning(paste0(
      "The power goal cannot be reached for the given next-stage size: no ",
      "outcome up to 1 gives the required power",
      if (!is.null(icc) && any(icc > 0)) " with the design effect implied by 'icc'",
      ". The power-implied outcome goal is set to 1, and the recommendation is ",
      "shrunk to the stage-1 intervention, or to 'prev_recommended_interventions' ",
      "when given. ",
      "Consider a larger next stage or a lower power goal."
    ), call. = FALSE)
  }

  # The grid finds the first point that meets the power goal to within one
  # grid step. With a large next stage that step is large next to the effect
  # needed, so the bracket between that point and the one before it is halved
  # until it is tiny. The upper end always meets the goal, so the result does.
  refine_first_point <- function(grid, first, meets) {
    if (first == 1) {
      return(grid[1])
    }
    lo <- grid[first - 1]
    hi <- grid[first]
    while (hi - lo > 1e-12 * max(1, abs(hi))) {
      mid <- (lo + hi) / 2
      if (meets(mid)) hi <- mid else lo <- mid
    }
    hi
  }

  if (power_goal_approach == "unconditional") {
    # helper function to get the power difference
    get_power_diff <- function(ncp, alpha, df, power_goal) {
      critical_value <- qchisq(1 - alpha, df)
      theoretical_power <- 1 - pchisq(
        critical_value,
        df,
        ncp,
        lower.tail = TRUE
      )
      return(theoretical_power - power_goal)
    }

    # helper function to get the minimum required ncp
    get_min_req_ncp <- function(alpha, df, power_goal) {
      # with no effect the test already has power alpha, so a power goal at
      # or below alpha needs no effect at all
      if (get_power_diff(0, alpha, df, power_goal) >= 0) {
        return(0)
      }
      # extended upward, for a power goal so close to 1 that it needs an ncp
      # above 100
      root <- uniroot(get_power_diff, c(0, 100),
        alpha = alpha, df = df,
        power_goal = power_goal, extendInt = "upX", tol = 1e-10
      )
      return(root$root)
    }

    # helper function to get the ncp difference
    get_ncp_diff <- function(expit_part,
                             desired_ncp,
                             j, # number of centers in the next stage
                             n2j, # number of patients per center
                             ctl_data_stage1,
                             int_data_stage1,
                             beta0) {
      n0_2 <- j / 2 * n2j
      n1_2 <- j / 2 * n2j
      n0_1 <- sum(ctl_data_stage1$.lago_row_size)
      n1_1 <- sum(int_data_stage1$.lago_row_size)
      S0_1 <- sum(ctl_data_stage1$.lago_events)
      S1_1 <- sum(int_data_stage1$.lago_events)
      N0 <- n0_1 + n0_2
      N1 <- n1_1 + n1_2

      S1_2 <- n1_2 * expit_part
      S0_2 <- n0_2 * control_rate

      p1 <- (S1_1 + S1_2) / N1
      p0 <- (S0_1 + S0_2) / N0
      top <- p1 - p0
      # the test must find the intervention better, not worse, than control
      if (!is.finite(top) || top <= 0) {
        return(-1)
      }
      # both-stage clustered variance (unconditional, Theorem 1). At icc = 0
      # DE1 = DE2 = 1 and each term collapses to p(1-p)/N.
      bottom_part1 <- p1 * (1 - p1) * (de1_int * n1_1 + de2_int * n1_2) / N1^2
      bottom_part2 <- p0 * (1 - p0) * (de1_ctl * n0_1 + de2_ctl * n0_2) / N0^2

      if (bottom_part1 + bottom_part2 < 0) {
        # there is no point taking the sqrt of a negative number
        return(-1)
      }
      bottom <- sqrt(bottom_part1 + bottom_part2)
      calculated_ncp <- (top / bottom)^2
      return(calculated_ncp - desired_ncp)
    }

    # unconditional power approach
    uncond_get_desired_outcome <- function(desired_ncp,
                                           j,
                                           n2j,
                                           ctl_data_stage1,
                                           int_data_stage1,
                                           lower = 0,
                                           upper = 1.5,
                                           n_points = 1000,
                                           beta0) {
      grid_for_expit_part <- seq(lower, upper, length.out = n_points)
      # get_ncp_diff() needs only each arm's totals, so they are summed once
      # here rather than at every grid point
      arm_totals <- function(arm) {
        list(.lago_row_size = sum(arm$.lago_row_size), .lago_events = sum(arm$.lago_events))
      }
      ctl_data_stage1 <- arm_totals(ctl_data_stage1)
      int_data_stage1 <- arm_totals(int_data_stage1)

      ncp_diffs <- sapply(grid_for_expit_part, function(expit_part) {
        get_ncp_diff(
          expit_part,
          desired_ncp,
          j,
          n2j,
          ctl_data_stage1,
          int_data_stage1,
          beta0
        )
      })

      # Find the index of the minimum positive difference
      # (calculated_ncp - desired_ncp)
      pos_diff_idx <- which(ncp_diffs >= 0)

      # the grid starts at the planned control rate, and get_ncp_diff() counts
      # only outcomes above the control arm, so the first point with the power
      # is the goal, even below the stage-1 control rate
      found <- grid_for_expit_part[pos_diff_idx][1]
      if (is.na(found)) {
        # no attainable outcome reaches the required power
        warn_power_goal_unreachable()
        return(structure(1, unreachable = TRUE))
      }
      refine_first_point(
        grid_for_expit_part, pos_diff_idx[1],
        function(expit_part) {
          get_ncp_diff(
            expit_part, desired_ncp, j, n2j, ctl_data_stage1,
            int_data_stage1, beta0
          ) >= 0
        }
      )
    }

    min_ncp_solution <- get_min_req_ncp(
      alpha = 0.05,
      df = 1,
      power_goal
    )

    desired_outcome <- uncond_get_desired_outcome(
      min_ncp_solution,
      num_centers_in_next_stage,
      patients_per_center_in_next_stage,
      data[data$group == "control", ],
      data[data$group == "treatment", ],
      lower = control_rate,
      upper = 1,
      n_points = 1000,
      intervention_components_coeff[1]
    )
  } else if (power_goal_approach == "conditional") {
    #################################
    ## conditional power approach  ##
    #################################
    cond_get_desired_outcome <- function(j,
                                         n2j,
                                         ctl_data_stage1,
                                         int_data_stage1,
                                         power_goal,
                                         lower = 0,
                                         upper = 1.5,
                                         n_points = 1000,
                                         beta0) {
      n0_2 <- j / 2 * n2j
      n1_2 <- j / 2 * n2j
      n0_1 <- sum(ctl_data_stage1$.lago_row_size)
      n1_1 <- sum(int_data_stage1$.lago_row_size)
      S0_1 <- sum(ctl_data_stage1$.lago_events)
      S1_1 <- sum(int_data_stage1$.lago_events)
      N0 <- n0_1 + n0_2
      N1 <- n1_1 + n1_2


      z_alpha_over_2 <- qnorm(1 - 0.05 / 2)
      minus_z_pi <- qnorm(power_goal)

      grid_for_expit_part <- seq(lower, upper, length.out = n_points)

      conditional_power_function <- function(expit_part) {
        S1_2 <- n1_2 * expit_part
        S0_2 <- n0_2 * control_rate

        p1 <- (S1_1 + S1_2) / N1
        p0 <- (S0_1 + S0_2) / N0
        # rejection-threshold SE: uses the final pooled proportion (eq 5), so
        # both stages are clustered here (both-stage form). DE applied inside
        # the sqrt.
        sqrt_part1 <- p1 * (1 - p1) * (de1_int * n1_1 + de2_int * n1_2) / N1^2
        sqrt_part2 <- p0 * (1 - p0) * (de1_ctl * n0_1 + de2_ctl * n0_2) / N0^2
        z_alpha_sqrt_multiply_part <- z_alpha_over_2 * sqrt(sqrt_part1 + sqrt_part2)

        mu_hat_x_2 <- n1_2 * expit_part / N1 - n0_2 * control_rate / N0
        # stage-2 prediction variance: stage-1 is conditioned on (fixed), so
        # only the stage-2 increment is clustered here. DE2 applied inside the
        # sqrt (guarding against a DE^2 error on this sd-form term).
        sigma_hat_x_2 <- sqrt(
          de2_ctl * n0_2 * control_rate * (1 - control_rate) / N0^2 +
            de2_int * n1_2 * expit_part * (1 - expit_part) / N1^2
        )

        equation_result <- z_alpha_sqrt_multiply_part - S1_1 / N1 + S0_1 / N0 - mu_hat_x_2 + minus_z_pi * sigma_hat_x_2
        return(equation_result)
      }

      suppressWarnings({
        pwr_equation_values <- sapply(grid_for_expit_part, conditional_power_function)
      })

      # NA points are skipped in place, so the values stay aligned with the grid
      all_possible_expit_part_values <- grid_for_expit_part[
        !is.na(pwr_equation_values) & pwr_equation_values <= 0
      ]

      if (length(all_possible_expit_part_values) > 0) {
        final_expit_value <- refine_first_point(
          grid_for_expit_part,
          which(!is.na(pwr_equation_values) & pwr_equation_values <= 0)[1],
          function(expit_part) {
            value <- suppressWarnings(conditional_power_function(expit_part))
            !is.na(value) && value <= 0
          }
        )
      } else {
        # no attainable outcome satisfies the conditional power inequality.
        # Returning 0 would drop the power goal downstream through
        # max(0, outcome_goal), so the unreachable goal 1 is returned, as in the
        # unconditional approach.
        warn_power_goal_unreachable()
        final_expit_value <- structure(1, unreachable = TRUE)
      }
      return(final_expit_value)
    }

    desired_outcome <- cond_get_desired_outcome(
      num_centers_in_next_stage,
      patients_per_center_in_next_stage,
      data[data$group == "control", ],
      data[data$group == "treatment", ],
      power_goal,
      lower = control_rate,
      upper = 1,
      n_points = 1000,
      intervention_components_coeff[1]
    )
  }

  return(desired_outcome)
}

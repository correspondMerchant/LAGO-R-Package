# The final tests of a simulated trial, on the data of all its stages.
#
# Every test is two-sided at alpha = 0.05, the level the package's power goal
# uses. The two-arm tests count an effect only when it is in the helpful
# direction (a higher outcome), so their level is 2.5%. The tests of the
# components count an effect in either direction, so theirs is 5%.

# One row per center: its stage, arm, delivered package, characteristic, size,
# and outcome (the share with success, or the mean).
sim_center_table <- function(data, components, characteristic, outcome_type) {
  if (outcome_type == "binary") return(data)
  keys <- c("center", "period", "group", components, characteristic)
  centers <- unique(data[, keys, drop = FALSE])
  centers$y <- as.vector(tapply(data$y, data$center, mean)[as.character(centers$center)])
  centers$center_sample_size <- as.vector(table(data$center)[as.character(centers$center)])
  centers
}

# Bell-McCaffrey degrees of freedom of an HC2/CR2 variance sum_j a_j^2 e_j^2
# of one coefficient, with one row per cluster (Bell and McCaffrey 2002,
# Pustejovsky and Tipton 2018). `a` holds the weights of the coefficient and
# `m` is I - H. Under equal variances, E = sigma^2 tr(DM) and
# Var = 2 sigma^4 tr(DMDM) with D = diag(a^2), so df = tr(DM)^2 / tr(DMDM).
sim_bm_df <- function(a, m) {
  d <- a^2
  num <- sum(d * diag(m))^2
  den <- sum(outer(d, d) * m^2)
  if (!is.finite(num) || !is.finite(den) || den <= 0) return(NA_real_)
  num / den
}

# The HC2 t statistic of one coefficient of a weighted fit, with one row per
# cluster: `xt` is the model matrix times sqrt(weights) and `u` the residuals
# on the same scale. It returns the estimate's CR2 standard error, its
# Bell-McCaffrey df, and the weights a_j of the coefficient.
sim_cr2_coef <- function(xt, u, bread, coef) {
  h_mat <- xt %*% bread %*% t(xt)
  h <- diag(h_mat)
  m <- diag(nrow(xt)) - h_mat
  a <- (bread %*% t(xt))[coef, ] / sqrt(pmax(1 - h, 1e-8))
  list(se = sqrt(sum(a^2 * u^2)), df = sim_bm_df(a, m))
}

# Which primary test a design uses, chosen from the design before any data.
# `control_fraction` is the share of centers that are controls after rounding
# to whole centers, as the variance depends on the real counts.
# The pooled-variance t test is exact when every center's outcome has the
# same variance under the null, and its arm coefficient has the right
# variance whenever the stages either have the same control fraction or the
# same number of patients per center. When both change, a stage with noisier
# centers gets the wrong weight, and only the HC2 test keeps its level; it is
# much more conservative with few centers per arm, so it is used only then.
sim_primary_method <- function(control_fraction, patients) {
  same <- function(x) all(abs(x - x[1]) < 1e-9)
  if (same(control_fraction) || same(patients)) "pooled" else "hc2"
}

# The primary test: a cluster-level analysis. Each center's outcome is
# regressed on its arm and its stage, and the arm coefficient is tested with
# the pooled t on J - K - 1 degrees of freedom ("pooled"), or with an HC2
# standard error and Bell-McCaffrey degrees of freedom ("hc2"). The arms are
# assigned without looking at the data.
sim_test_center_means <- function(centers, outcome, method = c("hc2", "pooled")) {
  method <- match.arg(method)
  centers$arm <- as.numeric(centers$group == "treatment")
  stages <- length(unique(centers$period))
  formula <- if (stages > 1) stats::reformulate(c("arm", "factor(period)"), outcome) else stats::reformulate("arm", outcome)
  x <- stats::model.matrix(formula, data = centers)
  y <- centers[[outcome]]
  bread <- tryCatch(solve(crossprod(x)), error = function(e) NULL)
  if (is.null(bread) || nrow(x) <= ncol(x)) return(list(estimate = NA_real_, statistic = NA_real_, df = NA_real_, reject = NA))
  beta <- as.vector(bread %*% crossprod(x, y))
  names(beta) <- colnames(x)
  u <- as.vector(y - x %*% beta)
  if (method == "pooled") {
    df <- nrow(x) - ncol(x)
    se <- sqrt(sum(u^2) / df * bread["arm", "arm"])
  } else {
    cr2 <- sim_cr2_coef(x, u, bread, "arm")
    se <- cr2$se
    df <- cr2$df
  }
  # rounding errors are not an effect or a spread: with every center at 100%,
  # both are 0 and nothing is found, and with a perfect split of the arms the
  # statistic is infinite and an effect is found
  tiny <- 1e-10 * max(abs(y))
  estimate <- if (abs(beta[["arm"]]) <= tiny) 0 else beta[["arm"]]
  if (is.finite(se) && se <= tiny) se <- 0
  t <- estimate / se
  list(estimate = estimate, statistic = t, df = df,
       reject = !is.na(t) && is.finite(df) && df > 0 && t > stats::qt(0.975, df))
}

# The fit of the components on the center table, and the cluster-robust (CR2)
# test that they have no effect. All the covariates are center-level, so the
# center-level fit gives the same estimates as the patient-level one, and each
# center is one cluster with one row. Each component gets a CR2 t test with
# Bell-McCaffrey degrees of freedom, and the test of the components rejects
# when any of them does after a Holm correction, which keeps the chance of a
# false finding at 5% or below. The model-based Wald test (chi-square) is the
# naive test of the components. For a continuous outcome its variance comes
# from the patient-level fit (`patient_data`), as in the package and the
# papers: the center-level fit estimates the residual variance from the
# centers alone, on few degrees of freedom, so its chi-square test finds too
# many effects (5.9% against 3.4% in Simulation 3 of the continuous outcome
# paper).
sim_fit_components <- function(centers, components, characteristic, period, outcome_type, patient_data = NULL) {
  terms <- c(components, characteristic, if (period) "factor(period)")
  n <- centers$center_sample_size
  if (outcome_type == "binary") {
    events <- round(centers$proportion * n)
    centers$events <- events
    centers$non_events <- n - events
    fit <- suppressWarnings(stats::glm(
      stats::reformulate(terms, "cbind(events, non_events)"), family = stats::binomial(), data = centers
    ))
    mu <- stats::fitted(fit)
    work <- n * mu * (1 - mu)
    score_resid <- events - n * mu
  } else {
    fit <- stats::lm(stats::reformulate(terms, "y"), data = centers, weights = n)
    mu <- stats::fitted(fit)
    work <- n
    score_resid <- n * (centers$y - mu)
  }
  x <- stats::model.matrix(fit)
  beta <- stats::coef(fit)
  ok <- !is.na(beta)
  x <- x[, ok, drop = FALSE]
  beta <- beta[ok]
  xt <- x * sqrt(work)
  bread <- tryCatch(solve(crossprod(xt)), error = function(e) NULL)
  model_vcov <- if (outcome_type == "continuous" && !is.null(patient_data)) {
    stats::vcov(stats::lm(stats::reformulate(terms, "y"), data = patient_data))
  } else {
    stats::vcov(fit)
  }
  model_vcov <- model_vcov[names(beta), names(beta), drop = FALSE]
  comps <- intersect(components, names(beta))
  none <- stats::setNames(rep(NA_real_, length(components)), components)
  out <- list(
    estimate = beta[components], se_model = sqrt(diag(model_vcov))[components],
    se_cr2 = none, df_cr2 = none,
    wald_model_reject = NA, wald_cr2_reject = NA, converged = isTRUE(fit$converged %||% TRUE)
  )
  if (is.null(bread) || length(comps) < length(components) || nrow(x) <= ncol(x)) return(out)
  # the residuals on the scale of the weighted fit
  u <- score_resid / sqrt(pmax(work, 1e-12))
  pieces <- lapply(components, function(cc) sim_cr2_coef(xt, u, bread, cc))
  out$se_cr2 <- stats::setNames(vapply(pieces, `[[`, numeric(1), "se"), components)
  out$df_cr2 <- stats::setNames(vapply(pieces, `[[`, numeric(1), "df"), components)
  b <- beta[components]
  t <- b / out$se_cr2
  p_values <- 2 * stats::pt(-abs(t), out$df_cr2)
  out$wald_cr2_reject <- all(is.finite(p_values)) && any(stats::p.adjust(p_values, "holm") < 0.05)
  w_model <- tryCatch(as.numeric(t(b) %*% solve(model_vcov[components, components, drop = FALSE], b)), error = function(e) NA_real_)
  out$wald_model_reject <- is.finite(w_model) && w_model > stats::qchisq(0.95, length(components))
  out
}

# The naive two-arm test: every patient counts on their own, as if patients
# of one center were no more alike than patients of different centers. It is
# the test the package reports (two-sample, unpooled variances), and the one
# its power goal plans for. It finds too many effects when the ICC is above 0.
sim_test_two_arm <- function(centers, outcome, outcome_type, patient_data = NULL) {
  treat <- centers$group == "treatment"
  if (outcome_type == "binary") {
    n1 <- sum(centers$center_sample_size[treat])
    n0 <- sum(centers$center_sample_size[!treat])
    events <- round(centers$proportion * centers$center_sample_size)
    p1 <- sum(events[treat]) / n1
    p0 <- sum(events[!treat]) / n0
    se <- sqrt(p1 * (1 - p1) / n1 + p0 * (1 - p0) / n0)
    z <- (p1 - p0) / se
    return(list(statistic = z, reject = !is.na(z) && z > stats::qnorm(0.975)))
  }
  y1 <- patient_data$y[patient_data$group == "treatment"]
  y0 <- patient_data$y[patient_data$group == "control"]
  test <- stats::t.test(y1, y0)
  list(statistic = unname(test$statistic), reject = unname(test$statistic) > stats::qt(0.975, test$parameter))
}

`%||%` <- function(a, b) if (is.null(a)) b else a

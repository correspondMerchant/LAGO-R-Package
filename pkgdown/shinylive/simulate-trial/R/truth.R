# The truth of a simulated trial: the outcome model the data come from.
#
# Everything here is plain base R, so the same code runs in the browser
# (webR) and in a normal R session.

# Gauss-Hermite nodes and weights for E[f(Z)] with Z ~ N(0, 1), by the
# Golub-Welsch method: the eigenvalues of the Jacobi matrix of the Hermite
# polynomials are the nodes, and the squared first components of its
# eigenvectors the weights, which then sum to 1.
sim_gauss_hermite <- function(n = 40) {
  i <- seq_len(n - 1)
  jacobi <- matrix(0, n, n)
  jacobi[cbind(i, i + 1)] <- sqrt(i / 2)
  jacobi[cbind(i + 1, i)] <- sqrt(i / 2)
  e <- eigen(jacobi, symmetric = TRUE)
  list(z = e$values * sqrt(2), w = e$vectors[1, ]^2)
}
sim_gh <- sim_gauss_hermite()

# The marginal outcome: the outcome on the outcome scale, averaged over the
# center random intercept b ~ N(0, sigma^2). For a binary outcome this is
# E_b[expit(eta + b)], and for a continuous outcome (identity link) it is eta.
sim_marginal <- function(eta, sigma, outcome_type) {
  if (outcome_type == "continuous") return(eta)
  if (sigma == 0) return(stats::plogis(eta))
  as.vector(stats::plogis(outer(eta, sigma * sim_gh$z, "+")) %*% sim_gh$w)
}

# The linear predictor whose marginal outcome is p.
sim_marginal_inverse <- function(p, sigma, outcome_type) {
  if (outcome_type == "continuous") return(p)
  if (sigma == 0) return(stats::qlogis(p))
  stats::uniroot(function(e) sim_marginal(e, sigma, "binary") - p, c(-40, 40), tol = 1e-12)$root
}

# The ICC on the outcome scale of a binary outcome whose marginal rate is p,
# for a random intercept with sd sigma on the logit scale: the variance of the
# centers' rates over p(1 - p).
sim_icc_outcome <- function(sigma, p) {
  if (sigma == 0) return(0)
  eta <- sim_marginal_inverse(p, sigma, "binary")
  rates <- stats::plogis(eta + sigma * sim_gh$z)
  sum(sim_gh$w * (rates - p)^2) / (p * (1 - p))
}

# The sd of the random intercept that gives an ICC.
sim_sigma_from_icc <- function(icc, outcome_type, icc_scale, control_outcome, residual_sd) {
  if (icc == 0) return(0)
  if (outcome_type == "continuous") return(residual_sd * sqrt(icc / (1 - icc)))
  # on the logit scale, the patient-level variance is pi^2 / 3
  if (icc_scale == "latent") return(sqrt(icc * (pi^2 / 3) / (1 - icc)))
  stats::uniroot(
    function(s) sim_icc_outcome(s, control_outcome) - icc, c(1e-6, 20), tol = 1e-10
  )$root
}

# The truth. `effects` are per unit of each component, on the link scale: the
# log odds ratio for a binary outcome, the change in the mean for a continuous
# one. They are conditional, for a center with a random intercept of 0. The
# control outcome is marginal by default (averaged over centers, as an
# observed rate is), at the mean of the center characteristic.
sim_truth <- function(outcome_type = c("binary", "continuous"),
                      control_outcome,
                      effects,
                      control_outcome_scale = c("marginal", "conditional"),
                      characteristic = NULL,
                      icc = 0,
                      icc_scale = c("outcome", "latent"),
                      period_effects = NULL,
                      residual_sd = NULL) {
  outcome_type <- match.arg(outcome_type)
  control_outcome_scale <- match.arg(control_outcome_scale)
  icc_scale <- match.arg(icc_scale)
  stopifnot(is.numeric(effects), length(effects) >= 1, !is.null(names(effects)), all(nzchar(names(effects))))
  if (outcome_type == "binary") {
    if (!(control_outcome > 0 && control_outcome < 1)) stop("The control rate must be between 0 and 1.")
  } else if (is.null(residual_sd) || !(residual_sd > 0)) {
    stop("A continuous outcome needs a residual SD above 0.")
  }
  if (!(icc >= 0 && icc < 1)) stop("The ICC must be at least 0 and below 1.")
  if (!is.null(characteristic)) {
    stopifnot(is.list(characteristic), all(c("name", "mean", "sd", "effect") %in% names(characteristic)))
    if (characteristic$name %in% c(names(effects), "center", "period", "group", "proportion", "center_sample_size", "y")) {
      stop("The center characteristic needs a name of its own.")
    }
  }
  sigma <- sim_sigma_from_icc(icc, outcome_type, icc_scale, control_outcome, residual_sd)
  z_ref <- if (is.null(characteristic)) 0 else characteristic$mean
  z_effect <- if (is.null(characteristic)) 0 else characteristic$effect
  eta_control <- if (control_outcome_scale == "marginal" || outcome_type == "continuous") {
    sim_marginal_inverse(control_outcome, sigma, outcome_type)
  } else {
    stats::qlogis(control_outcome)
  }
  structure(list(
    outcome_type = outcome_type,
    components = names(effects),
    effects = effects,
    intercept = eta_control - z_effect * z_ref,
    characteristic = characteristic,
    z_ref = z_ref,
    z_effect = z_effect,
    sigma_b = sigma,
    icc = icc,
    icc_scale = icc_scale,
    period_effects = period_effects,
    residual_sd = residual_sd,
    control_outcome = control_outcome,
    control_outcome_scale = control_outcome_scale
  ), class = "sim_truth")
}

# The same truth with no effect of any component, for the null runs.
sim_null_truth <- function(truth) {
  truth$effects[] <- 0
  truth
}

# The linear predictor of a center with packages `x` (a matrix, one row per
# package), characteristic z, random intercept b, in a stage with period
# effect `period`.
sim_eta <- function(truth, x, z = truth$z_ref, b = 0, period = 0) {
  x <- matrix(x, ncol = length(truth$effects))
  as.vector(truth$intercept + x %*% truth$effects + truth$z_effect * z + b + period)
}

# The true marginal outcome of packages x at the target center. It leaves out
# any period effect, so outcomes of different stages compare.
sim_true_outcome <- function(truth, x, z = truth$z_ref) {
  sim_marginal(sim_eta(truth, x, z), truth$sigma_b, truth$outcome_type)
}

# The ICC the power goal is given, on the outcome scale, for each arm: at the
# control rate and at the outcome goal.
sim_analysis_icc <- function(truth, outcome_goal) {
  if (truth$sigma_b == 0 || truth$outcome_type == "continuous") return(NULL)
  control <- sim_true_outcome(truth, matrix(0, 1, length(truth$effects)))
  c(control = sim_icc_outcome(truth$sigma_b, control), treatment = sim_icc_outcome(truth$sigma_b, outcome_goal))
}

# The coefficients a glm without center random effects converges to: shrunk
# toward 0 on the logit scale (Zeger, Liang and Albert 1988), unchanged on the
# identity scale.
sim_marginal_effects <- function(truth) {
  if (truth$outcome_type == "continuous" || truth$sigma_b == 0) return(truth$effects)
  truth$effects / sqrt(1 + (16 * sqrt(3) / (15 * pi))^2 * truth$sigma_b^2)
}

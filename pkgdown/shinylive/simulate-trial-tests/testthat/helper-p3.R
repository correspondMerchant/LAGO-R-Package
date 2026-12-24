# The design of Scenario 1a of the power goal paper, shared by the test files.
p3_truth <- function() {
  sim_truth("binary", control_outcome = stats::plogis(0.1), effects = c(x1 = 0.3, x2 = 0.15),
            control_outcome_scale = "conditional")
}
p3_design <- function() {
  sim_design(2, 4, 40, c(0.25, 0.5), stage1 = data.frame(x1 = c(1, 0, 1), x2 = c(0, 4, 4), n_centers = 1))
}
p3_settings <- function() {
  sim_settings(c(0, 0), c(2, 8), list(c(10, 10, -1.19, 2), c(0, 2, -0.2, 0.1)), 0.7)
}

# The R code that computes a result again (lago_code()), and what an agent
# needs to say where a result came from: the package version and how to cite
# it (.lago_about()). Both go into lago_as_list().

#' The R code that computes a LAGO result again
#'
#' `lago_code()` gives the R code that computes a result of
#' [lago_optimization()], [lago_sensitivity()] or [lago_budget()] again: the
#' call with the arguments the result was made with. Arguments left at their
#' default are left out. Give the code to someone who wants to run the
#' analysis themselves, or keep it with a report.
#'
#' The data is not written into the code. The code uses a data frame named
#' `data`. With `data_code`, the code starts by making it, as in
#' `data <- read.csv("trial.csv")`. Without it, the code starts with a comment
#' that `data` must be the data frame of the analysis.
#'
#' [lago_as_list()] and [lago_to_json()] give this code as `r_code`, so an AI
#' agent can pass it on with the numbers.
#'
#' @param x A result of [lago_optimization()], [lago_sensitivity()] or
#'   [lago_budget()].
#' @param data_code A string or `NULL`. R code that gives the data, such as
#'   `"read.csv(\"trial.csv\")"`. Default `NULL`.
#' @return A character string: the lines of the code, joined by new lines.
#'   Print it with [cat()].
#' @seealso [lago_as_list()], which gives the code as `r_code`.
#' @examples
#' \donttest{
#' res <- lago_optimization(
#'   data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
#'   glm_family = "gaussian", link = "identity",
#'   intervention_components = c("gear", "qsec"),
#'   intervention_lower_bounds = c(3, 14), intervention_upper_bounds = c(5, 23),
#'   cost_list_of_vectors = list(c(0, 4), c(4, 6)), outcome_goal = 25,
#'   include_confidence_set = FALSE, quiet = TRUE
#' )
#' cat(lago_code(res, data_code = "mtcars"))
#' }
#' @export
lago_code <- function(x, data_code = NULL) {
  if (!is.null(data_code) &&
    (!is.character(data_code) || length(data_code) != 1 || is.na(data_code) || !nzchar(data_code))) {
    lago_abort("data_code_invalid",
      "'data_code' must be one string of R code that gives the data, such as \"read.csv(\\\"trial.csv\\\")\", or NULL.",
      argument = "data_code",
      fix = "Give data_code as one string of R code, or leave it out."
    )
  }
  if (inherits(x, "lago")) {
    call <- "lago_optimization"
    extra <- list()
  } else if (inherits(x, "lago_sensitivity")) {
    call <- "lago_sensitivity"
    extra <- list(parameter = attr(x, "parameter"), values = x$value)
  } else if (inherits(x, "lago_budget")) {
    call <- "lago_budget"
    n_grid <- attr(x, "n_grid")
    extra <- list(budget = x$budget, n_grid = if (!identical(n_grid, 25L)) n_grid)
  } else {
    lago_abort("not_a_lago_result",
      paste0(
        "lago_code() takes a result of lago_optimization(), lago_sensitivity() ",
        "or lago_budget(), not an object of class '", paste(class(x), collapse = "', '"), "'."
      ),
      argument = "x",
      fix = "Pass the result of lago_optimization(), lago_sensitivity() or lago_budget()."
    )
  }
  args <- attr(x, "lago_call_args")
  if (is.null(args)) {
    lago_abort("result_without_call",
      "This result does not carry the arguments of its call, so its code cannot be written. Compute it again with the current version of the package.",
      argument = "x",
      fix = paste0("Run ", call, "() again with the current version of the package and pass its result.")
    )
  }
  args <- c(.lago_code_args(args), extra[!vapply(extra, is.null, logical(1))])
  lines <- vapply(names(args), function(name) {
    paste0("  ", name, " = ", paste(deparse(args[[name]], width.cutoff = 500L), collapse = " "))
  }, character(1))
  paste(c(
    "library(LAGOtrials)",
    if (is.null(data_code)) "# `data` is the data frame of the analysis" else paste("data <-", data_code),
    paste0("result <- ", call, "("),
    paste0(c("  data = data", lines), collapse = ",\n"),
    ")"
  ), collapse = "\n")
}

# the arguments of lago_optimization() in a call, in the order of its
# formals, without the data and quiet, and without those that have their
# default value
.lago_code_args <- function(args) {
  defaults <- formals(lago_optimization)
  no_default <- names(defaults)[!nzchar(as.character(defaults))]
  args <- args[order(match(names(args), names(defaults)))]
  args$data <- NULL
  args$quiet <- NULL
  keep <- vapply(names(args), function(name) {
    value <- args[[name]]
    if (name %in% no_default) return(TRUE)
    if (!name %in% names(defaults)) return(!is.null(value))
    default <- tryCatch(eval(defaults[[name]], baseenv()), error = function(e) e)
    !identical(value, default)
  }, logical(1))
  args[keep]
}

# the package version, and the software and the method paper to cite
.lago_about <- function() {
  desc <- utils::packageDescription("LAGOtrials")
  version <- desc$Version
  people <- eval(parse(text = desc[["Authors@R"]]))
  authors <- Filter(function(p) "aut" %in% p$role, people)
  names <- vapply(authors, function(p) {
    paste(p$family, paste(substr(p$given, 1, 1), collapse = ""))
  }, character(1))
  list(
    package = "LAGOtrials",
    version = version,
    cite = list(
      software = paste0(
        paste(names, collapse = ", "), ". LAGOtrials: ", gsub("\\s+", " ", desc$Title),
        ". R package version ", version, ". https://CRAN.R-project.org/package=LAGOtrials"
      ),
      method = paste(
        "Bing A, Spiegelman D, Nevo D, Lok JJ. Learn-As-you-GO (LAGO) Trials:",
        "Optimizing Treatments and Preventing Trial Failure Through Ongoing",
        "Learning. Biometrics. 2025;81(2):ujaf061. https://doi.org/10.1093/biomtc/ujaf061"
      )
    )
  )
}

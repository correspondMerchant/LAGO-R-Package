# Errors that a program, such as an AI agent, can act on.
#
# Every refusal of the package is a condition of class "lago_error" with
# three fields beside its message:
# * code: a short stable name of the problem, such as "bounds_order", listed
#   in lago_error_codes()
# * argument: the argument to change, or NULL
# * fix: one sentence on how to fix it, or NULL
# The message itself is unchanged, so a person reads the same text as before.

#' Stop with a LAGO error that carries a code, an argument and a fix
#'
#' @param code A code from [lago_error_codes()].
#' @param message The message, as `stop()` would take it.
#' @param argument The name of the argument to change, or `NULL`.
#' @param fix One sentence on how to fix the problem, or `NULL`.
#' @param call The call to show, as in `stop()`. By default the function that
#'   called `lago_abort()`.
#' @noRd
lago_abort <- function(code, message, argument = NULL, fix = NULL,
                       call = sys.call(-1)) {
  stop(lago_error(code, message, argument, fix, call))
}

# the condition object itself, also used where an error is built but raised
# later
lago_error <- function(code, message, argument = NULL, fix = NULL, call = NULL) {
  if (!is.character(code) || length(code) != 1 || !code %in% lago_error_catalog_rows()$code) {
    stop(paste0("Internal error: unknown LAGO error code '", paste(code, collapse = ", "), "'."))
  }
  structure(
    class = c(paste0("lago_error_", code), "lago_error", "error", "condition"),
    list(
      message = paste(message, collapse = ""), call = call,
      code = code, argument = argument, fix = fix
    )
  )
}

#' The codes of the errors LAGOtrials gives
#'
#' Every refusal of the package is an error of class `"lago_error"`. Beside its
#' message it carries a `code` from this table, the `argument` to change (when
#' there is one) and a `fix`, one sentence on how to fix the problem. A
#' program, such as an AI agent, can read these fields with
#' `tryCatch(..., lago_error = function(e) e$code)` instead of reading the
#' message. The codes are stable: a code is never reused for another problem.
#'
#' @return A data frame with one row per code and the columns `code` and
#'   `description`.
#' @examples
#' head(lago_error_codes())
#' e <- tryCatch(
#'   lago_optimization(data = NULL, outcome_name = "y", outcome_type = "binary"),
#'   lago_error = function(e) e
#' )
#' e$code
#' e$fix
#' @export
lago_error_codes <- function() {
  lago_error_catalog_rows()
}

# The catalog of LAGO error codes. Each code names one kind of problem. A new
# refusal reuses a code when the problem is the same kind, and gets a new row
# otherwise. Codes are never renamed or reused for another problem, since
# programs read them. Each area of the package keeps its own rows in a data
# frame named .lago_errors_<area> (in R/errors_<area>.R), and the catalog is
# all of them. The tests check that every code used in R/ is in the catalog,
# that each code is listed once, and that every listed code is used.
.lago_errors_core <- data.frame(
  code = "internal",
  description = "A problem inside the package, not in the input. Please report it.",
  stringsAsFactors = FALSE
)

lago_error_catalog_rows <- function() {
  ns <- asNamespace("LAGOtrials")
  parts <- grep("^\\.lago_errors_", ls(ns, all.names = TRUE), value = TRUE)
  out <- do.call(rbind, lapply(sort(parts), function(p) get(p, envir = ns)))
  out <- out[order(out$code), c("code", "description"), drop = FALSE]
  rownames(out) <- NULL
  out
}

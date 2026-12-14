# Progress of the slow loops, for a program that shows it, such as the MCP
# server. The option "lago.progress" may hold a function(done, total,
# message), which lago_sensitivity() calls after each run. Inside
# lago_budget(), whose number of runs is not known in advance, total is NA and
# done counts every run of the search. Without the option nothing is called.

.lago_progress <- new.env(parent = emptyenv())

# called after run i of n of a sweep
.lago_progress_tick <- function(i, n) {
  callback <- getOption("lago.progress")
  if (!is.function(callback)) return(invisible(NULL))
  if (isTRUE(.lago_progress$in_budget)) {
    .lago_progress$done <- .lago_progress$done + 1L
    callback(.lago_progress$done, NA_real_,
      sprintf("budget search: %d run(s) done", .lago_progress$done))
  } else {
    callback(i, n, sprintf("run %d of %d", i, n))
  }
  invisible(NULL)
}

# lago_budget() counts the runs of all its sweeps together
.lago_progress_start_budget <- function() {
  old <- list(in_budget = .lago_progress$in_budget, done = .lago_progress$done)
  .lago_progress$in_budget <- TRUE
  .lago_progress$done <- 0L
  old
}

.lago_progress_end_budget <- function(old) {
  .lago_progress$in_budget <- old$in_budget
  .lago_progress$done <- old$done
  invisible(NULL)
}

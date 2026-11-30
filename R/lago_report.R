#' Generate an HTML report for a LAGO optimization result
#'
#' @description Renders a self-contained, interactive HTML report for the object
#' returned by [lago_optimization()]. The report knits a bundled parameterized R
#' Markdown template. Its text sections use the same labels and the same
#' formatted lines as the console methods ([print.lago()] / [summary.lago()]),
#' but the report orders them differently and adds plots. It shows the inputs
#' recap, the recommended intervention, its cost, the estimated outcome (with
#' its confidence interval, 95% by default) and goal, the power goal (when
#' present), the confidence set (size, cost IQR, and first rows, or the reason
#' there is no set), the overall intervention-effect test (when present), and
#' the fitted outcome-model coefficient table. A `sessionInfo()` footer records
#' the environment the report was produced in.
#'
#' No new statistics are computed; every value is taken verbatim from an
#' existing field on `x` and formatted exactly as the console output formats it.
#'
#' @details The report is interactive and drawn entirely client-side with the
#' bundled D3 v7 library (`inst/js/d3.v7.min.js`) plus `inst/js/lago-report.js`,
#' both inlined into the HTML so the output is a single self-contained,
#' offline file with no external asset references (no CDN, no Shiny, no
#' additional widget frameworks). It adds two interactive views:
#'
#' \itemize{
#'   \item an interactive confidence-set plot: a hover-enabled scatter for a
#'     two-component intervention (with the recommended intervention
#'     highlighted) or a one-dimensional strip for a single component. The plot
#'     is drawn for one or two components only, as [plot.lago()] is. With three
#'     or more components, or when there is no confidence set, the plot section
#'     is left out, and the confidence set section still gives its size or the
#'     reason there is no set.
#'   \item interactive cost curves: for each intervention component, its
#'     total-cost curve and marginal (per-unit) cost curve, each with a hover
#'     read-out, drawn from the result's cost functions and bounds.
#' }
#'
#' Rendering requires the \pkg{rmarkdown}, \pkg{knitr}, and \pkg{jsonlite}
#' packages (all listed under Suggests). If they are not installed, an
#' informative error is raised.
#'
#' @param x A "lago" object returned by [lago_optimization()].
#' @param output_file A character string. The path to write the HTML report to.
#' If `NULL` (the default), a temporary file with a `.html` extension is used.
#' If it is an existing folder, the report is written in it as
#' `lago_report.html`. A file path must end in `.html` or `.htm`, since the
#' report is always an HTML file.
#' @param title A character string. The report title. Every character shows
#' as typed, so markdown, HTML and math are not interpreted. A line break
#' becomes one space, and spaces at the start and end are dropped. An empty or
#' missing title (`""`, `NA` or `NULL`) uses the default title. The title
#' must be UTF-8 text, or text marked as latin1 with [Encoding()], which is
#' converted to UTF-8.
#' Default value without user specification: "LAGO optimization report".
#' @param open A boolean. If `TRUE`, opens the rendered report in a browser via
#' [utils::browseURL()]. Default value without user specification: `FALSE`.
#' @param ... Additional arguments passed to [rmarkdown::render()], such as
#' `quiet = FALSE` to see the rendering, or `envir`. The input, the output
#' folder and the parameters are set by `lago_report()`, so `input`,
#' `output_dir` and `params` are refused. Use `output_file` and `title`
#' instead. The report is always one self-contained HTML file, so
#' `output_format`, `output_options`, `output_yaml`, `run_pandoc` and
#' `runtime` are refused too. Every argument here must be named with its full
#' name (`run_p` for `run_pandoc` is refused), and `quiet` must be `TRUE` or
#' `FALSE`.
#'
#' @return The path to the rendered HTML file, invisibly.
#'
#' @examples
#' # lago_report() renders an HTML file with rmarkdown, so it is wrapped in
#' # \dontrun: it writes to disk and invokes pandoc, and running a document
#' # render inside an in-process documentation build (e.g. pkgdown) can deadlock.
#' \dontrun{
#' result <- lago_optimization(
#'   data = BB_data,
#'   outcome_name = "pp3_oxytocin_mother",
#'   outcome_type = "binary",
#'   glm_family = "binomial",
#'   intervention_components = c("coaching_updt", "launch_duration"),
#'   center_characteristics = c("birth_volume_100"),
#'   center_characteristics_optimization_values = 1.75,
#'   intervention_lower_bounds = c(1, 1),
#'   intervention_upper_bounds = c(40, 5),
#'   cost_list_of_vectors = list(c(0, 1700), c(0, 8000)),
#'   outcome_goal = 0.85,
#'   outcome_goal_intention = "maximize",
#'   confidence_set_grid_step_size = c(1, 1),
#'   quiet = TRUE
#' )
#' report_path <- lago_report(result)
#' }
#'
#' @family LAGO functions
#' @seealso [lago_optimization()]
#' @export
lago_report <- function(x,
                        output_file = NULL,
                        title = "LAGO optimization report",
                        open = FALSE,
                        ...) {
  if (!inherits(x, "lago")) {
    cli::cli_abort(c(
      "{.arg x} must be a {.cls lago} object.",
      "i" = "Pass the value returned by {.fn lago_optimization}."
    ), class = c("lago_error_not_a_lago_result", "lago_error"), code = "not_a_lago_result",
      argument = "x", fix = "Pass the result of lago_optimization() as x.")
  }

  # rmarkdown + knitr render the template; jsonlite serializes the data the
  # interactive D3 plots read. All three are Suggests-only, so guard before
  # touching them.
  needed_pkgs <- c("rmarkdown", "knitr", "jsonlite")
  missing_pkgs <- .lago_missing_packages(needed_pkgs)
  if (length(missing_pkgs) > 0) {
    # Build a copy-pasteable, valid install command with quoted package names.
    # Interpolating the bare vector inside {.code} would collapse to
    # "rmarkdown and knitr" (unquoted), which does not parse.
    install_hint <- paste0(
      "install.packages(c(",
      paste(encodeString(missing_pkgs, quote = "\""), collapse = ", "),
      "))"
    )
    cli::cli_abort(c(
      "{.fn lago_report} needs the {.pkg {missing_pkgs}} package{?s}.",
      "i" = "Install {?it/them} with {.code {install_hint}}."
    ), class = c("lago_error_package_missing", "lago_error"), code = "package_missing",
      argument = NULL, fix = "Install the missing packages and try again.")
  }

  template <- .lago_report_template()
  if (!nzchar(template) || !file.exists(template)) {
    cli::cli_abort(
      "Could not find the bundled report template {.file lago_report.Rmd}.",
      class = c("lago_error_internal", "lago_error"), code = "internal",
      argument = NULL, fix = "Reinstall the LAGOtrials package."
    )
  }

  if (is.null(output_file)) {
    output_file <- tempfile(fileext = ".html")
  }
  if (!is.character(output_file) || length(output_file) != 1 || is.na(output_file) || !nzchar(output_file)) {
    cli::cli_abort("{.arg output_file} must be one path, or {.code NULL} for a temporary file.",
      class = c("lago_error_output_file_invalid", "lago_error"), code = "output_file_invalid",
      argument = "output_file", fix = "Give output_file as one file path, or leave it NULL.")
  }
  # a folder gets the report inside it, not a file named after it next to it
  if (dir.exists(output_file)) {
    output_file <- file.path(output_file, "lago_report.html")
  } else if (endsWith(output_file, "/") || endsWith(output_file, "\\")) {
    cli::cli_abort(c(
      "The folder {.file {output_file}} does not exist.",
      "i" = "Create it first, or give a file path that ends in {.file .html}."
    ), class = c("lago_error_output_folder_missing", "lago_error"), code = "output_folder_missing",
      argument = "output_file", fix = "Create the folder first, or give a file path that ends in .html.")
  }
  # The folder of the report is created when it is missing, from its nearest
  # folder that exists. A file in the way cannot become a folder, and a folder
  # that cannot be written in would make pandoc fail with a bare error code.
  parent <- dirname(output_file)
  while (!file.exists(parent) && dirname(parent) != parent) parent <- dirname(parent)
  if (file.exists(parent) && !dir.exists(parent)) {
    cli::cli_abort(c(
      "The report cannot be written in {.file {parent}}, because it is a file and not a folder.",
      "i" = "Give a path in a folder for {.arg output_file}."
    ), class = c("lago_error_output_folder_is_file", "lago_error"), code = "output_folder_is_file",
      argument = "output_file", fix = "Give a path inside a folder for output_file.")
  }
  if (dir.exists(parent) && file.access(parent, 2) != 0) {
    cli::cli_abort(c(
      "The report {.file {output_file}} cannot be written, because the folder {.file {parent}} cannot be written in.",
      "i" = "Give a path in a folder you can write in for {.arg output_file}."
    ), class = c("lago_error_output_folder_not_writable", "lago_error"), code = "output_folder_not_writable",
      argument = "output_file", fix = "Give a path inside a folder you can write in.")
  }
  # The report is always HTML. Another extension would make pandoc fail (.pdf)
  # or write HTML into a file of another kind, such as a user's .Rmd file.
  if (!tolower(tools::file_ext(output_file)) %in% c("html", "htm")) {
    cli::cli_abort(c(
      "{.arg output_file} must end in {.file .html} or {.file .htm}, not {.file {basename(output_file)}}.",
      "i" = "{.fn lago_report} writes an HTML file only."
    ), class = c("lago_error_output_file_not_html", "lago_error"), code = "output_file_not_html",
      argument = "output_file", fix = "Give output_file a name that ends in .html.")
  }
  # A missing or empty title would leave the page with the name of a working
  # file as its title, so the default title is used instead.
  # Text marked as latin1 is converted to UTF-8 here, and so is unmarked text
  # in a locale with a legacy encoding such as latin1. Other bytes that are not
  # UTF-8 cannot be read as text, such as "\xe9" in a UTF-8 or C locale, so
  # they get a message that names the title, not an error from deep inside the
  # rendering.
  title <- as.character(title)
  codeset <- toupper(l10n_info()[["codeset"]] %||% "")
  legacy <- !isTRUE(l10n_info()[["UTF-8"]]) && !codeset %in% c("", "ANSI_X3.4-1968", "US-ASCII", "ASCII")
  convertible <- Encoding(title) == "latin1" | (Encoding(title) == "unknown" & legacy)
  if (any(!is.na(title) & !convertible & !validUTF8(title))) {
    cli::cli_abort(c(
      "{.arg title} is not valid UTF-8 text.",
      "i" = "Give the title as UTF-8 text, or mark text in another encoding with {.fn Encoding}, such as {.code Encoding(title) <- \"latin1\"}."
    ), class = c("lago_error_title_not_utf8", "lago_error"), code = "title_not_utf8",
      argument = "title", fix = "Give the title as UTF-8 text, or mark its encoding with Encoding().")
  }
  title <- enc2utf8(title)
  title <- title[!is.na(title) & nzchar(trimws(title))]
  if (length(title) == 0) title <- "LAGO optimization report"
  output_file <- normalizePath(output_file, mustWork = FALSE)

  # quiet and envir have defaults the caller may change. The rest is how the
  # report is built, so passing it would clash with the call below.
  dots <- list(...)
  if (length(dots) > 0 && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    cli::cli_abort(c(
      "Every argument of {.fn lago_report} passed on to {.fn rmarkdown::render} must be named.",
      "i" = "For example, use {.code quiet = FALSE}."
    ), class = c("lago_error_render_argument_unnamed", "lago_error"), code = "render_argument_unnamed",
      argument = "...", fix = "Name every extra argument, such as quiet = FALSE.")
  }
  # R matches a name that is only the start of an argument name, so run_p
  # would reach run_pandoc past the checks below. charmatch() finds such a
  # name, also when it is the start of more than one argument name (0).
  render_names <- names(formals(rmarkdown::render))
  matched <- charmatch(names(dots), render_names)
  partial <- names(dots)[!is.na(matched) & !names(dots) %in% render_names]
  if (length(partial) > 0) {
    cli::cli_abort(c(
      "Write the names of the arguments of {.fn lago_report} passed on to {.fn rmarkdown::render} in full.",
      "x" = "{.arg {partial}} {?is/are} only the start of {?an argument name/argument names}.",
      "i" = "For example, use {.code quiet = FALSE}, not {.code qui = FALSE}."
    ), class = c("lago_error_render_argument_partial", "lago_error"), code = "render_argument_partial",
      argument = partial[1], fix = "Write the full name of each argument passed on to rmarkdown::render().")
  }
  fixed <- intersect(names(dots), c("input", "output_dir", "params"))
  if (length(fixed) > 0) {
    cli::cli_abort(c(
      "{.fn lago_report} sets {.arg {fixed}} itself.",
      "i" = "Choose where the report goes with {.arg output_file}, and its title with {.arg title}."
    ), class = c("lago_error_render_argument_reserved", "lago_error"), code = "render_argument_reserved",
      argument = fixed[1], fix = "Leave this argument out and use output_file and title instead.")
  }
  # The report is always one self-contained HTML file. These arguments would
  # make another kind of output, a page that needs files next to it, or no
  # page at all.
  kind <- intersect(names(dots), c("output_format", "output_options", "output_yaml", "run_pandoc", "runtime"))
  if (length(kind) > 0) {
    cli::cli_abort(c(
      "{.fn lago_report} does not accept {.arg {kind}}.",
      "i" = "The report is always one self-contained HTML file."
    ), class = c("lago_error_render_argument_not_allowed", "lago_error"), code = "render_argument_not_allowed",
      argument = kind[1], fix = "Leave this argument out, since the report is always one HTML file.")
  }
  if ("quiet" %in% names(dots) && !(isTRUE(dots$quiet) || isFALSE(dots$quiet))) {
    cli::cli_abort("{.arg quiet} must be {.code TRUE} or {.code FALSE}.",
      class = c("lago_error_quiet_not_logical", "lago_error"), code = "quiet_not_logical",
      argument = "quiet", fix = "Set quiet to TRUE or FALSE.")
  }
  render_args <- utils::modifyList(
    list(quiet = TRUE, envir = new.env(parent = globalenv())),
    dots
  )

  # render() writes its working files next to its input, so it renders a copy
  # of the template in a folder of its own. The installed package folder may be
  # read only, and two reports made at the same time must not share files.
  work <- tempfile("lago_report_")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  input <- file.path(work, basename(template))
  file.copy(template, input)
  # split the requested path into directory + file for output_dir/output_file
  rendered <- do.call(rmarkdown::render, c(list(
    input = input,
    output_file = basename(output_file),
    output_dir = dirname(output_file),
    params = list(x = x, title = title)
  ), render_args))

  if (isTRUE(open)) {
    utils::browseURL(rendered)
  }

  invisible(rendered)
}

# The report title as the inside of a YAML double quoted string. Every ASCII
# punctuation character becomes a numeric HTML entity, such as &#40; for "(".
# pandoc reads an entity as the plain character, so the title shows literally
# in the heading and in the page title: no emphasis, links, raw HTML or math.
# A backslash escape is not enough, because pandoc reads \( and \[ as the start
# of math. Every other control character (C0, DEL and C1, such as a tab, an
# escape or NEL) and the line and paragraph separators U+2028 and U+2029 become
# an entity too, as YAML refuses most of them as they are and reads NEL and
# the separators as a space. So do the Unicode noncharacters, such as U+FFFE
# and U+FFFF, which YAML refuses too. The entities hold no backslash or double
# quote, so nothing else needs escaping for YAML.
# A title is one line: pandoc reads a title over several lines as markdown
# blocks, where a line that starts with 4 spaces is code. So the line breaks,
# with the spaces around them, become one space, and the spaces at the start
# and end are dropped, since 4 of them at the start would be code too.
.lago_report_title_yaml <- function(title) {
  title <- enc2utf8(paste(as.character(title), collapse = " "))
  title <- gsub("[ \r\n]*[\r\n][ \r\n]*", " ", title, perl = TRUE)
  title <- gsub("^ +| +$", "", title, perl = TRUE)
  chars <- strsplit(title, "", fixed = TRUE)[[1]]
  code <- vapply(chars, utf8ToInt, integer(1), USE.NAMES = FALSE)
  punct <- grepl("^[!-/:-@\\[-`{-~]$", chars, perl = TRUE)
  # the noncharacters U+FDD0 to U+FDEF and the last two code points of every
  # plane, such as U+FFFE and U+FFFF, which YAML refuses as they are
  nonchar <- (code >= 64976L & code <= 65007L) | code %% 65536L >= 65534L
  control <- code < 32L | (code >= 127L & code <= 159L) | code %in% c(8232L, 8233L) | nonchar
  escape <- punct | control
  chars[escape] <- paste0("&#", code[escape], ";")
  paste(chars, collapse = "")
}

# Text built from the data, such as a center name in a row name of the
# coefficient table, as markdown that shows it as typed. Every ASCII
# punctuation character becomes a numeric HTML entity, as in the title, so
# "*a*", "<b>a</b>", "$1$" and "A|B" are not read as emphasis, HTML, math or a
# table cell border. A line break becomes a space, so a table row stays one
# line. NA stays NA.
.lago_md_escape <- function(x) {
  x <- enc2utf8(as.character(x))
  vapply(x, function(s) {
    if (is.na(s)) return(NA_character_)
    s <- gsub("[\r\n]+", " ", s, perl = TRUE)
    chars <- strsplit(s, "", fixed = TRUE)[[1]]
    punct <- grepl("^[!-/:-@\\[-`{-~]$", chars, perl = TRUE)
    chars[punct] <- paste0("&#", vapply(chars[punct], utf8ToInt, integer(1)), ";")
    paste(chars, collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

# A data frame for knitr::kable() in the report, with its row names, column
# names and text columns escaped with .lago_md_escape(). Numeric columns are
# left as they are, so kable() still formats and aligns them.
.lago_md_escape_df <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  text_cols <- vapply(df, function(v) is.character(v) || is.factor(v), logical(1))
  df[text_cols] <- lapply(df[text_cols], .lago_md_escape)
  names(df) <- .lago_md_escape(names(df))
  if (.row_names_info(df) > 0) rownames(df) <- .lago_md_escape(rownames(df))
  df
}

# The Suggests packages of the report that are not installed, in a function of
# its own so a test can make one look missing.
.lago_missing_packages <- function(pkgs) {
  pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
}

# The bundled report template, in a function of its own so a test can point it
# at a copy.
.lago_report_template <- function() {
  system.file("rmarkdown", "lago_report.Rmd", package = "LAGOtrials")
}

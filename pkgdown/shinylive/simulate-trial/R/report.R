# The report: one HTML file with the settings, the results and a methods
# paragraph, which a browser can print and a word processor can open.

page_references <- c(
  "Nevo D, Lok JJ, Spiegelman D. Analysis of \"Learn-As-You-Go\" (LAGO) studies. Annals of Statistics 2021.",
  "Bing A, Spiegelman D, Nevo D, Lok JJ. Learn-As-you-GO (LAGO) Trials: Optimizing Treatments and Preventing Trial Failure Through Ongoing Learning. Biometrics 2025.",
  "Bing A, Spiegelman D, Lok JJ. LAGO Trials: Optimizing Trials for Effectiveness and Power to Prevent Failed Trials. arXiv:2509.11479.",
  "Bui MT and others. Addressing Confounding by Indication Through (Un)Measured Centre Characteristics in LAGO Trials. arXiv:2604.13276."
)

and_list <- function(x) {
  n <- length(x)
  if (n < 2) return(paste(x))
  if (n == 2) return(paste(x, collapse = " and "))
  paste0(paste(x[-n], collapse = ", "), ", and ", x[n])
}

# The methods paragraphs: the trial, the guesses, and how it was simulated.
methods_text <- function(cfg, s, version) {
  d <- cfg$design
  truth <- cfg$truth
  comps <- truth$components
  binary <- truth$outcome_type == "binary"
  number <- function(x) format(signif(x, 6), digits = 6, scientific = FALSE, trim = TRUE, big.mark = ",")
  cells <- d$stage1[d$stage1$n_centers > 0, , drop = FALSE]
  package <- function(x) and_list(paste(comps, "=", vapply(x, number, "")))
  groups <- vapply(seq_len(nrow(cells)), function(i) {
    paste0(package(unlist(cells[i, comps])), " in ", cells$n_centers[i], if (cells$n_centers[i] == 1) " center" else " centers")
  }, "")
  stages <- vapply(seq_len(d$stages), function(k) {
    sprintf("%d centers with %s patients each in stage %d (%d control and %d intervention)", d$centers[k], number(d$patients[k]), k,
            d$n_control[k], d$centers[k] - d$n_control[k])
  }, "")
  ch <- truth$characteristic
  design <- paste0(
    "The planned trial is a Learn-As-you-GO (LAGO) trial with ", d$stages, " stages: ", and_list(stages),
    ". Each center takes part in one stage. In stage 1, the intervention centers are asked to deliver these packages: ", paste(groups, collapse = "; "),
    ". After each stage, the package for the next stage is the cheapest one within the bounds that is expected to reach ",
    if (binary) "a success rate of " else "a mean outcome of ", number(cfg$settings$outcome_goal),
    if (!is.null(ch)) paste0(" at a center whose characteristic is ", number(sim_target_z(truth, cfg$settings))),
    ", estimated from the data of all stages so far",
    if (!is.null(cfg$settings$power_goal)) paste0(", and to give a two-arm z test of the package that counts every patient a power of ",
                                                  number(100 * cfg$settings$power_goal), "% (", cfg$settings$power_goal_approach, " approach)"),
    ". When the data suggest that no package within the bounds reaches the goal, the recommendation moves back toward the package of the stage before."
  )
  effects <- if (binary) exp(truth$effects) else truth$effects
  trend <- truth$period_effects
  guesses <- paste0(
    "We assumed ", if (binary) "a success rate of " else "a mean outcome of ", number(truth$control_outcome), " in ",
    if (is.null(ch)) "the control centers" else "control centers with the average value of the characteristic below",
    if (!is.null(trend)) " in stage 1", ", ",
    if (binary) "odds ratios" else "changes in the mean", " per unit of ", and_list(paste(vapply(effects, number, ""), "for", comps)),
    ", and an intracluster correlation (ICC) of ", number(truth$icc),
    if (!binary) paste0(", with a residual standard deviation of ", number(truth$residual_sd)), ".",
    if (!is.null(trend)) paste0(" The outcome was assumed to change over time, by ", if (binary) "an odds ratio" else "a change in the mean", " of ",
                                number(if (binary) exp(trend[2]) else trend[2]), " per stage."),
    if (!is.null(ch)) paste0(" Centers were assumed to differ in a measured characteristic with mean ", number(ch$mean), ", standard deviation ", number(ch$sd), " and ",
                             if (binary) "an odds ratio" else "a change in the mean", " of ", number(if (binary) exp(ch$effect) else ch$effect), " per unit."),
    if (any(d$delivery_sd > 0)) paste0(" The package a center delivered was assumed to vary around the one it was asked for, with a standard deviation of ",
                                       and_list(paste(vapply(rep_len(d$delivery_sd, length(comps)), number, ""), "for", comps)), "."),
    if (any(d$confounding != 0) && any(d$delivery_sd > 0) && truth$sigma_b > 0) paste0(" The correlation between a center's delivery and its random effect was assumed to be ", number(d$confounding[1]), ".")
  )
  method <- sim_primary_method(d$n_control / d$centers, d$patients)
  runs <- paste0(
    "We simulated the trial ", number(s$n_runs), " times under these assumptions",
    if (s$n_null > 0) paste0(" and ", number(s$n_null), " times with no effect of any component"), ", with seed ", cfg$run$seed,
    ". Recommendations were made with lago_optimization() of the LAGOtrials R package, version ", version,
    ". The primary analysis compares the center means of the two arms within each stage at a one-sided level of 2.5%, with ",
    if (method == "pooled") "a pooled-variance t test" else "a t test with HC2 standard errors and Bell-McCaffrey degrees of freedom", "."
  )
  get <- function(measure) {
    t <- s$tests
    t[t$measure == measure & t$what == "Center-level test (primary)" & t$design == "LAGO", ]
  }
  share <- function(row) paste0(pct(row$estimate), if (!is.na(row$mcse) && row$mcse > 0) paste0(" (Monte Carlo standard error ", formatC(100 * row$mcse, format = "f", digits = 1), " points)"))
  results <- c(
    if (s$n_runs > 0) {
      rec <- s$recommendations
      fin <- rec[rec$recommendation == "Final package (LAGO)", ]
      paste0("The estimated power is ", share(get("Power")), ". The final recommended package truly reached the goal in ", pct(fin$reach_goal), " of the simulated trials.")
    },
    if (s$n_null > 0) paste0("With no effect, the primary test found one in ", share(get("Type I error")), " of the simulated trials.")
  )
  c(design, guesses, runs, paste(results, collapse = " "))
}

# The settings as the user gave them, with the labels of the page. Fields the
# run did not use are left out.
settings_rows <- function(values) {
  used <- function(id) {
    part <- suppressWarnings(as.integer(sub("^comp_.*_([0-9])$", "\\1", id)))
    if (grepl("^comp_", id) && !is.na(part) && part > as.integer(values$n_components)) return(FALSE)
    if (grepl("^comp_stage1_", id)) return(identical(values$stage1_mode, "one"))
    switch(id,
      stage1_groups = identical(values$stage1_mode, "groups"),
      char_mean = , char_sd = , char_effect = , target_z = isTRUE(values$use_characteristic),
      power_goal = , power_goal_approach = isTRUE(values$use_power_goal),
      residual_sd = identical(values$outcome_type, "continuous"),
      n_runs = , n_null = FALSE,
      TRUE)
  }
  ids <- Filter(used, names(values))
  label <- function(id) {
    i <- sub("^comp_.*_([0-9])$", "\\1", id)
    paste0(help_inputs[[help_key(id)]]$label, if (grepl("^comp_", id)) paste0(" (", values[[paste0("comp_name_", i)]], ")"))
  }
  shown <- function(v) {
    if (is.null(v) || !length(v) || (length(v) == 1 && (is.na(v) || !nzchar(v)))) return("blank")
    if (is.logical(v)) return(if (isTRUE(v)) "yes" else "no")
    if (is.numeric(v)) return(exact(v))
    gsub("\n", "; ", trimws(v), fixed = TRUE)
  }
  data.frame(id = ids, setting = vapply(ids, label, ""), value = vapply(values[ids], shown, ""), stringsAsFactors = FALSE)
}

# The settings of everything in the report, one column each. `sets` is a named
# list of input values.
settings_table <- function(sets) {
  all_rows <- lapply(sets, settings_rows)
  labels <- unique(do.call(rbind, all_rows)[c("id", "setting")])
  # the same field has another label when two designs name a component differently
  labels <- labels[order(match(labels$id, names(default_preset))), , drop = FALSE]
  columns <- lapply(all_rows, function(r) {
    i <- match(paste(labels$id, labels$setting), paste(r$id, r$setting))
    ifelse(is.na(i), "", htmltools::htmlEscape(r$value[i]))
  })
  html_table(data.frame(htmltools::htmlEscape(labels$setting), as.data.frame(unname(columns), col.names = seq_along(columns)), stringsAsFactors = FALSE),
             c("Setting", names(sets)))
}

# A plot as an <img> with its data inside, so the report is one file. NULL
# when the plot cannot be drawn: the tables have the numbers.
plot_image <- function(draw, alt, width = 900, height = 480) {
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file))
  before <- grDevices::dev.cur()
  ok <- tryCatch({
    grDevices::png(file, width = width, height = height, res = 110)
    draw()
    TRUE
  }, error = function(e) FALSE, finally = while (grDevices::dev.cur() != before && grDevices::dev.cur() > 1) grDevices::dev.off())
  if (!ok || !file.exists(file)) return(NULL)
  data <- jsonlite::base64_enc(readBin(file, "raw", file.size(file)))
  tags$img(src = paste0("data:image/png;base64,", gsub("[\r\n]", "", data)), alt = alt, style = "max-width: 100%;")
}

# `main`, `compare` and `what_if` are NULL when the user did not run them.
report_page <- function(main, compare, what_if, version, margin = 0, date = Sys.Date()) {
  part <- function(title, ...) tagList(tags$h2(title), ...)
  # the margin can change after the runs, and the summaries use the last one
  values_of <- function(x) modifyList(x$values, list(success_margin = margin))
  sets <- list()
  if (!is.null(main)) sets[["Simulated trial"]] <- values_of(main)
  for (it in compare$items) sets[[paste("Design:", it$name)]] <- values_of(it)
  if (!is.null(what_if)) sets[["What if"]] <- values_of(what_if$items[[1]])
  warned <- function(cfg) lapply(cfg$warnings, function(m) p(class = "note", m))
  body <- tagList(
    tags$h1("LAGO trial simulation report"),
    p(paste0("Made on ", format(date, "%Y-%m-%d"), " with the experimental LAGO trial simulator, LAGOtrials ", version, " and R ", getRversion(), ".")),
    p(class = "note", strong("Experimental. "), "These results are not validated for a protocol. They depend on the guesses below. Have a statistician check them before you use them."),
    if (!is.null(main)) {
      cfg <- main$cfg
      s <- main$summary
      rec <- s$recommendations
      fail <- failure_summary(main$runs, cfg)
      tagList(
        if (!is.null(fail)) p(class = "note", fail),
        warned(cfg),
        part("In plain words", lapply(plain_words(s, cfg), p)),
        part("Methods text", p(class = "small", "A draft to edit for a protocol or a grant application."), lapply(methods_text(cfg, s, version), p)),
        if (s$n_runs > 0) part("Power", tests_table(s$tests, "Power"), p(class = "small", primary_method_note(cfg$design))),
        if (s$n_null > 0) part("Type I error", tests_table(s$tests, "Type I error")),
        if (!is.null(s$success)) part("P(success)", success_table(s$success)),
        if (!is.null(rec)) part("How good the recommendations are", recommendations_table(rec, !is.null(cfg$settings$power_goal)),
                                plot_image(function() outcome_plot(main$runs, cfg), "Box plots of the true outcome of each recommended package")),
        if (!is.null(s$trial_cost)) part("Trial cost", trial_cost_table(s$trial_cost))
      )
    },
    if (!is.null(compare)) part("Comparison of designs",
      if (!sim_same_guesses(lapply(compare$items, `[[`, "cfg"))) p(class = "note", text_unfair),
      compare_table(compare$summary, compare$items),
      p(class = "small", paste0(help_results$compare$help, " Every design ran ", min(compare$summary$runs), " times or more with seed ", compare$seed, ". The success margin is ", exact(margin), "."))),
    if (!is.null(what_if)) part("What if the guesses are wrong?", lapply(what_if_words(what_if$summary, what_if$items), p), what_if_table(what_if$summary, what_if$items),
      plot_image(function() what_if_plot(what_if$summary), "The change in power and in reaching the goal under each other guess", height = 200 + 45 * nrow(what_if$summary)),
      p(class = "small", paste0(help_results$what_if$help, " The design was: ", design_text(what_if$items[[1]]$cfg), " Each set of guesses ran ", min(what_if$summary$runs), " times or more with seed ", what_if$seed, "."))),
    part("Settings", p(class = "small", "The settings of each part of this report. The column What if has your guesses, before any change. Each number after \u00b1 in this report is a Monte Carlo standard error."),
         settings_table(sets)),
    part("References", tags$ul(lapply(page_references, tags$li)))
  )
  css <- paste(
    "body { font-family: system-ui, sans-serif; color: #212529; max-width: 60rem; margin: 2rem auto; padding: 0 1rem; line-height: 1.45; }",
    "h2 { margin-top: 2rem; font-size: 1.25rem; }",
    "table { border-collapse: collapse; margin: 0.5rem 0; } th, td { border-bottom: 1px solid #dee2e6; padding: 0.25rem 0.6rem; text-align: left; vertical-align: top; }",
    ".note { background: #fff3cd; border: 1px solid #ffe08a; padding: 0.6rem 1rem; } .small { font-size: 0.85em; color: #555; }",
    ".sim-too-high { color: #b02a37; font-weight: 600; } .sim-more { display: none; }"
  )
  paste0("<!doctype html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n<title>LAGO trial simulation report</title>\n<style>", css, "</style>\n</head>\n<body>\n",
         as.character(body), "\n</body>\n</html>\n")
}

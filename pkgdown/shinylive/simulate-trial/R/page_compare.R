# The two pages that run several settings side by side: "Compare designs" and
# "What if". Both use one runner, which gives every item the same number of
# runs. app.R sources this file, and the engine does not need it.

max_designs <- 6
notice_busy <- "Another simulation is running. Wait for it to finish, or press Stop on its tab first."
text_unfair <- "The saved designs do not share the same guesses, goal, bounds and costs, so the results differ for more reasons than the design. For a fair comparison, change only the Design section between them, and keep the delivery variation and the confounding the same."

change_mc <- function(x, se) {
  points <- function(v) formatC(100 * v, format = "f", digits = 1)
  ifelse(is.na(x), "", paste0(ifelse(x > 0, "+", ""), points(x), ifelse(is.na(se) | se == 0, "", paste0(" (\u00b1 ", points(se), ")"))))
}

# What a design is, in a few words, to tell the saved designs apart.
design_text <- function(cfg) {
  d <- cfg$design
  # one number when every stage has the same
  each <- function(x) paste(if (length(unique(x)) == 1) x[1] else x, collapse = ", ")
  paste0(
    d$stages, " stages. Centers per stage: ", each(d$centers), ". Patients per center: ", each(d$patients),
    ". Controls per stage: ", each(d$n_control), ".",
    if (!is.null(cfg$settings$power_goal)) paste0(" Power goal: ", exact(cfg$settings$power_goal), ".") else ""
  )
}

# keeps a value and its MC error on one line of a narrow column
no_break <- function(x) gsub("(\u00b1 ", "(\u00b1\u00a0", x, fixed = TRUE)

compare_table <- function(s, items) {
  patients <- vapply(items, function(it) sum(it$cfg$design$centers * it$cfg$design$patients), numeric(1))
  html_table(data.frame(
    htmltools::htmlEscape(s$name), vapply(items, function(it) design_text(it$cfg), ""), format(patients, big.mark = ",", trim = TRUE),
    no_break(pct_mc(s$power, s$power_mcse)), change_mc(s$power_change, s$power_change_mcse), no_break(pct_mc(s$fixed_power, s$fixed_power_mcse)),
    no_break(pct_mc(s$reach_goal, s$reach_goal_mcse)), no_break(pct_mc(s$success, s$success_mcse)), no_break(num_mc(s$trial_cost, s$trial_cost_mcse)),
    stringsAsFactors = FALSE
  ), c("Name", "Design", "Patients", "Power (LAGO)", "Change in power, in points", "Power (fixed design)", "Reaches goal", "P(success)", "Trial cost"))
}

what_if_table <- function(s, items) {
  html_table(data.frame(
    s$name, no_break(pct_mc(s$power, s$power_mcse)), change_mc(s$power_change, s$power_change_mcse),
    no_break(pct_mc(s$reach_goal, s$reach_goal_mcse)), change_mc(s$reach_goal_change, s$reach_goal_change_mcse),
    ifelse(vapply(items, function(it) it$reachable, logical(1)), "Yes", "No"), stringsAsFactors = FALSE
  ), c("If the truth is", "Power (LAGO)", "Change in power, in points", "Reaches goal", "Change, in points", "Can any package reach the goal?"))
}

# Which guess matters most: the largest change that is clear of the MC error.
what_if_words <- function(s, items) {
  if (nrow(s) < 2) return(NULL)
  if (min(s$runs) < 30) return("These are too few runs to say which guess matters most. Use 30 or more for each set of guesses.")
  # stricter than 2 MC standard errors, as it looks at several changes at once
  # (Bonferroni, at 5% for all the changes of one measure together)
  limit <- stats::qnorm(1 - 0.025 / (nrow(s) - 1))
  say <- function(key, what) {
    change <- s[[paste0(key, "_change")]]
    clear <- which(abs(change) > limit * s[[paste0(key, "_change_mcse")]] & abs(change) > 0)
    if (!length(clear)) return(paste0("No other guess changed ", what, " by more than chance could explain. Raise the runs to look more closely."))
    i <- clear[which.max(abs(change[clear]))]
    sprintf("The guess that moved %s the most is the one about the %s: with \"%s\" it is %s instead of %s.",
            what, items[[i]]$guess, s$name[i], pct(s[[key]][i]), pct(s[[key]][1]))
  }
  c(say("power", "the power"), say("reach_goal", "the chance of reaching the goal"))
}

# The change each other guess makes, with an interval of 2 MC standard errors
# to each side. One panel per measure, on one scale, as both are in points.
what_if_plot <- function(s) {
  s <- s[-1, , drop = FALSE]
  if (!nrow(s)) return(empty_plot("Choose at least one guess to change."))
  panels <- c(power = "Change in power", reach_goal = "Change in reaching the goal")
  value <- function(key, end = 0) {
    se <- s[[paste0(key, "_change_mcse")]]
    100 * (s[[paste0(key, "_change")]] + end * 2 * ifelse(is.na(se), 0, se))
  }
  limits <- range(0, unlist(lapply(names(panels), function(key) c(value(key, -1), value(key, 1)))))
  if (diff(limits) == 0) limits <- c(-1, 1)
  limits <- pmin(pmax(limits, -100), 100)
  y <- rev(seq_len(nrow(s)))
  old <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old))
  labels <- max(graphics::strwidth(s$name, units = "inches", cex = 0.9)) + 0.25
  # the first panel also holds the names, and both plots are equally wide
  panel <- max((graphics::par("din")[1] - labels - 0.3) / 2, 0.5)
  graphics::layout(matrix(1:2, 1), widths = c(labels + panel + 0.1, panel + 0.2))
  for (key in names(panels)) {
    first <- key == names(panels)[1]
    graphics::par(mai = c(0.95, if (first) labels else 0.1, 0.45, 0.1))
    graphics::plot(NA, xlim = limits, ylim = c(0.5, nrow(s) + 0.5), yaxt = "n", bty = "n", ylab = "", xlab = "Percentage points",
                   main = panels[[key]], cex.main = 1, col.axis = "#52514e", col.lab = "#52514e")
    graphics::abline(v = 0, col = "#898781")
    if (first) graphics::axis(2, at = y, labels = s$name, las = 1, tick = FALSE, cex.axis = 0.9)
    graphics::segments(value(key, -1), y, value(key, 1), y, col = "#084298", lwd = 2)
    graphics::points(value(key), y, pch = 19, col = "#084298", cex = 1.3)
  }
}

# ---------------------------------------------------------------------------
# The pages
# ---------------------------------------------------------------------------
batch_buttons <- function(id, run_label) {
  div(class = "d-flex gap-2 mb-2",
    actionButton(paste0(id, "_run"), run_label, class = "btn-primary"),
    actionButton(paste0(id, "_stop"), "Stop"))
}

compare_page <- function() {
  tagList(
    card(
      card_header("Compare designs"),
      p("Save a few designs, then run them together. Set up a design on the Simulate tab, give it a name here, and save it. Then change the design on the Simulate tab, and save it again under another name."),
      layout_columns(
        col_widths = c(6, 6),
        div(field(textInput("cmp_name", lbl("cmp_name"), "Design 1"), "cmp_name"),
            actionButton("cmp_save", "Save the current design", class = "btn-outline-primary mb-2")),
        field(numericInput("cmp_runs", lbl("cmp_runs"), 50, min = 2, step = 50), "cmp_runs")
      ),
      uiOutput("cmp_designs"),
      batch_buttons("cmp", "Run the comparison"),
      uiOutput("cmp_messages"),
      uiOutput("cmp_status")
    ),
    uiOutput("cmp_results")
  )
}

what_if_page <- function() {
  tagList(
    card(
      card_header("What if your guesses are wrong?"),
      p("This runs the design of the Simulate tab again with one guess changed at a time, up and down. It shows which guess the design depends on most, so you know which one to look into before the trial."),
      layout_columns(
        col_widths = c(6, 6),
        field(checkboxGroupInput("wi_guesses", lbl("wi_guesses"), what_if_guesses, unname(what_if_guesses)), "wi_guesses"),
        field(numericInput("wi_runs", lbl("wi_runs"), 50, min = 2, step = 50), "wi_runs"),
        field(numericInput("wi_effects", lbl("wi_effects"), 25, min = 1, max = 99, step = 5), "wi_effects"),
        field(numericInput("wi_icc", lbl("wi_icc"), 0.02, min = 0, max = 0.9, step = 0.01), "wi_icc"),
        field(numericInput("wi_control", lbl("wi_control"), 0.05, min = 0, step = 0.01), "wi_control"),
        conditionalPanel("input.outcome_type == 'continuous'",
          field(numericInput("wi_residual_sd", lbl("wi_residual_sd"), 25, min = 1, max = 99, step = 5), "wi_residual_sd"))
      ),
      batch_buttons("wi", "Run the what-ifs"),
      uiOutput("wi_messages"),
      uiOutput("wi_status")
    ),
    uiOutput("wi_results")
  )
}

what_if_guesses <- c("Effects of the components" = "effects", "ICC" = "icc", "Control rate or mean" = "control",
                     "Residual SD (continuous outcome only)" = "residual_sd")

# How far off each chosen guess is, for sim_what_if(), from the inputs.
read_what_if <- function(input) {
  chosen <- input$wi_guesses
  share <- function(id, label) read_number(input, id, label, min = 1, max = 99) / 100
  off <- list()
  if ("effects" %in% chosen) off$effects <- share("wi_effects", "How far off the effects are")
  if ("icc" %in% chosen) off$icc <- read_number(input, "wi_icc", "How far off the ICC is", above = 0, max = 0.95)
  if ("control" %in% chosen) off$control <- read_number(input, "wi_control", "How far off the control rate or mean is", above = 0)
  if ("residual_sd" %in% chosen && identical(input$outcome_type, "continuous")) {
    off$residual_sd <- share("wi_residual_sd", "How far off the residual SD is")
  }
  if (!length(off)) stop("Choose at least one guess to change.", call. = FALSE)
  off
}

read_batch_runs <- function(input, id) as.integer(read_number(input, id, "Runs", min = 2, max = 10000, whole = TRUE))

# ---------------------------------------------------------------------------
# The runner
# ---------------------------------------------------------------------------

# Runs items side by side, one replicate per tick. The item with the fewest
# runs goes next, so all items have the same number of runs, give or take one,
# whenever it stops. `cache` keeps the runs by their settings and seed, so
# running again with more runs, or with one more design, keeps what was done.
batch_runner <- function(cache, busy, margin) {
  rv <- reactiveValues(items = NULL, seed = NULL, want = 0L, done = 0L, running = FALSE, stopped = FALSE, notice = NULL, summary = NULL, secs = NA_real_)
  key_of <- function(item) config_key(item$cfg)
  # a cached item can have more runs than this batch asks for
  runs_of <- function(item) {
    r <- cache[[key_of(item)]]
    if (is.null(r)) NULL else r[seq_len(min(nrow(r), rv$want)), , drop = FALSE]
  }
  count <- function(item) {
    r <- cache[[key_of(item)]]
    if (is.null(r)) 0L else min(nrow(r), rv$want)
  }
  summarize <- function() {
    counts <- vapply(rv$items, count, numeric(1))
    rv$done <- as.integer(sum(counts))
    if (length(counts) && all(counts >= 2)) rv$summary <- sim_compare(rv$items, lapply(rv$items, runs_of), margin())
  }
  start <- function(items, want) {
    if (busy()) {
      rv$notice <- notice_busy
      return(invisible())
    }
    seed <- items[[1]]$cfg$run$seed
    items <- lapply(items, function(it) {
      it$cfg$run$seed <- seed
      it
    })
    rv$items <- items
    rv$seed <- seed
    rv$want <- want
    rv$summary <- NULL
    rv$notice <- NULL
    rv$stopped <- FALSE
    rv$secs <- NA_real_
    rv$running <- TRUE
    summarize()
  }
  stop_now <- function(notice = NULL) {
    rv$running <- FALSE
    rv$stopped <- TRUE
    rv$notice <- notice
    summarize()
  }
  step <- function() {
    counts <- vapply(rv$items, count, numeric(1))
    if (all(counts >= rv$want)) {
      rv$running <- FALSE
      summarize()
      return(FALSE)
    }
    i <- which.min(counts)
    cfg <- rv$items[[i]]$cfg
    t0 <- Sys.time()
    row <- sim_run(cfg$truth, cfg$design, cfg$settings, 1, seed = cfg$run$seed, from = counts[i] + 1L)
    secs <- as.numeric(Sys.time() - t0, units = "secs")
    rv$secs <- if (is.na(rv$secs)) secs else 0.9 * rv$secs + 0.1 * secs
    key <- key_of(rv$items[[i]])
    cache[[key]] <- rbind(cache[[key]], row)
    # two items with the same settings share their runs, so count them again
    rv$done <- as.integer(sum(vapply(rv$items, count, numeric(1))))
    if (nrow(cache[[key]]) %% 10 == 0 && i == length(rv$items)) summarize()
    TRUE
  }
  observe({
    if (!isTRUE(rv$running)) return()
    more <- isolate(tryCatch(step(), error = function(e) {
      stop_now(paste("The run stopped because of an error:", conditionMessage(e)))
      FALSE
    }))
    # the pause lets the page read Stop before the next run, as on the Simulate tab
    if (isTRUE(more)) invalidateLater(50)
  })
  list(rv = rv, start = start, stop = function() if (isTRUE(rv$running)) stop_now(), runs_of = runs_of, summarize = summarize)
}

progress_bar <- function(share) div(class = "sim-progress", div(style = sprintf("width: %.1f%%", 100 * share)))
time_left <- function(secs) paste("About", if (secs > 90) paste(round(secs / 60), "minutes") else paste(round(secs), "seconds"), "left.")

batch_status <- function(rv, what, stale) {
  if (is.null(rv$items)) return(NULL)
  total <- rv$want * length(rv$items)
  tagList(
    progress_bar(if (total) rv$done / total else 0),
    p(class = "sim-help mt-1", sprintf(
      "%s %d of %d runs, over %d %s. %s", if (rv$running) "Running:" else if (rv$stopped) "Stopped:" else "Done:",
      rv$done, total, length(rv$items), what,
      if (rv$running) time_left((total - rv$done) * if (is.na(rv$secs)) 2 else rv$secs) else ""
    )),
    if (stale) p(class = "sim-help sim-stale", "These results are for the settings before your last change. Run again to update them.")
  )
}

batch_failures <- function(batch) {
  lapply(batch$rv$items, function(it) {
    fail <- failure_summary(batch$runs_of(it), it$cfg)
    if (!is.null(fail)) div(class = "alert alert-warning", paste0(it$name, ": ", fail))
  })
}

compare_server <- function(input, output, session, current, current_values, margin, main) {
  cache <- new.env(parent = emptyenv())
  saved <- reactiveVal(list())
  busy <- function() isTRUE(main$running) || isTRUE(cmp$rv$running) || isTRUE(wi$rv$running)
  cmp <- batch_runner(cache, busy, margin)
  wi <- batch_runner(cache, busy, margin)

  # the notice goes away when the other simulation ends
  observe({
    if (busy()) return()
    isolate(for (b in list(cmp$rv, wi$rv, main)) if (identical(b$notice, notice_busy)) b$notice <- NULL)
  })

  # the runs of the Simulate tab count too, when they are of the same settings
  reuse_main <- function(items) {
    if (is.null(main$runs) || is.null(main$key)) return()
    part <- main$runs[!main$runs$null, , drop = FALSE]
    seed <- items[[1]]$cfg$run$seed
    for (it in items) {
      it$cfg$run$seed <- seed
      key <- config_key(it$cfg)
      have <- cache[[key]]
      if (identical(key, main$key) && nrow(part) > (if (is.null(have)) 0 else nrow(have))) cache[[key]] <- part
    }
  }

  # --- compare designs ---
  cmp_error <- reactiveVal(NULL)
  observeEvent(input$cmp_save, {
    cfg <- current()
    name <- trimws(input$cmp_name %||% "")
    names_ <- vapply(saved(), function(it) it$name, "")
    message <- if (length(cfg$errors)) "Fix the settings marked in red on the Simulate tab before saving this design."
      else if (!nzchar(name)) "Give the design a name."
      else if (nchar(name) > 40) "Use a name of at most 40 characters."
      else if (name %in% names_) "Another saved design has this name. Use a new name."
      else if (length(names_) >= max_designs) paste0("The page compares up to ", max_designs, " designs. Remove one first.")
    cmp_error(message)
    if (!is.null(message)) return()
    saved(c(saved(), list(list(name = name, cfg = cfg, values = current_values()))))
    taken <- c(names_, name)
    free <- setdiff(paste("Design", seq_len(max_designs + 1)), taken)
    updateTextInput(session, "cmp_name", value = free[1])
  })
  lapply(seq_len(max_designs), function(i) {
    observeEvent(input[[paste0("cmp_remove_", i)]], {
      if (i <= length(saved())) saved(saved()[-i])
      cmp_error(NULL)
    })
  })
  output$cmp_designs <- renderUI({
    items <- saved()
    if (!length(items)) return(p(class = "sim-help", "No design is saved yet."))
    tags$ul(class = "list-unstyled", lapply(seq_along(items), function(i) {
      tags$li(class = "mb-1", strong(paste0(items[[i]]$name, ":")), design_text(items[[i]]$cfg),
              actionButton(paste0("cmp_remove_", i), "Remove", class = "btn-sm btn-outline-secondary", `aria-label` = paste("Remove", items[[i]]$name)))
    }))
  })
  observeEvent(input$cmp_run, {
    cmp_error(NULL)
    if (length(saved()) < 2) return(cmp_error("Save at least 2 designs to compare."))
    want <- tryCatch(read_batch_runs(input, "cmp_runs"), error = function(e) e)
    if (inherits(want, "error")) return(cmp_error(conditionMessage(want)))
    reuse_main(saved())
    cmp$start(saved(), want)
  })
  observeEvent(input$cmp_stop, cmp$stop())
  output$cmp_messages <- renderUI(tagList(
    if (!is.null(cmp_error())) div(class = "alert alert-danger py-2", cmp_error()),
    if (!is.null(cmp$rv$notice)) div(class = "alert alert-info py-2", cmp$rv$notice),
    if (length(saved()) > 1 && !sim_same_guesses(lapply(saved(), `[[`, "cfg"))) {
      div(class = "alert alert-warning py-2", text_unfair)
    }
  ))
  same_designs <- function(a, b) {
    strip <- function(items) lapply(items, function(it) {
      it$cfg$run <- NULL
      it
    })
    identical(strip(a), strip(b))
  }
  output$cmp_status <- renderUI(batch_status(cmp$rv, "designs", stale = !same_designs(cmp$rv$items, saved())))
  output$cmp_results <- renderUI({
    s <- cmp$rv$summary
    if (is.null(s)) return(NULL)
    tagList(
      batch_failures(cmp),
      card(card_header(result_title("compare")), compare_table(s, cmp$rv$items),
           p(class = "sim-help", help_results$compare$help),
           p(class = "sim-help", paste0("Every design ran with seed ", cmp$rv$seed, ". These runs do not check the type I error. Use null runs on the Simulate tab for the design you choose.")))
    )
  })

  # --- what if ---
  wi_error <- reactiveVal(NULL)
  wi_skipped <- reactiveVal(character(0))
  wi_asked <- reactiveVal(NULL)
  # what the results depend on, to tell when they are old
  wi_now <- reactive(list(config_key(current()), tryCatch(read_what_if(input), error = function(e) NULL)))
  # a blood pressure is not on the scale of a rate, so its default differs
  observeEvent(input$outcome_type, {
    updateNumericInput(session, "wi_control", value = if (identical(input$outcome_type, "binary")) 0.05 else 0.5)
  })
  observeEvent(input$wi_run, {
    wi_error(NULL)
    cfg <- current()
    if (length(cfg$errors)) return(wi_error("Fix the settings marked in red on the Simulate tab before running."))
    asked <- tryCatch(list(off = read_what_if(input), want = read_batch_runs(input, "wi_runs")), error = function(e) e)
    if (inherits(asked, "error")) return(wi_error(conditionMessage(asked)))
    if (busy()) return(wi$start(list(), 0L))
    set <- sim_what_if(cfg, asked$off)
    set$items[[1]]$values <- current_values()
    wi_skipped(set$skipped)
    wi_asked(wi_now())
    reuse_main(set$items)
    wi$start(set$items, asked$want)
  })
  observeEvent(input$wi_stop, wi$stop())
  output$wi_messages <- renderUI(tagList(
    if (!is.null(wi_error())) div(class = "alert alert-danger py-2", wi_error()),
    if (!is.null(wi$rv$notice)) div(class = "alert alert-info py-2", wi$rv$notice),
    if (length(wi_skipped())) div(class = "alert alert-warning py-2", paste0("Left out, as these values are not possible: ", paste(wi_skipped(), collapse = ", "), "."))
  ))
  output$wi_status <- renderUI(batch_status(wi$rv, "sets of guesses", stale = !identical(wi_asked(), wi_now())))
  output$wi_results <- renderUI({
    s <- wi$rv$summary
    if (is.null(s)) return(NULL)
    items <- wi$rv$items
    tagList(
      batch_failures(wi),
      card(card_header("In plain words"), lapply(what_if_words(s, items), p)),
      card(card_header(result_title("what_if")), what_if_table(s, items),
           plotOutput("plot_what_if", height = 110 + 32 * nrow(s)),
           p(class = "sim-help", help_results$what_if$help))
    )
  })
  output$plot_what_if <- renderPlot({
    req(wi$rv$summary)
    what_if_plot(wi$rv$summary)
  })

  observeEvent(input$success_margin, {
    for (b in list(cmp, wi)) if (!is.null(b$rv$items) && !isTRUE(b$rv$running)) b$summarize()
  }, ignoreInit = TRUE)
  list(cmp = cmp, wi = wi, busy = busy)
}

# The page itself: every input and result has its explanation, and the server
# runs, adds runs and refuses to add runs to changed settings. testServer()
# runs the server without starting the app, so nothing listens on a port.

app_env <- function() {
  e <- new.env(parent = globalenv())
  sys.source(file.path(app_dir, "app.R"), envir = e, chdir = TRUE)
  e
}

test_that("every input and result has an explanation", {
  e <- app_env()
  ids <- c("preset", names(e$default_preset))
  keys <- unique(e$help_key(ids))
  expect_true(all(keys %in% names(e$help_inputs)), info = paste(setdiff(keys, names(e$help_inputs)), collapse = ", "))
  for (h in e$help_inputs) {
    expect_true(nzchar(h$label) && nzchar(h$help) && nzchar(h$more))
  }
  expect_true(all(e$test_keys %in% names(e$help_results)))
  for (h in e$help_results) expect_true(nzchar(h$label) && nzchar(h$help))
  # every example sets every input
  for (p in e$presets) expect_setequal(names(p), names(e$default_preset))
})

test_that("each example gives settings without errors", {
  e <- app_env()
  for (name in names(e$presets)) {
    cfg <- e$build_config(e$presets[[name]])
    expect_equal(cfg$errors, character(0), info = name)
  }
})

test_that("bad settings give a message, not a crash", {
  e <- app_env()
  bad <- e$presets[[1]]
  bad$centers <- "4, x"
  expect_match(e$build_config(bad)$errors, "numbers separated by commas")
  bad <- e$presets[[1]]
  bad$stage1_groups <- "1, 0\n0, 4, 1"
  expect_match(e$build_config(bad)$errors, "amount")
  bad <- e$presets[[1]]
  bad$comp_effect_1 <- -1
  expect_match(e$build_config(bad)$errors, "odds ratio")
})

test_that("the server runs, adds runs, and refuses to add runs to changed settings", {
  e <- app_env()
  values <- e$presets[[1]]
  values$n_runs <- 2
  values$n_null <- 1
  shiny::testServer(e$server, {
    do.call(session$setInputs, values)
    session$elapse(600)
    expect_match(output$truth_card$html, "Best package")
    session$setInputs(run = 1)
    for (i in 1:30) {
      session$elapse(20)
      if (!rv$running) break
    }
    expect_equal(nrow(rv$runs), 3)
    expect_equal(rv$summary$n_runs, 2)
    expect_match(output$results$html, "In plain words")
    session$setInputs(add = 1)
    for (i in 1:30) {
      session$elapse(20)
      if (!rv$running) break
    }
    expect_equal(nrow(rv$runs), 6)
    session$setInputs(icc = 0.1)
    session$setInputs(add = 2)
    expect_match(rv$notice, "settings have changed")
    expect_equal(nrow(rv$runs), 6)
  })
})

run_until_idle <- function(session, rv, ticks = 60) {
  for (i in seq_len(ticks)) {
    session$elapse(60)
    if (!rv$running) break
  }
}

test_that("Stop summarizes the runs so far, and the plots use the same runs", {
  e <- app_env()
  values <- e$presets[[1]]
  values$n_runs <- 30
  values$n_null <- 0
  shiny::testServer(e$server, {
    do.call(session$setInputs, values)
    session$setInputs(run = 1)
    for (i in 1:4) session$elapse(60)
    session$setInputs(stop = 1)
    expect_false(rv$running)
    expect_true(rv$stopped)
    expect_gt(nrow(rv$runs), 0)
    expect_lt(nrow(rv$runs), 30)
    expect_equal(rv$summary$n_runs, nrow(rv$runs))
    expect_identical(rv$summary_runs, rv$runs)
    expect_match(output$status$html, "Stopped:")
    expect_match(output$results$html, "In plain words")
  })
})

test_that("an error inside a run stops the run with a message instead of ending the session", {
  e <- app_env()
  values <- e$presets[[1]]
  values$n_runs <- 3
  values$n_null <- 0
  shiny::testServer(e$server, {
    do.call(session$setInputs, values)
    session$setInputs(run = 1)
    # break the design behind the page's back, as an engine bug would
    cfg <- rv$cfg
    cfg$design$stage1$n_centers <- c(-1, 3, 1)
    rv$cfg <- cfg
    run_until_idle(session, rv)
    expect_false(rv$running)
    expect_match(rv$notice, "The run stopped because of an error")
  })
})

test_that("blank or out-of-range numbers give a message that names the field", {
  e <- app_env()
  base <- e$presets[[2]]
  cases <- list(
    list(id = "seed", value = NA, msg = "seed needs a number"),
    list(id = "seed", value = 3e9, msg = "seed must be at most"),
    list(id = "n_runs", value = NA, msg = "Runs needs a number"),
    list(id = "n_null", value = NA, msg = "Null runs needs a number"),
    list(id = "comp_delivery_sd_1", value = NA, msg = "delivery variation of coaching needs a number"),
    list(id = "confounding", value = 1.5, msg = "at most 0.9"),
    list(id = "char_sd", value = 0, msg = "SD must be above 0"),
    list(id = "char_sd", value = NA, msg = "SD needs a number"),
    list(id = "success_margin", value = NA, msg = "success margin needs a number"),
    list(id = "control_outcome", value = NA, msg = "control rate needs a number"),
    list(id = "outcome_goal", value = NA, msg = "outcome goal needs a number"),
    list(id = "icc", value = NA, msg = "ICC needs a number"),
    list(id = "stages", value = 2.7, msg = "whole number"),
    list(id = "centers", value = "10.5, 20", msg = "whole numbers"),
    list(id = "stage1_groups", value = "1, 2.5, 1.5\n2, 1, 3.5", msg = "whole numbers")
  )
  for (case in cases) {
    v <- base
    v[[case$id]] <- case$value
    err <- e$build_config(v)$errors
    expect_true(length(err) > 0 && grepl(case$msg, err[1], fixed = TRUE), info = paste(case$id, err))
  }
  v <- base
  v$use_power_goal <- TRUE
  v$power_goal <- NA
  expect_match(e$build_config(v)$errors, "power goal needs a number")
  # a blank target value is allowed: it means the average center
  v <- base
  v$target_z <- NA
  expect_length(e$build_config(v)$errors, 0)
})

test_that("saved settings load back to exactly the same settings", {
  e <- app_env()
  values <- e$presets[[1]]
  shiny::testServer(e$server, {
    do.call(session$setInputs, values)
    before <- e$config_key(e$build_config(input))
    path <- output$save_settings
    saved <- jsonlite::read_json(path, simplifyVector = TRUE)
    expect_equal(saved$comp_effect_1, 1.349859)
    # change a value, then load the file back
    session$setInputs(comp_effect_1 = 2)
    rv$notice <- "an old notice"
    session$setInputs(load_settings = list(datapath = path, name = "s.json"))
    session$flushReact()
    # loading clears an old notice, and a good file gives no new one
    expect_null(rv$notice)
  })
  # testServer does not apply update*Input calls to `input`, so the round trip
  # of the file itself is checked here: every saved value is the one given
  saved_values <- jsonlite::read_json(e$write_settings_json(values), simplifyVector = TRUE)
  for (id in names(values)) {
    if (!is.na(values[[id]][1])) expect_equal(saved_values[[id]], values[[id]], info = id)
  }
  expect_identical(e$config_key(e$build_config(saved_values)), e$config_key(e$build_config(values)))
})

test_that("a new success margin re-summarizes the runs, without new runs", {
  e <- app_env()
  values <- e$presets[[1]]
  values$n_runs <- 3
  values$n_null <- 0
  shiny::testServer(e$server, {
    do.call(session$setInputs, values)
    session$setInputs(run = 1)
    run_until_idle(session, rv)
    expect_true(any(rv$summary$success$chosen & rv$summary$success$margin == 0))
    session$setInputs(success_margin = 0.04)
    expect_true(any(rv$summary$success$chosen & abs(rv$summary$success$margin - 0.04) < 1e-12))
    expect_equal(nrow(rv$runs), 3)
  })
})

test_that("the text of the page has no spelling errors", {
  testthat::skip_if_not_installed("hunspell")
  # every string of the page's R files with two words or more, or one word
  # with a capital letter (the labels), less the CSS, the HTML head, the CSS classes and the
  # format codes, checked against US English and the words in the WORDLIST
  # beside these tests
  files <- c(file.path(app_dir, "app.R"), list.files(file.path(app_dir, "R"), pattern = "[.]R$", full.names = TRUE))
  words <- readLines(file.path(app_dir, "..", "simulate-trial-tests", "WORDLIST"))
  bad <- character(0)
  checked <- character(0)
  for (f in files) {
    data <- utils::getParseData(parse(f, keep.source = TRUE))
    strings <- data$id[data$token == "STR_CONST"]
    text <- vapply(utils::getParseText(data, strings), function(x) eval(parse(text = x)), "")
    text <- text[!grepl("[{}]|<meta", text) & (grepl("[A-Za-z]+ [A-Za-z]+", text) | grepl("^[A-Z][a-z]+", text))]
    text <- gsub("%[-+#0]?[0-9.]*[sdfgeix]", " ", text)
    text <- gsub("(^|\\s)(btn|mb|mt|ms|me|py|px|gap|d|alert|table|sim)(-[a-z0-9]+)+(?=\\s|$)", " ", text, perl = TRUE)
    checked <- c(checked, text)
    found <- unlist(hunspell::hunspell(text, dict = hunspell::dictionary("en_US", add_words = words)))
    if (length(found)) bad <- c(bad, paste0(basename(f), ": ", found))
  }
  expect_identical(unique(bad), character(0))
  # the check sees the labels, the text of the stage diagram and the
  # hyphenated words of the sentences
  expect_true(all(c("Shrunk", "Glossary", "every intervention center gets the recommended package") %in% checked))
  expect_true(any(grepl("cluster-robust", checked, fixed = TRUE)))
  # "Centre" is in the WORDLIST only for the title of a paper
  expect_length(grep("[Cc]entre", checked), 1)
})

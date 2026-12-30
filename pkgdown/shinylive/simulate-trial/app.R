# EXPERIMENTAL: simulate a LAGO trial before it starts.
#
# A Shiny app that runs in the browser with shinylive (Shiny on webR), like the
# Cost designer in ../visualize-cost. It is not part of the LAGOtrials package:
# the simulation code lives in R/ next to this file, and calls only the
# exported lago_optimization(). The page is not linked from the site.
#
# LAGOtrials is not on repo.r-wasm.org, so in the browser it is installed at
# run time from the site's WebAssembly repository, under a variable name, so
# shinylive's dependency scan does not try to bundle it at export time. Run
# natively with shiny::runApp("pkgdown/shinylive/simulate-trial", host = "127.0.0.1").

pkg <- "LAGOtrials"
if (identical(R.version$os, "emscripten")) {
  webr::install(pkg, repos = c(
    "https://correspondmerchant.github.io/LAGO-R-Package/webr-repo",
    "https://repo.r-wasm.org"
  ))
}
library(pkg, character.only = TRUE)
library(shiny)
library(bslib)

options(shiny.autoload.r = FALSE)
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f, local = environment())

max_components <- 3

# ---------------------------------------------------------------------------
# Examples
# ---------------------------------------------------------------------------
presets <- list(
  "Power goal paper, scenario 1a" = list(
    outcome_type = "binary", control_outcome = 0.525, n_components = "2", cost_type = "cubic",
    comp_name_1 = "x1", comp_effect_1 = 1.349859, comp_lower_1 = 0, comp_upper_1 = 2, comp_cost_1 = "10, 10, -1.19, 2",
    comp_stage1_1 = 1, comp_delivery_sd_1 = 0,
    comp_name_2 = "x2", comp_effect_2 = 1.161834, comp_lower_2 = 0, comp_upper_2 = 8, comp_cost_2 = "0, 2, -0.2, 0.1",
    comp_stage1_2 = 4, comp_delivery_sd_2 = 0,
    comp_name_3 = "x3", comp_effect_3 = 1, comp_lower_3 = 0, comp_upper_3 = 1, comp_cost_3 = "0, 1", comp_stage1_3 = 0, comp_delivery_sd_3 = 0,
    use_characteristic = FALSE, char_mean = 0, char_sd = 1, char_effect = 1,
    icc = 0, trend = 1, residual_sd = 1,
    stages = 2, centers = "4, 4", patients = "40, 40", control_fraction = "0.25, 0.5",
    stage1_mode = "groups", stage1_groups = "1, 0, 1\n0, 4, 1\n1, 4, 1", confounding = 0, adjust_period = FALSE, fixed_comparator = "repeat_stage1",
    outcome_goal = 0.7, use_power_goal = FALSE, power_goal = 0.8, power_goal_approach = "unconditional", target_z = NA,
    n_runs = 100, n_null = 200, seed = 1, success_margin = 0
  ),
  "Two components, linear costs, an ICC" = list(
    outcome_type = "binary", control_outcome = 0.5, n_components = "2", cost_type = "linear",
    comp_name_1 = "coaching", comp_effect_1 = 1.2, comp_lower_1 = 0, comp_upper_1 = 2, comp_cost_1 = "1",
    comp_stage1_1 = 1, comp_delivery_sd_1 = 0.2,
    comp_name_2 = "launch", comp_effect_2 = 1.5, comp_lower_2 = 0, comp_upper_2 = 5, comp_cost_2 = "8",
    comp_stage1_2 = 2.5, comp_delivery_sd_2 = 0.5,
    comp_name_3 = "x3", comp_effect_3 = 1, comp_lower_3 = 0, comp_upper_3 = 1, comp_cost_3 = "1", comp_stage1_3 = 0, comp_delivery_sd_3 = 0,
    use_characteristic = TRUE, char_mean = 0, char_sd = 1, char_effect = 0.75,
    icc = 0.02, trend = 1, residual_sd = 1,
    stages = 2, centers = "10, 20", patients = "50, 200", control_fraction = "0.5",
    stage1_mode = "groups", stage1_groups = "1, 2.5, 3\n2, 1, 2", confounding = 0, adjust_period = TRUE, fixed_comparator = "same_split",
    outcome_goal = 0.85, use_power_goal = FALSE, power_goal = 0.8, power_goal_approach = "unconditional", target_z = NA,
    n_runs = 100, n_null = 200, seed = 1, success_margin = 0
  ),
  "Continuous outcome (a fall in blood pressure)" = list(
    outcome_type = "continuous", control_outcome = 0, n_components = "2", cost_type = "linear",
    comp_name_1 = "visits", comp_effect_1 = 1.7, comp_lower_1 = 0, comp_upper_1 = 4, comp_cost_1 = "1",
    comp_stage1_1 = 2, comp_delivery_sd_1 = 0.3,
    comp_name_2 = "monitoring", comp_effect_2 = 0.7, comp_lower_2 = 0, comp_upper_2 = 3, comp_cost_2 = "0.5",
    comp_stage1_2 = 1.5, comp_delivery_sd_2 = 0.3,
    comp_name_3 = "x3", comp_effect_3 = 0, comp_lower_3 = 0, comp_upper_3 = 1, comp_cost_3 = "1", comp_stage1_3 = 0, comp_delivery_sd_3 = 0,
    use_characteristic = FALSE, char_mean = 0, char_sd = 1, char_effect = 0,
    icc = 0.05, trend = 0, residual_sd = 8,
    stages = 2, centers = "6, 12", patients = "50, 100", control_fraction = "0.5",
    stage1_mode = "groups", stage1_groups = "2, 1.5, 1\n3, 0.5, 1\n1, 2.5, 1", confounding = 0, adjust_period = TRUE, fixed_comparator = "same_split",
    outcome_goal = 5, use_power_goal = FALSE, power_goal = 0.8, power_goal_approach = "unconditional", target_z = NA,
    n_runs = 100, n_null = 200, seed = 1, success_margin = 0
  )
)
default_preset <- presets[[1]]

input_kinds <- list(
  select = c("n_components"),
  radio = c("outcome_type", "cost_type", "stage1_mode", "power_goal_approach", "fixed_comparator"),
  check = c("use_characteristic", "use_power_goal", "adjust_period"),
  text = c("centers", "patients", "control_fraction", paste0("comp_name_", 1:3), paste0("comp_cost_", 1:3)),
  area = c("stage1_groups")
)

# ---------------------------------------------------------------------------
# UI helpers: every input carries its help line and a longer note
# ---------------------------------------------------------------------------
help_key <- function(id) sub("_[0-9]+$", "", id)

more_link <- function(id) {
  h <- help_inputs[[help_key(id)]]
  popover(tags$a(href = "#", class = "sim-more", onclick = "return false;", `aria-label` = paste("More about", h$label), "more"),
          h$more, title = h$label)
}

field <- function(control, id, show_help = TRUE) {
  h <- help_inputs[[help_key(id)]]
  div(class = "sim-field", control,
      if (show_help) div(class = "sim-help", h$help, " ", more_link(id)) else div(class = "sim-help", more_link(id)))
}

lbl <- function(id) help_inputs[[help_key(id)]]$label
p0 <- default_preset

component_card <- function(i) {
  show_help <- i == 1
  card(
    class = "sim-component",
    card_header(paste("Component", i)),
    layout_columns(
      col_widths = c(6, 6),
      field(textInput(paste0("comp_name_", i), lbl("comp_name"), p0[[paste0("comp_name_", i)]]), paste0("comp_name_", i), show_help),
      field(numericInput(paste0("comp_effect_", i), lbl("comp_effect"), p0[[paste0("comp_effect_", i)]], step = 0.05), paste0("comp_effect_", i), show_help),
      field(numericInput(paste0("comp_lower_", i), lbl("comp_lower"), p0[[paste0("comp_lower_", i)]]), paste0("comp_lower_", i), show_help),
      field(numericInput(paste0("comp_upper_", i), lbl("comp_upper"), p0[[paste0("comp_upper_", i)]]), paste0("comp_upper_", i), show_help),
      field(textInput(paste0("comp_cost_", i), lbl("comp_cost"), p0[[paste0("comp_cost_", i)]]), paste0("comp_cost_", i), show_help),
      field(numericInput(paste0("comp_delivery_sd_", i), lbl("comp_delivery_sd"), p0[[paste0("comp_delivery_sd_", i)]], min = 0, step = 0.1),
            paste0("comp_delivery_sd_", i), show_help),
      conditionalPanel("input.stage1_mode == 'one'",
        field(numericInput(paste0("comp_stage1_", i), lbl("comp_stage1"), p0[[paste0("comp_stage1_", i)]]), paste0("comp_stage1_", i), show_help))
    )
  )
}

result_title <- function(key) {
  h <- help_results[[key]]
  tagList(h$label, " ", popover(tags$a(href = "#", class = "sim-more", onclick = "return false;", `aria-label` = paste("About", h$label), "?"),
                                h$help, title = h$label))
}

sidebar_inputs <- accordion(
  open = c("Truth"),
  accordion_panel(
    "Truth",
    p(class = "sim-help", "Your guesses about the world: how the outcome depends on the components and on the centers."),
    field(radioButtons("outcome_type", lbl("outcome_type"), c("Binary" = "binary", "Continuous" = "continuous"), p0$outcome_type, inline = TRUE), "outcome_type"),
    field(numericInput("control_outcome", lbl("control_outcome"), p0$control_outcome, step = 0.01), "control_outcome"),
    field(selectInput("n_components", lbl("n_components"), as.character(1:max_components), p0$n_components), "n_components"),
    field(radioButtons("cost_type", lbl("cost_type"), c("Linear" = "linear", "Cubic" = "cubic"), p0$cost_type, inline = TRUE), "cost_type"),
    p(class = "sim-help", "Each component below has its own effect, bounds, cost and delivery. The first one shows what each field means."),
    lapply(seq_len(max_components), function(i) {
      if (i == 1) component_card(1) else conditionalPanel(sprintf("Number(input.n_components) >= %d", i), component_card(i))
    }),
    field(checkboxInput("use_characteristic", lbl("use_characteristic"), p0$use_characteristic), "use_characteristic"),
    conditionalPanel("input.use_characteristic",
      field(numericInput("char_mean", lbl("char_mean"), p0$char_mean), "char_mean"),
      field(numericInput("char_sd", lbl("char_sd"), p0$char_sd, min = 0), "char_sd"),
      field(numericInput("char_effect", lbl("char_effect"), p0$char_effect, step = 0.05), "char_effect")
    ),
    field(numericInput("icc", lbl("icc"), p0$icc, min = 0, max = 0.99, step = 0.01), "icc"),
    field(numericInput("trend", lbl("trend"), p0$trend, step = 0.05), "trend"),
    conditionalPanel("input.outcome_type == 'continuous'",
      field(numericInput("residual_sd", lbl("residual_sd"), p0$residual_sd, min = 0), "residual_sd"))
  ),
  accordion_panel(
    "Design",
    p(class = "sim-help", "The trial you plan: its stages, centers and patients, and how it starts."),
    field(numericInput("stages", lbl("stages"), p0$stages, min = 2, max = 4, step = 1), "stages"),
    field(textInput("centers", lbl("centers"), p0$centers), "centers"),
    field(textInput("patients", lbl("patients"), p0$patients), "patients"),
    field(textInput("control_fraction", lbl("control_fraction"), p0$control_fraction), "control_fraction"),
    field(radioButtons("stage1_mode", lbl("stage1_mode"), c("One package" = "one", "Groups" = "groups"), p0$stage1_mode, inline = TRUE), "stage1_mode"),
    conditionalPanel("input.stage1_mode == 'groups'",
      field(textAreaInput("stage1_groups", lbl("stage1_groups"), p0$stage1_groups, rows = 4), "stage1_groups")),
    field(numericInput("confounding", lbl("confounding"), p0$confounding, min = 0, max = 0.9, step = 0.1), "confounding"),
    field(checkboxInput("adjust_period", lbl("adjust_period"), p0$adjust_period), "adjust_period"),
    field(radioButtons("fixed_comparator", lbl("fixed_comparator"),
                       c("Same control fraction as LAGO" = "same_split", "Stage 1 repeated" = "repeat_stage1"),
                       p0$fixed_comparator), "fixed_comparator")
  ),
  accordion_panel(
    "Goals",
    p(class = "sim-help", "What the trial optimizes: the goal the recommended package should reach."),
    field(numericInput("outcome_goal", lbl("outcome_goal"), p0$outcome_goal, step = 0.01), "outcome_goal"),
    field(checkboxInput("use_power_goal", lbl("use_power_goal"), p0$use_power_goal), "use_power_goal"),
    conditionalPanel("input.use_power_goal",
      field(numericInput("power_goal", lbl("power_goal"), p0$power_goal, min = 0.5, max = 0.99, step = 0.05), "power_goal"),
      field(radioButtons("power_goal_approach", lbl("power_goal_approach"), c("Unconditional" = "unconditional", "Conditional" = "conditional"),
                         p0$power_goal_approach, inline = TRUE), "power_goal_approach")),
    conditionalPanel("input.use_characteristic",
      field(numericInput("target_z", lbl("target_z"), if (is.na(p0$target_z)) "" else p0$target_z), "target_z"))
  ),
  accordion_panel(
    "Run",
    field(numericInput("n_runs", lbl("n_runs"), p0$n_runs, min = 1, step = 50), "n_runs"),
    field(numericInput("n_null", lbl("n_null"), p0$n_null, min = 0, step = 50), "n_null"),
    field(numericInput("seed", lbl("seed"), p0$seed, step = 1), "seed"),
    field(numericInput("success_margin", lbl("success_margin"), p0$success_margin, min = 0, step = 0.01), "success_margin")
  )
)

ui <- page_navbar(
  title = "LAGO trial simulator (experimental)",
  window_title = "LAGO trial simulator (experimental)",
  fillable = FALSE,
  theme = bs_theme(version = 5),
  header = tags$head(
    tags$meta(name = "robots", content = "noindex"),
    tags$style(HTML("
      .sim-help { font-size: 0.85em; color: #555; margin-top: -0.4rem; margin-bottom: 0.6rem; }
      .sim-more { font-size: 0.85em; }
      .sim-banner { background: #fff3cd; border: 1px solid #ffe08a; padding: 0.6rem 1rem; border-radius: 0.4rem; margin-bottom: 1rem; }
      .sim-progress { height: 0.8rem; background: #e9ecef; border-radius: 0.4rem; overflow: hidden; }
      .sim-progress > div { height: 100%; background: #0d6efd; }
      .sim-too-high { color: #b02a37; font-weight: 600; }
      .sim-stale { color: #b02a37; }
      .sim-component .card-header { font-weight: 600; }
      table.sim-table td, table.sim-table th { padding: 0.2rem 0.5rem; }
      .sim-stages { display: flex; flex-wrap: wrap; align-items: center; gap: 0.5rem; }
      .sim-stage { border: 1px solid #9ec5fe; background: #f1f6ff; border-radius: 0.4rem; padding: 0.5rem 0.75rem; max-width: 16rem; font-size: 0.9em; }
      .sim-arrow { text-align: center; color: #084298; max-width: 7rem; }
      .sim-arrow > span { display: inline-block; font-size: 1.4em; }
      .sim-arrow .sim-help { margin-top: 0; }
      @media (max-width: 576px) {
        .navbar-brand { font-size: 1rem; white-space: normal; max-width: calc(100% - 6rem); }
        .sim-stages { flex-direction: column; align-items: flex-start; }
        .sim-arrow { display: flex; align-items: center; gap: 0.5rem; max-width: none; padding-left: 1rem; }
        .sim-arrow > span { transform: rotate(90deg); }
      }
    "))
  ),
  nav_panel(
    "Simulate",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 420,
        selectInput("preset", lbl("preset"), names(presets)),
        div(class = "sim-help", help_inputs$preset$help, " ", more_link("preset")),
        actionButton("apply_preset", "Fill in this example", class = "btn-sm btn-outline-primary mb-2"),
        sidebar_inputs,
        div(class = "d-flex gap-2 mt-2",
          actionButton("run", "Run", class = "btn-primary"),
          actionButton("add", "Add runs"),
          actionButton("stop", "Stop")
        ),
        div(class = "sim-help mt-1", "Run starts over. Add runs adds the numbers of runs above to the results so far, with the same settings. Stop keeps what has run."),
        div(class = "d-flex flex-wrap gap-2 mt-2",
          downloadButton("save_report", "Download report", class = "btn-sm"),
          downloadButton("save_settings", "Save settings", class = "btn-sm"),
          downloadButton("save_runs", "Download runs (CSV)", class = "btn-sm")
        ),
        div(class = "sim-help mt-1", "The report is one HTML file with a draft methods text, your settings and the results so far, including those of Compare designs and What if. Open it in a browser or a word processor."),
        fileInput("load_settings", "Load settings", accept = ".json")
      ),
      div(class = "sim-banner",
        strong("Experimental. "),
        "This page is a test version. Its results are not validated for a protocol, and the page may change or go away."
      ),
      accordion(
        id = "intro", open = TRUE,
        accordion_panel("What this page does", lapply(help_intro, p))
      ),
      uiOutput("messages"),
      card(card_header(result_title("truth_card")), uiOutput("truth_card")),
      uiOutput("status"),
      uiOutput("results")
    )
  ),
  nav_panel("Compare designs", compare_page()),
  nav_panel("What if", what_if_page()),
  nav_panel("How one simulated trial works",
    card(
      card_header("The stages of your design"),
      uiOutput("stage_diagram")
    ),
    card(
      card_header("One simulated trial, step by step"),
      tags$ol(lapply(help_how, tags$li)),
      p("The page repeats this for each run, and summarizes the runs. Each result has the MC standard error that says how precise it is.")
    )
  ),
  nav_panel("Glossary",
    card(tags$dl(unlist(lapply(names(help_glossary), function(term) list(tags$dt(term), tags$dd(help_glossary[[term]]))), recursive = FALSE)))
  ),
  nav_panel("About",
    card(
      p("The method is described in:"),
      tags$ul(
        lapply(page_references, tags$li)
      ),
      p("The center-level and cluster-robust tests, the marginal targets and the checks were chosen with two statistical reviews of this page's plan, and its code was reviewed twice more."),
      p("Validation against Scenario 1a of the power goal paper, the first example, with 2000 runs (MC standard errors in brackets; the paper's 2000 runs have about \u00b1 1.0). The paper's test is the naive two-arm test, which the package reports. With the paper's comparator (stage 1 repeated), its power is 73.0% (\u00b1 1.0) for the LAGO design against the paper's 68.8%, and 61.5% (\u00b1 1.1) for the fixed design against the paper's 59.2%. The page's primary center-level test has less power in this small design: 43.6% for LAGO and 29.1% for the fixed design. With the fixed design that keeps LAGO's control fraction, the naive test's power is about the same as LAGO's (71.9% against 73.0%), so in this example most of LAGO's gain over the paper's comparator comes from splitting stage 2 evenly between the arms."),
      p("Validation against Simulation 3 of the continuous outcome paper, with 2000 runs (MC standard errors in brackets). The paper does not say how stage 2 splits its 8 centers, so the check runs 2 control centers, as in stage 1, and 4. With no effect, the naive test of the components finds an effect in 3.4% (\u00b1 0.4) and 4.8% (\u00b1 0.5) of LAGO trials, against the paper's 4.7%, and the model-based intervals cover the effects in 94% to 95% of trials, against the paper's 94%. Its power is 97.0% (\u00b1 0.4) and 98.9% (\u00b1 0.2), against the paper's 99%. The first split is a little lower on both, which may come from the split of stage 2 or from the check giving each stage-1 group 2 centers where the paper draws each center's group at random. The page's primary center-level test keeps its level in both (2.1% and 2.9%, against 2.5%)."),
      p(tags$a(href = "../index.html", "The LAGOtrials package"))
    )
  )
)

# ---------------------------------------------------------------------------
# Reading the inputs into a simulation
# ---------------------------------------------------------------------------
parse_numbers <- function(text, what) {
  parts <- trimws(strsplit(as.character(text), ",")[[1]])
  parts <- parts[nzchar(parts)]
  x <- suppressWarnings(as.numeric(parts))
  if (!length(x) || any(!is.finite(x))) stop(what, " must be numbers separated by commas.", call. = FALSE)
  x
}

per_stage <- function(x, stages, what) {
  if (length(x) == 1) return(rep(x, stages))
  if (length(x) != stages) stop(what, " needs one number, or one number per stage (", stages, ").", call. = FALSE)
  x
}

# One numeric input, checked: a plain message names the field when it is
# blank or out of range, rather than an R error from deep in the engine.
# `above` and `below` are strict bounds, `min` and `max` inclusive ones.
read_number <- function(input, id, label, min = -Inf, max = Inf, above = NULL, below = NULL,
                        whole = FALSE, blank_ok = FALSE) {
  v <- input[[id]]
  if (is.null(v) || length(v) != 1 || (!is.numeric(v) && !is.logical(v)) || is.na(v)) {
    if (blank_ok) return(NA_real_)
    stop(label, " needs a number.", call. = FALSE)
  }
  v <- as.numeric(v)
  if (!is.finite(v)) stop(label, " needs a finite number.", call. = FALSE)
  if (v < min) stop(label, " must be at least ", min, ".", call. = FALSE)
  if (v > max) stop(label, " must be at most ", max, ".", call. = FALSE)
  if (!is.null(above) && !(v > above)) stop(label, " must be above ", above, ".", call. = FALSE)
  if (!is.null(below) && !(v < below)) stop(label, " must be below ", below, ".", call. = FALSE)
  if (whole && abs(v - round(v)) > 1e-9) stop(label, " must be a whole number.", call. = FALSE)
  v
}

whole_numbers <- function(x, what, min) {
  if (any(abs(x - round(x)) > 1e-9)) stop(what, " must be whole numbers.", call. = FALSE)
  if (any(x < min)) stop(what, " must be at least ", min, ".", call. = FALSE)
  if (any(x > 1e6)) stop(what, " must be at most 1,000,000.", call. = FALSE)
  as.integer(round(x))
}

# Names a component cannot have: columns of the simulated data and results,
# variables of the fits, and names lago_optimization() refuses. Most of them
# would fail, and some would give wrong results without a message.
taken_names <- c("center", "period", "group", "proportion", "center_sample_size", "y", "events", "non_events", "n", "n_centers",
                 "cost", "CI_lower_bound", "CI_upper_bound", "shrunk", "error", "characteristic", paste0("period", 2:4))

build_config <- function(input) {
  tryCatch({
    if (is.null(input$outcome_type) || is.null(input$n_components)) stop("The page is still loading.", call. = FALSE)
    binary <- input$outcome_type == "binary"
    p <- as.integer(input$n_components)
    ids <- seq_len(p)
    names_ <- vapply(ids, function(i) trimws(input[[paste0("comp_name_", i)]] %||% ""), character(1))
    if (any(!grepl("^[A-Za-z][A-Za-z0-9_]*$", names_))) stop("Each component name must start with a letter, and use only letters, numbers and underscores.", call. = FALSE)
    if (anyDuplicated(names_)) stop("Each component needs its own name.", call. = FALSE)
    # make.names() changes the words R reserves, such as if and TRUE
    taken <- names_[names_ %in% taken_names | names_ != make.names(names_)]
    if (length(taken)) stop("The name ", taken[1], " is taken by the analysis. Use another name for the component.", call. = FALSE)
    comp_label <- function(what, i) paste0(what, " of ", names_[i])
    raw_effects <- vapply(ids, function(i) {
      read_number(input, paste0("comp_effect_", i), comp_label(if (binary) "The odds ratio" else "The effect", i),
                  above = if (binary) 0 else NULL)
    }, numeric(1))
    effects <- stats::setNames(if (binary) log(raw_effects) else raw_effects, names_)
    control <- read_number(input, "control_outcome", "The control rate",
                           above = if (binary) 0 else NULL, below = if (binary) 1 else NULL)
    characteristic <- NULL
    if (isTRUE(input$use_characteristic)) {
      char_effect <- read_number(input, "char_effect", "The characteristic's effect", above = if (binary) 0 else NULL)
      characteristic <- list(
        name = "characteristic",
        mean = read_number(input, "char_mean", "The characteristic's mean"),
        sd = read_number(input, "char_sd", "The characteristic's SD", above = 0),
        effect = if (binary) log(char_effect) else char_effect
      )
    }
    stages <- read_number(input, "stages", "Stages", min = 2, max = 4, whole = TRUE)
    trend_in <- read_number(input, "trend", "The change per stage", above = if (binary) 0 else NULL)
    trend <- if (binary) log(trend_in) else trend_in
    period_effects <- if (abs(trend) > 1e-12) trend * (seq_len(stages) - 1) else NULL
    icc <- read_number(input, "icc", "The ICC", min = 0, max = 0.95)
    residual_sd <- if (binary) NULL else read_number(input, "residual_sd", "The residual SD", above = 0)
    truth <- sim_truth(
      input$outcome_type, control, effects,
      characteristic = characteristic, icc = icc, period_effects = period_effects,
      residual_sd = residual_sd
    )
    centers <- whole_numbers(per_stage(parse_numbers(input$centers, "Centers per stage"), stages, "Centers per stage"), "Centers per stage", 2)
    patients <- whole_numbers(per_stage(parse_numbers(input$patients, "Patients per center"), stages, "Patients per center"), "Patients per center", 2)
    fraction <- per_stage(parse_numbers(input$control_fraction, "The control fraction"), stages, "The control fraction")
    if (any(fraction < 0 | fraction >= 1)) stop("The control fraction must be at least 0 and below 1.", call. = FALSE)
    if (identical(input$stage1_mode, "one")) {
      stage1 <- stats::setNames(vapply(ids, function(i) {
        read_number(input, paste0("comp_stage1_", i), comp_label("The stage-1 amount", i), min = 0)
      }, numeric(1)), names_)
    } else {
      lines <- trimws(strsplit(input$stage1_groups %||% "", "\n")[[1]])
      lines <- lines[nzchar(lines)]
      if (!length(lines)) stop("Give at least one stage-1 group.", call. = FALSE)
      rows <- lapply(lines, parse_numbers, what = "Each stage-1 group")
      if (any(lengths(rows) != p + 1)) stop("Each stage-1 group needs ", p, " amount(s) and then a number of centers.", call. = FALSE)
      stage1 <- as.data.frame(do.call(rbind, rows))
      names(stage1) <- c(names_, "n_centers")
      if (any(as.matrix(stage1[names_]) < 0)) stop("The amounts of the stage-1 groups must be at least 0.", call. = FALSE)
      stage1$n_centers <- whole_numbers(stage1$n_centers, "The numbers of centers of the stage-1 groups", 0)
    }
    sd <- vapply(ids, function(i) read_number(input, paste0("comp_delivery_sd_", i), comp_label("The delivery variation", i), min = 0), numeric(1))
    confounding <- read_number(input, "confounding", "Confounding by indication", min = 0, max = 0.9)
    design <- sim_design(stages, centers, patients, fraction, stage1, delivery_sd = sd, confounding = confounding,
                         adjust_period = isTRUE(input$adjust_period),
                         fixed_comparator = if (identical(input$fixed_comparator, "repeat_stage1")) "repeat_stage1" else "same_split")
    lower <- vapply(ids, function(i) read_number(input, paste0("comp_lower_", i), comp_label("The lower bound", i), min = 0), numeric(1))
    upper <- vapply(ids, function(i) read_number(input, paste0("comp_upper_", i), comp_label("The upper bound", i)), numeric(1))
    costs <- lapply(ids, function(i) {
      v <- parse_numbers(input[[paste0("comp_cost_", i)]], paste("The cost of", names_[i]))
      if (identical(input$cost_type, "linear")) {
        if (length(v) != 1) stop("With linear costs, give one cost per unit for each component.", call. = FALSE)
        c(0, v)
      } else {
        if (length(v) > 4) stop("A cubic cost has at most 4 coefficients: c0, c1, c2, c3.", call. = FALSE)
        v
      }
    })
    goal <- read_number(input, "outcome_goal", "The outcome goal")
    power_goal <- if (isTRUE(input$use_power_goal)) read_number(input, "power_goal", "The power goal", above = 0, below = 1) else NULL
    target <- if (isTRUE(input$use_characteristic)) read_number(input, "target_z", "The target characteristic value", blank_ok = TRUE) else NA
    settings <- sim_settings(
      lower, upper, costs, goal,
      power_goal = power_goal,
      # without a power goal the approach changes nothing, so it is left out
      power_goal_approach = if (is.null(power_goal)) "unconditional" else input$power_goal_approach %||% "unconditional",
      target_z = if (is.na(target)) NULL else target
    )
    runs <- list(
      n_runs = as.integer(read_number(input, "n_runs", "Runs", min = 1, max = 10000, whole = TRUE)),
      n_null = as.integer(read_number(input, "n_null", "Null runs", min = 0, max = 10000, whole = TRUE)),
      seed = as.integer(read_number(input, "seed", "The seed", min = 0, max = .Machine$integer.max, whole = TRUE)),
      margin = read_number(input, "success_margin", "The success margin", min = 0)
    )
    check <- sim_check(truth, design, settings)
    list(truth = truth, design = design, settings = settings, run = runs, errors = check$errors, warnings = check$warnings)
  }, error = function(e) list(errors = conditionMessage(e), warnings = character(0)))
}

# The settings as a JSON file. digits = NA keeps every digit, so loading the
# file gives exactly the same settings. A blank number is saved as null.
write_settings_json <- function(values, file = tempfile(fileext = ".json")) {
  jsonlite::write_json(values, file, auto_unbox = TRUE, pretty = TRUE, digits = NA)
  file
}

# the settings that change the results, to tell when they have changed
config_key <- function(cfg) {
  if (length(cfg$errors)) return(NULL)
  paste(deparse(list(cfg$truth, cfg$design, cfg$settings, cfg$run$seed)), collapse = "")
}

# ---------------------------------------------------------------------------
# Formatting
# ---------------------------------------------------------------------------
pct <- function(x, digits = 1) ifelse(is.na(x), "", paste0(formatC(100 * x, format = "f", digits = digits), "%"))
# A value with its MC standard error. An error of 0 (a share of 0% or 100%,
# or a quantile all of whose bootstrap draws tie) is left out, as it does
# not mean the value is exact.
pct_mc <- function(x, se) ifelse(is.na(x), "", ifelse(is.na(se) | se == 0, pct(x), paste0(pct(x), " (\u00b1 ", formatC(100 * se, format = "f", digits = 1), ")")))
num <- function(x, digits = 3) ifelse(is.na(x), "", trimws(formatC(x, format = "fg", digits = digits)))

# A number the user gave, shown as they gave it, not rounded.
exact <- function(x) format(x, digits = 10, scientific = FALSE, trim = TRUE)

html_table <- function(df, header) {
  # on a narrow screen the table scrolls, not the page
  div(style = "overflow-x: auto;", tags$table(class = "table table-sm sim-table",
    tags$thead(tags$tr(lapply(header, tags$th))),
    tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(lapply(df[i, , drop = TRUE], function(v) tags$td(HTML(as.character(v)))))))
  ))
}

test_keys <- c("Center-level test (primary)" = "test_primary", "Cluster-robust test of the components" = "test_cr2",
               "Naive two-arm test (package)" = "test_naive", "Naive test of the components" = "test_wald")

tests_table <- function(tests, measure) {
  part <- tests[tests$measure == measure, , drop = FALSE]
  rows <- lapply(unique(part$what), function(w) {
    get <- function(d) part[part$what == w & part$design == d, , drop = FALSE]
    l <- get("LAGO"); f <- get("Fixed"); d <- get("LAGO minus fixed")
    flag <- function(r) if (isTRUE(r$too_high)) paste0("<span class='sim-too-high'>", pct_mc(r$estimate, r$mcse), " too high</span>") else pct_mc(r$estimate, r$mcse)
    title <- as.character(result_title(test_keys[[w]]))
    c(title, flag(l), flag(f), if (measure == "Power") pct_mc(d$estimate, d$mcse) else pct(l$level))
  })
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  html_table(df, c("Test", "LAGO", "Fixed design", if (measure == "Power") "LAGO minus fixed" else "Should be near"))
}

plain_words <- function(s, cfg) {
  t <- s$tests
  get <- function(measure, what, design) t[t$measure == measure & t$what == what & t$design == design, , drop = FALSE]
  out <- character(0)
  if (s$n_runs > 0) {
    l <- get("Power", "Center-level test (primary)", "LAGO")
    f <- get("Power", "Center-level test (primary)", "Fixed")
    out <- c(out, sprintf(
      "The primary test found that the package works in %s of %d simulated LAGO trials%s, against %s for the fixed design.",
      pct(l$estimate), s$n_runs,
      if (is.na(l$mcse) || l$mcse == 0) "" else sprintf(" (give or take %s points)", formatC(100 * l$mcse, format = "f", digits = 1)), pct(f$estimate)
    ))
    rec <- s$recommendations
    fin <- rec[rec$recommendation == "Final package (LAGO)", ]
    out <- c(out, sprintf(
      "The final recommended package really reached the goal of %s in %s of the trials. Its true outcome was %s on average%s.",
      exact(cfg$settings$outcome_goal), pct(fin$reach_goal), num(fin$outcome_mean, 4),
      if (is.na(fin$outcome_low) || is.na(fin$outcome_high)) "" else sprintf(", and between %s and %s in the middle 95%% of trials", num(fin$outcome_low, 4), num(fin$outcome_high, 4))
    ))
    sc <- s$success[s$success$chosen, , drop = FALSE]
    out <- c(out, sprintf(
      "Both together, P(success) with a margin of %s, happened in %s of LAGO trials and %s of fixed design trials.",
      exact(sc$margin[1]), pct(sc$estimate[sc$design == "LAGO"]), pct(sc$estimate[sc$design == "Fixed"])
    ))
  }
  if (s$n_null > 0) {
    high <- t[t$measure == "Type I error" & t$too_high, , drop = FALSE]
    out <- c(out, if (nrow(high)) {
      paste0("In the null runs, these tests found effects that are not there more often than chance would explain, ",
             "so they are likely not valid for this design (add null runs to be sure): ",
             paste(unique(high$what), collapse = ", "), ".")
    } else {
      paste0("In the ", s$n_null, " null runs, no test found effects that are not there more often than chance would explain. ",
             if (s$n_null < 500) "With fewer than 500 null runs this check finds only large excesses, so add null runs to check more closely." else "")
    })
  }
  if (s$n_runs + s$n_null < 200) out <- c(out, "These results come from few runs. Add runs to make them more precise.")
  out
}

primary_method_note <- function(design) {
  name <- c(pooled = "the usual t test", hc2 = "the robust (HC2) t test")
  lago <- sim_primary_method(design$n_control / design$centers, design$patients)
  fixed <- sim_primary_method(sim_fixed_fractions(design), design$patients)
  if (lago == fixed) return(paste0("The center-level test of this design is ", name[[lago]], " for both designs."))
  paste0("The center-level test of this design is ", name[[lago]], " for LAGO and ", name[[fixed]], " for the fixed design.")
}

# A diagram of the stages of the design the inputs describe: one box per
# stage with its centers and what they get, the recommendation between the
# stages, and the final analysis. The fixed design's stages are listed below.
stage_diagram <- function(cfg) {
  if (length(cfg$errors)) return(p(class = "sim-help", "Fix the settings on the Simulate tab to see the stages of your design."))
  d <- cfg$design
  comps <- cfg$truth$components
  cells <- d$stage1[d$stage1$n_centers > 0, , drop = FALSE]
  package <- function(x) paste0("(", paste(vapply(x, exact, ""), collapse = ", "), ")")
  groups <- paste(vapply(seq_len(nrow(cells)), function(i) {
    paste0(cells$n_centers[i], if (cells$n_centers[i] == 1) " center gets " else " centers get ", package(unlist(cells[i, comps])))
  }, ""), collapse = "; ")
  box <- function(title, ...) div(class = "sim-stage", strong(title), lapply(list(...), function(x) div(x)))
  arrow <- function(text) div(class = "sim-arrow", span(`aria-hidden` = "true", HTML("&rarr;")), div(class = "sim-help", text))
  centers <- function(k, control) {
    sprintf("%d centers of %d patients: %d control, %d intervention", d$centers[k], d$patients[k], control, d$centers[k] - control)
  }
  lago <- list()
  for (k in seq_len(d$stages)) {
    if (k > 1) lago <- c(lago, list(arrow(if (k == 2) "recommend from stage 1" else paste("recommend from stages 1 to", k - 1))))
    lago <- c(lago, list(box(paste("Stage", k), centers(k, d$n_control[k]),
      if (k == 1) groups else "every intervention center gets the recommended package")))
  }
  lago <- c(lago, list(arrow("all stages"), box("Final analysis", "the tests on the data of all stages", "the final recommended package")))
  fixed <- lapply(seq_len(d$stages)[-1], function(k) {
    tags$li(sprintf("Stage %d: %s, the stage-1 packages again.", k, centers(k, sim_fixed_controls(d, k))))
  })
  tagList(
    div(class = "sim-stages", role = "list", `aria-label` = "The stages of the LAGO trial", lapply(lago, function(x) tagAppendAttributes(x, role = "listitem"))),
    if (length(fixed)) div(class = "mt-2", p(class = "mb-1", "The fixed design has the same stage 1, then:"), tags$ul(fixed))
  )
}

num_mc <- function(x, se, digits = 3) ifelse(is.na(x), "", ifelse(is.na(se) | se == 0, num(x, digits), paste0(num(x, digits), " (\u00b1 ", num(se, 2), ")")))

success_table <- function(success) {
  margins <- unique(success$margin)
  rows <- lapply(margins, function(m) {
    part <- success[abs(success$margin - m) < 1e-12, , drop = FALSE]
    get <- function(d) part[part$design == d, , drop = FALSE]
    label <- paste0("Within ", exact(m), " of the goal", if (isTRUE(part$chosen[1])) " (your margin)" else "")
    if (m == 0) label <- paste0("Reaches the goal", if (isTRUE(part$chosen[1])) " (your margin)" else "")
    c(label, pct_mc(get("LAGO")$estimate, get("LAGO")$mcse), pct_mc(get("Fixed")$estimate, get("Fixed")$mcse),
      pct_mc(get("LAGO minus fixed")$estimate, get("LAGO minus fixed")$mcse))
  })
  html_table(as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE), c("Final package", "LAGO", "Fixed design", "LAGO minus fixed"))
}

# The recommendations. The power goal has a column only when there is one.
recommendations_table <- function(rec, power_goal) {
  ends <- ifelse(is.na(rec$outcome_low) | is.na(rec$outcome_high), "",
                 paste0(num_mc(rec$outcome_low, rec$outcome_low_mcse, 4), " to ", num_mc(rec$outcome_high, rec$outcome_high_mcse, 4)))
  columns <- list(
    "Package" = rec$recommendation, "True outcome" = num_mc(rec$outcome_mean, rec$outcome_mean_mcse, 4), "Middle 95%" = ends,
    "Reaches goal" = pct_mc(rec$reach_goal, rec$reach_goal_mcse), "Extra cost" = num_mc(rec$extra_cost, rec$extra_cost_mcse),
    "Shrunk" = pct_mc(rec$shrunk, rec$shrunk_mcse),
    "Power goal out of reach" = if (power_goal) pct_mc(rec$power_goal_unreachable, rec$power_goal_unreachable_mcse),
    "Failed" = pct_mc(rec$failed, rec$failed_mcse)
  )
  columns <- columns[!vapply(columns, is.null, logical(1))]
  html_table(as.data.frame(columns, stringsAsFactors = FALSE), names(columns))
}

trial_cost_table <- function(cost) {
  html_table(data.frame(c("LAGO", "Fixed design", "LAGO minus fixed"), num_mc(cost$estimate, cost$mcse), stringsAsFactors = FALSE),
             c("Design", "Mean trial cost"))
}

# A warning when many recommendations failed: the trial then kept the
# package it had, so the results describe a trial that did not adapt.
failure_summary <- function(runs, cfg) {
  if (is.null(runs)) return(NULL)
  part <- runs[!runs$null, , drop = FALSE]
  if (!nrow(part)) return(NULL)
  cols <- c(paste0("error", seq_len(cfg$design$stages - 1) + 1), "lago_final_error")
  codes <- unlist(lapply(cols, function(cc) part[[cc]]))
  failed <- !is.na(codes)
  if (mean(failed) <= 0.05) return(NULL)
  top <- names(sort(table(codes[failed]), decreasing = TRUE))[1]
  sprintf(paste(
    "%s of the recommendations failed (most often with the error %s). A failed recommendation keeps the",
    "package the trial had, so these results describe a trial that often did not adapt. See the Failed column",
    "and the package warnings, and check the settings."
  ), pct(mean(failed)), top)
}

# What a plot shows when every recommendation it would draw failed.
empty_plot <- function(text = "No recommendation to show: they all failed.") {
  graphics::plot.new()
  graphics::text(0.5, 0.5, text)
}

outcome_plot <- function(runs, cfg) {
  truth <- cfg$truth
  comps <- truth$components
  part <- runs[!runs$null, , drop = FALSE]
  z <- sim_target_z(truth, cfg$settings)
  series <- list()
  for (k in seq_len(cfg$design$stages - 1) + 1) series[[paste("Stage", k)]] <- paste0("rec", k, "_")
  series[["Final (LAGO)"]] <- "lago_final_"
  series[["Final (fixed)"]] <- "fixed_final_"
  values <- lapply(series, function(prefix) {
    x <- as.matrix(part[, paste0(prefix, comps), drop = FALSE])
    ok <- stats::complete.cases(x)
    sim_true_outcome(truth, x[ok, , drop = FALSE], z)
  })
  if (!any(is.finite(unlist(values)))) return(empty_plot())
  goal <- cfg$settings$outcome_goal
  # the axis covers the goal, which can be above every package, and leaves
  # room below the boxes for the legend
  range_y <- range(unlist(values), goal, finite = TRUE)
  graphics::boxplot(values, ylab = "True outcome at the target center", main = "The true outcome of each recommended package",
                    ylim = range_y - c(0.15 * diff(range_y), 0), col = "#cfe2ff", border = "#084298", outline = TRUE)
  graphics::abline(h = goal, col = "#b02a37", lty = 2, lwd = 2)
  graphics::legend("bottomright", "Outcome goal", col = "#b02a37", lty = 2, lwd = 2, bty = "n")
}

package_plot <- function(runs, cfg, oracle) {
  comps <- cfg$truth$components
  part <- runs[!runs$null, , drop = FALSE]
  x <- as.matrix(part[, paste0("lago_final_", comps), drop = FALSE])
  if (!any(is.finite(x))) return(empty_plot())
  if (length(comps) == 1) {
    bars <- graphics::hist(x[, 1], plot = FALSE)
    graphics::plot(bars, xlim = range(bars$breaks, if (oracle$reachable) oracle$x), main = "The final recommended packages",
                   xlab = comps[1], col = "#cfe2ff", border = "#084298")
    if (oracle$reachable) graphics::abline(v = oracle$x[1], col = "#b02a37", lwd = 2)
    return(invisible())
  }
  # a stage-1 package can be outside the bounds, so the axes cover both
  cells <- as.matrix(cfg$design$stage1[cfg$design$stage1$n_centers > 0, comps[1:2], drop = FALSE])
  limits <- function(q) range(cfg$settings$lower[q], cfg$settings$upper[q], cells[, q])
  graphics::plot(x[, 1], x[, 2], xlab = comps[1], ylab = comps[2],
                 main = paste0("The final recommended packages", if (length(comps) > 2) " (first 2 components)"),
                 xlim = limits(1), ylim = limits(2),
                 pch = 19, col = grDevices::adjustcolor("#084298", 0.4))
  graphics::points(cells[, 1], cells[, 2], pch = 15, col = "#198754", cex = 1.4)
  leg <- "Stage-1 package"
  if (oracle$reachable) {
    graphics::points(oracle$x[1], oracle$x[2], pch = 4, col = "#b02a37", cex = 2, lwd = 3)
    leg <- c(leg, "Best package (oracle)")
  }
  graphics::legend("topright", c("Final package of a run", leg), pch = c(19, 15, if (oracle$reachable) 4),
                   col = c("#084298", "#198754", if (oracle$reachable) "#b02a37"), bty = "n")
}

# ---------------------------------------------------------------------------
# Server
# ---------------------------------------------------------------------------
notice_fix <- "Fix the settings marked in red before running."
notice_changed <- "The settings have changed since these results. Press Run to start over with the new settings."

server <- function(input, output, session) {
  rv <- reactiveValues(cfg = NULL, key = NULL, runs = NULL, running = FALSE, stopped = FALSE, next_alt = 1L, next_null = 1L,
                       want_alt = 0L, want_null = 0L, summary = NULL, summary_runs = NULL, secs_alt = NA_real_,
                       secs_null = NA_real_, notice = NULL, values = NULL)
  all_ids <- names(default_preset)
  current_values <- function() lapply(stats::setNames(all_ids, all_ids), function(id) input[[id]])

  apply_values <- function(values) {
    rv$notice <- NULL
    for (id in names(values)) {
      v <- values[[id]]
      if (id %in% input_kinds$select) updateSelectInput(session, id, selected = v)
      else if (id %in% input_kinds$radio) updateRadioButtons(session, id, selected = v)
      else if (id %in% input_kinds$check) updateCheckboxInput(session, id, value = isTRUE(v))
      else if (id %in% input_kinds$text) updateTextInput(session, id, value = v)
      else if (id %in% input_kinds$area) updateTextAreaInput(session, id, value = v)
      # a blank number is saved as null; "" clears the field
      else updateNumericInput(session, id, value = if (is.null(v) || length(v) != 1 || is.na(v)) "" else v)
    }
  }
  observeEvent(input$apply_preset, apply_values(presets[[input$preset]]))

  current <- reactive(build_config(input))
  current_d <- debounce(current, 500)
  current_key <- reactive(config_key(current()))

  # a notice about the settings goes away once it no longer holds
  observe({
    fixed <- !length(current()$errors)
    same <- identical(current_key(), rv$key)
    isolate(if ((fixed && identical(rv$notice, notice_fix)) || (same && identical(rv$notice, notice_changed))) rv$notice <- NULL)
  })

  output$messages <- renderUI({
    cfg <- current_d()
    tagList(
      lapply(cfg$errors, function(m) div(class = "alert alert-danger py-2", m)),
      lapply(cfg$warnings, function(m) div(class = "alert alert-warning py-2", m)),
      if (!is.null(rv$notice)) div(class = "alert alert-info py-2", rv$notice)
    )
  })

  output$stage_diagram <- renderUI(stage_diagram(current_d()))

  output$truth_card <- renderUI({
    cfg <- current_d()
    if (length(cfg$errors)) return(p(class = "sim-help", "Fix the settings above to see what they imply."))
    card <- sim_truth_card(cfg$truth, cfg$design, cfg$settings)
    o <- card$outcomes
    binary <- cfg$truth$outcome_type == "binary"
    df <- data.frame(o$item, num(o$marginal, 4), num(o$conditional, 4), num(o$cost), stringsAsFactors = FALSE)
    tagList(
      html_table(df, c("Package", "True outcome (averaged over centers)", "At a typical center", "Cost")),
      p(class = "sim-help", sprintf(
        "Goal: %s. %s ICC: %s on the outcome scale%s.",
        exact(card$goal),
        if (card$oracle$reachable) paste0("The best package (oracle) is ", paste(paste(names(card$oracle$x), num(card$oracle$x)), collapse = ", "), ".")
        else paste0("No package within the bounds reaches the goal. The best reachable outcome is ", num(card$oracle$max_outcome, 4), "."),
        num(card$icc_outcome), if (binary) paste0(", ", num(card$icc_latent), " on the latent scale") else ""
      )),
      if (binary && cfg$truth$sigma_b > 0) p(class = "sim-help", "Averaged over centers, the odds ratio of one unit of each component is ",
        paste(paste(names(card$marginal_odds_ratios), num(card$marginal_odds_ratios)), collapse = ", "),
        ", a little closer to 1 than the effects you gave, which hold at a typical center.")
    )
  })

  # the success margin only changes the summary, so it is read when
  # summarizing, and a change re-summarizes the runs so far
  current_margin <- function() {
    m <- input$success_margin
    if (is.numeric(m) && length(m) == 1 && is.finite(m) && m >= 0) m else 0
  }
  summarize_now <- function() {
    cfg <- rv$cfg
    if (is.null(cfg) || is.null(rv$runs) || !nrow(rv$runs)) return()
    rv$summary <- sim_summarize(rv$runs, cfg$truth, cfg$design, cfg$settings, current_margin())
    rv$summary_runs <- rv$runs
  }
  observeEvent(input$success_margin, if (!isTRUE(rv$running)) summarize_now(), ignoreInit = TRUE)
  batches <- compare_server(input, output, session, current, current_values, current_margin, main = rv)

  start <- function(fresh) {
    cfg <- build_config(input)
    if (length(cfg$errors)) {
      rv$notice <- notice_fix
      return()
    }
    if (batches$cmp$rv$running || batches$wi$rv$running) {
      rv$notice <- notice_busy
      return()
    }
    key <- config_key(cfg)
    if (!fresh && !is.null(rv$key) && !identical(key, rv$key)) {
      rv$notice <- notice_changed
      return()
    }
    rv$notice <- NULL
    rv$stopped <- FALSE
    if (fresh || is.null(rv$key)) {
      rv$cfg <- cfg
      rv$values <- current_values()
      rv$key <- key
      rv$runs <- NULL
      rv$summary <- NULL
      rv$summary_runs <- NULL
      rv$next_alt <- 1L
      rv$next_null <- 1L
      rv$want_alt <- 0L
      rv$want_null <- 0L
    }
    rv$want_alt <- rv$want_alt + cfg$run$n_runs
    rv$want_null <- rv$want_null + cfg$run$n_null
    rv$running <- TRUE
  }
  observeEvent(input$run, start(TRUE))
  observeEvent(input$add, start(FALSE))
  observeEvent(input$stop, {
    if (!isTRUE(rv$running)) return()
    rv$running <- FALSE
    rv$stopped <- TRUE
    summarize_now()
  })

  # One replicate. It returns TRUE while there is more to run.
  step <- function() {
    cfg <- rv$cfg
    left_alt <- rv$want_alt - rv$next_alt + 1L
    left_null <- rv$want_null - rv$next_null + 1L
    if (left_alt <= 0 && left_null <= 0) {
      rv$running <- FALSE
      summarize_now()
      return(FALSE)
    }
    # interleave the runs and the null runs, so a stopped run has both
    null <- left_alt <= 0 || (left_null > 0 && (rv$next_null - 1) / max(rv$want_null, 1) < (rv$next_alt - 1) / max(rv$want_alt, 1))
    t0 <- Sys.time()
    if (null) {
      row <- sim_run(cfg$truth, cfg$design, cfg$settings, 1, seed = cfg$run$seed, null = TRUE, from = rv$next_null)
      rv$next_null <- rv$next_null + 1L
      secs <- as.numeric(Sys.time() - t0, units = "secs")
      rv$secs_null <- if (is.na(rv$secs_null)) secs else 0.8 * rv$secs_null + 0.2 * secs
    } else {
      row <- sim_run(cfg$truth, cfg$design, cfg$settings, 1, seed = cfg$run$seed, null = FALSE, from = rv$next_alt)
      rv$next_alt <- rv$next_alt + 1L
      secs <- as.numeric(Sys.time() - t0, units = "secs")
      rv$secs_alt <- if (is.na(rv$secs_alt)) secs else 0.8 * rv$secs_alt + 0.2 * secs
    }
    rv$runs <- rbind(rv$runs, row)
    if (nrow(rv$runs) %% 20 == 0) summarize_now()
    TRUE
  }

  # One replicate per tick. The next tick is scheduled only after the work
  # is done, so the browser's messages (Stop, typing) are read in between: in
  # webR a timer that is already due runs at once, without reading them.
  observe({
    if (!isTRUE(rv$running)) return()
    more <- isolate(tryCatch(step(), error = function(e) {
      rv$running <- FALSE
      rv$stopped <- TRUE
      rv$notice <- paste("The run stopped because of an error:", conditionMessage(e))
      tryCatch(summarize_now(), error = function(e2) NULL)
      FALSE
    }))
    if (isTRUE(more)) invalidateLater(50)
  })

  output$status <- renderUI({
    if (is.null(rv$cfg)) return(p(class = "sim-help", "Press Run to simulate. The defaults take a few minutes in the browser."))
    done_alt <- rv$next_alt - 1L
    done_null <- rv$next_null - 1L
    total <- rv$want_alt + rv$want_null
    share <- if (total) (done_alt + done_null) / total else 0
    left <- max(rv$want_alt - done_alt, 0) * ifelse(is.na(rv$secs_alt), 2, rv$secs_alt) +
      max(rv$want_null - done_null, 0) * ifelse(is.na(rv$secs_null), 1, rv$secs_null)
    tagList(
      progress_bar(share),
      p(class = "sim-help mt-1", sprintf(
        "%s %d of %d runs and %d of %d null runs. %s",
        if (rv$running) "Running:" else if (rv$stopped) "Stopped:" else "Done:", done_alt, rv$want_alt, done_null, rv$want_null,
        if (rv$running) time_left(left) else ""
      )),
      if (!identical(current_key(), rv$key)) p(class = "sim-help sim-stale", "These results are for the settings before your last change. Press Run to update them.")
    )
  })

  output$results <- renderUI({
    s <- rv$summary
    if (is.null(s)) return(NULL)
    cfg <- rv$cfg
    rec <- s$recommendations
    fail <- failure_summary(rv$summary_runs, cfg)
    tagList(
      if (!is.null(fail)) div(class = "alert alert-warning", fail),
      card(card_header("In plain words"), lapply(plain_words(s, cfg), p)),
      if (s$n_runs > 0) card(card_header(result_title("power")), tests_table(s$tests, "Power"),
        p(class = "sim-help", primary_method_note(cfg$design)),
        lapply(c("lago_minus_fixed", "mcse"), function(k) p(class = "sim-help", strong(paste0(help_results[[k]]$label, ": ")), help_results[[k]]$help))),
      if (s$n_null > 0) card(card_header(result_title("type1")), tests_table(s$tests, "Type I error")),
      if (!is.null(s$success)) card(card_header(result_title("success")), success_table(s$success),
        p(class = "sim-help", help_results$success_margins$help)),
      if (!is.null(rec)) card(card_header(result_title("recommendations")), recommendations_table(rec, !is.null(cfg$settings$power_goal)),
        lapply(c("middle_95", "extra_cost", "shrunk", if (!is.null(cfg$settings$power_goal)) "power_goal_unreachable", "failed"),
               function(k) p(class = "sim-help", strong(paste0(help_results[[k]]$label, ": ")), help_results[[k]]$help)),
        layout_columns(col_widths = c(6, 6), plotOutput("plot_outcome", height = 320), plotOutput("plot_packages", height = 320))),
      if (!is.null(s$effects)) card(card_header(result_title("effects")), html_table(
        data.frame(s$effects$component, num(s$effects$true_effect), num(s$effects$target), num_mc(s$effects$bias, s$effects$bias_mcse),
                   num(s$effects$empirical_sd), num(s$effects$mean_model_se), num(s$effects$mean_cr2_se),
                   pct_mc(s$effects$coverage_model, s$effects$coverage_model_mcse), pct_mc(s$effects$coverage_cr2, s$effects$coverage_cr2_mcse),
                   stringsAsFactors = FALSE),
        c("Component", "True effect", "Target (approx.)", "Bias", "Spread (SD)", "Model SE", "Cluster-robust SE", "Coverage (model)", "Coverage (robust)")),
        p(class = "sim-help", "Effects are on the link scale: log odds ratios for a binary outcome. The target is the value a fit that ignores the centers' random effects tends to, by the approximation of Zeger, Liang and Albert (1988), which can be a few percent off with a large ICC, so a small bias can come from the approximation.")),
      if (!is.null(s$trial_cost)) card(card_header(result_title("trial_cost")), trial_cost_table(s$trial_cost),
        p(class = "sim-help", help_results$trial_cost$help)),
      if (nrow(s$warnings)) card(card_header(result_title("warnings")), html_table(s$warnings, c("Warning", "Runs")))
    )
  })

  # the plots describe the same runs as the tables beside them
  output$plot_outcome <- renderPlot({
    req(rv$summary_runs, rv$summary$n_runs > 0)
    outcome_plot(rv$summary_runs, rv$cfg)
  })
  output$plot_packages <- renderPlot({
    req(rv$summary_runs, rv$summary$n_runs > 0)
    package_plot(rv$summary_runs, rv$cfg, rv$summary$oracle)
  })

  output$save_runs <- downloadHandler(
    filename = function() "lago-simulation-runs.csv",
    content = function(file) {
      runs <- if (is.null(rv$runs)) data.frame(note = "No runs yet. Press Run first.") else rv$runs
      utils::write.csv(runs, file, row.names = FALSE)
    }
  )
  output$save_report <- downloadHandler(
    filename = function() "lago-simulation-report.html",
    content = function(file) {
      batch <- function(b) if (!is.null(b$rv$summary)) list(summary = b$rv$summary, items = b$rv$items, seed = b$rv$seed)
      main <- if (!is.null(rv$summary)) list(cfg = rv$cfg, summary = rv$summary, runs = rv$summary_runs, values = rv$values)
      compare <- batch(batches$cmp)
      what_if <- batch(batches$wi)
      text <- if (is.null(main) && is.null(compare) && is.null(what_if)) {
        "<!doctype html>\n<html lang=\"en\"><head><meta charset=\"utf-8\"><title>No results yet</title></head><body><p>No results yet. Press Run first.</p></body></html>"
      } else {
        report_page(main, compare, what_if, as.character(utils::packageVersion(pkg)), margin = current_margin())
      }
      writeLines(enc2utf8(text), file, useBytes = TRUE)
    }
  )
  output$save_settings <- downloadHandler(
    filename = function() "lago-simulation-settings.json",
    content = function(file) write_settings_json(current_values(), file)
  )
  observeEvent(input$load_settings, {
    values <- tryCatch(jsonlite::read_json(input$load_settings$datapath, simplifyVector = TRUE), error = function(e) NULL)
    known <- intersect(names(values), all_ids)
    if (!length(known)) {
      rv$notice <- "That file is not a settings file of this page."
      return()
    }
    apply_values(values[known])
  })
}

shinyApp(ui, server)

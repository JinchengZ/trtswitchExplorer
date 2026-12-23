# Start here: the first tab. Four ways in (an example that runs in one click,
# your own data, a method, the comparison), how the app works, links to the
# Learn pages, and the 1-minute tour. Returns a reactive request for the app
# server: list(example, method, autorun, source, go, tab).

entry_card <- function(icon_name, title, body, button) {
  card(class = "entry-card h-100",
    card_body(
      fillable = FALSE,
      div(class = "entry-icon", bsicons::bs_icon(icon_name)),
      h5(class = "card-title mb-2", title),
      div(class = "small text-muted mb-3", body),
      div(class = "mt-auto", button)))
}

mini_link <- function(id, icon_name, title, text) {
  actionLink(id, class = "text-decoration-none text-body d-block h-100",
             div(class = "mini-link", bsicons::bs_icon(icon_name),
                 div(strong(title), div(class = "small text-muted", text))))
}

step_box <- function(n, title, text) {
  div(class = "step",
      div(class = "mb-1", span(class = "step-num", n), strong(title)),
      div(class = "small text-muted", text))
}

# the title and description of trtswitch, as on CRAN
trtswitch_title <- function() utils::packageDescription("trtswitch")$Title %||% "Treatment Switching"
trtswitch_description <- function() gsub("\\s+", " ", utils::packageDescription("trtswitch")$Description %||% "")

# the first example (not a vignette example) with a preset for the method
first_example_for <- function(method) {
  keys <- names(Filter(function(e) is.null(e$vignette) && !is.null(e$presets[[method]]), EXAMPLES))
  if (length(keys)) keys[1] else NULL
}

TOUR_STEPS <- list(
  list(tab = "intro", title = "Start here", text = "Four ways in: a one-click example, your own data, a method, or the comparison of the six methods."),
  list(tab = "data", title = "1. Data", text = "Choose an example, upload a file, or build counting-process data from ADaM. 'What these data support' says which methods fit, and 'Prepare the data' derives rx, the censoring time and one row per patient."),
  list(tab = "analysis", title = "2. Analysis", text = "Map the columns (checked as you map), set the options, and run. Estimates, plots, sensitivity analyses and diagnostics follow; Report and code gives the methods and results text, the report and the R script."),
  list(tab = "compare", title = "3. Compare", text = "How the six methods differ, and the applicable methods side by side on a bundled trial or on your data."),
  list(tab = "simlab", title = "Learn", text = "The Simulation lab (trials with a known answer), the trtswitch vignettes, and Methods and references: the key decisions, the glossary, how the numbers are checked, and the references."))

introUI <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "hero mb-4 clearfix",
      logo_img(110, class = "hero-logo"),
      h1(trtswitch_title()),
      p(trtswitch_description()),
      p(class = "mt-2", "A front end for the trtswitch R package: the six methods, the decisions that change the result,",
        "and an R script that reproduces every number you see."),
      div(class = "mt-3 d-flex flex-wrap gap-3 align-items-center small",
          actionButton(ns("tour"), "Take the 1-minute tour", icon = icon("route"), class = "btn-light btn-sm"),
          actionLink(ns("vig"), "New to the methods? Read the trtswitch vignettes, and run each example here.",
                     class = "link-light"))),
    layout_column_wrap(
      width = 1/4, fill = FALSE, heights_equal = "row", class = "mb-4",
      entry_card("play-circle", "Try it in one click",
        "A simulated trial with a known answer. RPSFTM runs with the bootstrap, and the result appears beside ITT and the true hazard ratio.",
        actionButton(ns("try"), "Run the example", icon = icon("play"), class = "btn-primary")),
      entry_card("upload", "Analyze your data",
        if (allow_upload()) "Upload one row per patient or one row per interval, or build the data from ADaM. The Data tab then shows which methods the data support."
        else "This public version uses the bundled data. To analyze your own data, run the app on your computer (see Learn, Methods and references); the Data tab then shows which methods the data support.",
        actionButton(ns("own"), "Go to Data", icon = icon("arrow-right"), class = "btn-outline-primary")),
      entry_card("list-check", "Start from a method",
        tagList(selectInput(ns("method"), NULL, method_choices(), width = "100%"), uiOutput(ns("needs"))),
        actionButton(ns("method_go"), "Open it with an example", icon = icon("arrow-right"), class = "btn-outline-primary")),
      entry_card("bar-chart-steps", "Compare the methods",
        "How the six methods differ, and all six on one simulated trial, side by side with ITT and the true hazard ratio.",
        actionButton(ns("compare"), "Open Compare", icon = icon("arrow-right"), class = "btn-outline-primary"))),
    h5(class = "mb-3", "How it works"),
    layout_column_wrap(
      width = 1/4, fill = FALSE, class = "mb-4",
      step_box(1, "Data", "An example, your file, or ADaM. The app detects the format and marks which methods the data support."),
      step_box(2, "Method and variables", "Map the columns to the trtswitch arguments. Options start at recommended values, and the checks update as you map."),
      step_box(3, "Run", "With the bootstrap, and also without re-censoring. Long runs go to the background, so you can keep working or cancel."),
      step_box(4, "Report", "Estimates with OK/Check/Problem flags, sensitivity analyses, diagnostics, a methods and results text, an HTML report and the R script.")),
    layout_column_wrap(
      width = 1/3, fill = FALSE, heights_equal = "row", class = "mb-3",
      mini_link(ns("go_sim"), "dice-5", "Simulation lab", "Trials with a known answer: bias, coverage, and the re-censoring rules."),
      mini_link(ns("go_vig"), "journal-text", "Vignettes", "The trtswitch vignettes, with each example one click away."),
      mini_link(ns("go_methods"), "compass", "Methods and references", "The key decisions, the glossary, how the numbers are checked, and the references.")),
    p(class = "small text-muted mt-3",
      "For exploration and teaching. Every number comes from trtswitch and can be reproduced from the exported script;",
      "analyses for a deliverable should be run from that script in a qualified environment.",
      if (allow_upload()) "Uploaded files stay in your session and are deleted when it ends; to keep your data on your computer, run the app locally."
      else "This public version does not accept uploaded data."))
}

introServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    out <- reactiveVal(NULL)
    send <- function(...) out(c(list(...), list(nonce = stats::runif(1))))

    output$needs <- renderUI({
      m <- METHODS[[input$method]]
      req(m)
      div(class = "small text-muted mb-1",
          p(class = "mb-1", m$when),
          p(class = "mb-0", strong("Data: "), if (m$format == "subject") "one row per patient." else "one row per interval (tstart, tstop)."))
    })

    observeEvent(input$try, send(example = "sim_subject", method = "rpsftm", autorun = TRUE, go = "analysis"))
    observeEvent(input$own, send(source = "upload", go = "data"))
    observeEvent(input$method_go, {
      key <- first_example_for(input$method)
      send(example = key, method = input$method, go = "analysis")
    })
    observeEvent(input$compare, send(tab = "compare"))
    observeEvent(input$vig, send(tab = "vignettes"))
    observeEvent(input$go_sim, send(tab = "simlab"))
    observeEvent(input$go_vig, send(tab = "vignettes"))
    observeEvent(input$go_methods, send(tab = "methods"))

    # the 1-minute tour: one modal per tab
    step <- reactiveVal(0)
    show_step <- function(i) {
      s <- TOUR_STEPS[[i]]
      send(tab = s$tab)
      showModal(modalDialog(
        title = sprintf("%d of %d. %s", i, length(TOUR_STEPS), s$title), p(s$text), easyClose = TRUE,
        footer = tagList(
          if (i > 1) actionButton(ns("tour_back"), "Back"),
          if (i < length(TOUR_STEPS)) actionButton(ns("tour_next"), "Next", class = "btn-primary")
          else actionButton(ns("tour_end"), "Finish", class = "btn-primary"))))
    }
    observeEvent(input$tour, { step(1); show_step(1) })
    observeEvent(input$tour_next, { step(step() + 1); show_step(step()) })
    observeEvent(input$tour_back, { step(step() - 1); show_step(step()) })
    observeEvent(input$tour_end, { removeModal(); step(0); send(tab = "intro") })
    out
  })
}

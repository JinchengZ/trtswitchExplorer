# Start here: the first tab. Four ways in (an example that runs in one click,
# your own data, a method, the comparison), how the app works, what each
# method needs, and the decisions that change the result. Returns a reactive
# request for the app server: list(example, method, autorun, source, go, tab).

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
  actionLink(id, class = "text-decoration-none text-body",
             div(class = "mini-link", bsicons::bs_icon(icon_name),
                 div(strong(title), div(class = "small text-muted", text))))
}

step_box <- function(n, title, text) {
  div(class = "step",
      div(class = "mb-1", span(class = "step-num", n), strong(title)),
      div(class = "small text-muted", text))
}

# the first example (not a vignette example) with a preset for the method
first_example_for <- function(method) {
  keys <- names(Filter(function(e) is.null(e$vignette) && !is.null(e$presets[[method]]), EXAMPLES))
  if (length(keys)) keys[1] else NULL
}

data_needs_table <- function() {
  tags$table(class = "table table-sm small align-middle mb-0",
    tags$thead(tags$tr(tags$th("Method"), tags$th(class = "text-nowrap", "One row per"), tags$th("Required arguments"), tags$th("Rests on"))),
    tags$tbody(lapply(names(METHODS), function(k) {
      m <- METHODS[[k]]
      tags$tr(tags$td(class = "text-nowrap", strong(m$label)),
              tags$td(if (m$format == "subject") "patient" else "interval"),
              tags$td(lapply(m$required, function(r) tags$code(class = "me-1", r))),
              tags$td(m$assumption))
    })))
}

introUI <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "hero mb-4 clearfix",
      logo_img(110, class = "hero-logo"),
      h1("Adjust survival for treatment switching"),
      p("A front end for the trtswitch R package: the six methods, the decisions that change the result,",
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
        else "This public version uses the bundled data. To analyze your own data, run the app on your computer (see the Guide tab); the Data tab then shows which methods the data support.",
        actionButton(ns("own"), "Go to Data", icon = icon("arrow-right"), class = "btn-outline-primary")),
      entry_card("list-check", "Start from a method",
        tagList(selectInput(ns("method"), NULL, method_choices(), width = "100%"), uiOutput(ns("needs"))),
        actionButton(ns("method_go"), "Open it with an example", icon = icon("arrow-right"), class = "btn-outline-primary")),
      entry_card("bar-chart-steps", "Compare the methods",
        "All six methods on one simulated trial, side by side with ITT and the true hazard ratio.",
        actionButton(ns("compare"), "Open Compare", icon = icon("arrow-right"), class = "btn-outline-primary"))),
    layout_column_wrap(
      width = 1/4, fill = FALSE, class = "mb-4",
      mini_link(ns("go_sim"), "dice-5", "Simulation lab", "Trials with a known answer: bias, coverage, and the re-censoring rules."),
      mini_link(ns("go_plan"), "clipboard2-check", "SAP planner", "Before the data exist: which methods fit, what to pre-specify, draft wording."),
      mini_link(ns("go_learn"), "mortarboard", "Exercises", "Nine exercises for a course or self-study, each opening the app where needed."),
      mini_link(ns("go_val"), "shield-check", "Validation", "How the numbers are checked, and the checks, run in your R session.")),
    h5(class = "mb-3", "How it works"),
    layout_column_wrap(
      width = 1/4, fill = FALSE, class = "mb-4",
      step_box(1, "Data", "An example, your file, or ADaM. The app detects the format, answers the screening questions it can, and marks which methods fit."),
      step_box(2, "Method and variables", "Map the columns to the trtswitch arguments. Options start at recommended values, and the checks update as you map."),
      step_box(3, "Run", "With the bootstrap, and also without re-censoring. Long runs go to the background, so you can keep working or cancel."),
      step_box(4, "Read and deliver", "A plain-language summary, a before/after plot, OK/Check/Problem flags, the TSD 24 items, sensitivity analyses, an HTML report and the R script.")),
    layout_columns(
      col_widths = c(7, 5), fill = FALSE,
      card(card_header("What each method needs"), data_needs_table(),
           p(class = "small text-muted mt-2 mb-0", "The names are the trtswitch arguments. The Data tab can derive rx and the administrative censoring time, collapse intervals to one row per patient, and build counting-process data from ADaM.")),
      card(card_header("Three decisions that change the result"),
        tags$dl(class = "small mb-0",
          tags$dt("Re-censoring (RPSFTM, IPE, two-stage)"),
          tags$dd("Report with and without it. Re-censor every patient in the switching arm, on administrative censoring times only."),
          tags$dt("The interval"),
          tags$dd("Bootstrap the whole procedure. An interval that treats psi, the acceleration factor or the weights as known is too narrow."),
          tags$dt("The secondary baseline (two-stage)"),
          tags$dd("A definition to state in the SAP, with covariates measured at or before it and switching soon after it.")),
        p(class = "small mb-0", "The Guide tab has the screening questions and the full list."))),
    p(class = "small text-muted mt-3",
      "For exploration and teaching. Every number comes from trtswitch and can be reproduced from the exported script;",
      "analyses for a deliverable should be run from that script in a qualified environment.",
      if (allow_upload()) "Uploaded files go only to the R session that serves the app, and Shiny deletes them when the session ends."
      else "This public version does not accept uploaded data."))
}

introServer <- function(id) {
  moduleServer(id, function(input, output, session) {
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
    observeEvent(input$tour, send(tour = TRUE))
    observeEvent(input$go_sim, send(tab = "simlab"))
    observeEvent(input$go_plan, send(tab = "planner"))
    observeEvent(input$go_learn, send(tab = "learn"))
    observeEvent(input$go_val, send(tab = "validation"))
    out
  })
}

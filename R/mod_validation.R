# Why trust these numbers: what is checked, and the checks run here. Shown in
# Learn > Methods and references, under "How the numbers are checked".

validationUI <- function(id) {
  ns <- NS(id)
  tagList(
    layout_columns(
      col_widths = c(7, 5), fill = FALSE,
      div(h6("Why trust these numbers"),
        p(class = "small", "Every estimate in the app is computed by trtswitch. The app checks, in five ways, that the numbers it shows are the ones trtswitch gives, and that they agree with other software where other software exists:"),
        tags$ol(class = "small",
          tags$li(strong("Independent implementations. "), "The RPSFTM estimate agrees with the rpsftm package, and the final Cox model of every method, refitted with the survival package, gives the same hazard ratio."),
          tags$li(strong("The trtswitch vignettes. "), "Each vignette example, run in the app, gives the vignette's own result, to 8 decimal places."),
          tags$li(strong("Reference values. "), "Results computed outside the app, with independent data preparation, are reproduced to 6 decimal places, bootstrap intervals included."),
          tags$li(strong("Reproducible scripts. "), "The R script the app exports reproduces its result in a clean R session."),
          tags$li(strong("Data steps. "), "Each data step reproduces the definition it replaces (rx as in the rpsftm vignette, C as computed by preptdc, the SHIVA01 example data).")),
        p(class = "small mb-0", "The same checks, and more than 800 tests of the app itself (browser tests included), run on every change of the code, on Windows and Linux, together with R CMD check.")),
      div(h6("Checks the app adds"),
        tags$ul(class = "small mb-0",
          tags$li("IPE convergence: the AFT model is refitted at the reported psi; when they differ, the run is flagged as a Problem."),
          tags$li("Before a run: one row per patient or per interval, 0/1 coding, rx in [0, 1], follow-up beyond the administrative censoring time, switchers without progression, progressed non-switchers for two-stage, missing covariates."),
          tags$li("After a run: the root of Z(psi), weights, events lost to re-censoring, failed bootstrap replicates, all with OK, Check or Problem."),
          tags$li("The treatment is always recoded to an explicit 0/1, so the experimental arm never depends on the order of factor levels.")))),
    div(class = "mt-3",
      h6("Run the checks here"),
      p(class = "small text-muted", "In this R session, with the installed versions of R and the packages. The quick checks take about 20 seconds; the full checks add the bootstrap intervals (1,000 replicates each) and take one to two minutes."),
      div(class = "d-flex flex-wrap gap-3 align-items-center mb-2",
        radioButtons(ns("level"), NULL, c("Quick checks" = "quick", "Full checks" = "full"), inline = TRUE),
        input_task_button(ns("run"), "Run the checks", icon = icon("clipboard-check"), label_busy = "Running...", class = "btn-primary"),
        uiOutput(ns("download_ui"), inline = TRUE)),
      uiOutput(ns("result")))
  )
}

validationServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    res <- reactiveVal(NULL)
    rn <- job_runner("Running the checks")
    if (rn$async) bind_task_button(rn$task, "run")
    observeEvent(input$run, rn$invoke("run_validation", list(level = input$level), function(v) {
      if (is_job_error(v)) showNotification(paste("The checks stopped:", v$error), type = "error", duration = 10) else res(v)
    }))
    observeEvent(input$cancel, rn$cancel())
    output$download_ui <- renderUI({ req(res()); downloadButton(ns("download"), "Download the validation report", class = "btn-sm btn-outline-primary") })
    output$download <- downloadHandler(
      filename = function() sprintf("trtswitch_validation_%s_%s.html", res()$level, format(Sys.Date(), "%Y%m%d")),
      content = function(file) { con <- file(file, open = "w", encoding = "UTF-8"); on.exit(close(con)); writeLines(validation_report_html(res()), con) })
    output$result <- renderUI({
      v <- res()
      tagList(
        if (rn$running()) div(class = "small text-muted mb-2", "Running in the background. ",
                              actionLink(ns("cancel"), "Cancel", icon = icon("stop"), class = "text-danger")),
        if (!is.null(rn$note())) div(class = "small text-muted mb-2", rn$note()),
        if (is.null(v)) p(class = "text-muted small", "Not run yet.") else {
          s <- validation_summary(v)
          tagList(
            div(class = paste("alert py-2", if (s$all_pass) "alert-success" else "alert-danger"),
                bsicons::bs_icon(if (s$all_pass) "check2-circle" else "x-circle", class = "me-1"),
                sprintf("%d of %d checks passed (%d quantities compared), %s, %.0f s. R %s; trtswitch %s.",
                        s$n_pass, s$n_checks, s$n_quantities, v$when, v$seconds, getRversion(), v$env[["trtswitch"]])),
            validation_table_ui(v))
        })
    })
    res
  })
}

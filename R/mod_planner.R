# SAP planner tab: no data needed.

plannerUI <- function(id) {
  ns <- NS(id)
  blocks <- unique(vapply(PLAN_QUESTIONS, `[[`, "", "block"))
  q_input <- function(q) {
    el <- radioButtons(ns(q$id), q$text, choices = q$choices, selected = q$selected)
    if (!is.null(q$show_if)) {
      kv <- strsplit(q$show_if, "=", fixed = TRUE)[[1]]
      el <- conditionalPanel(sprintf("input['%s'] == '%s'", ns(kv[1]), kv[2]), el)
    }
    el
  }
  layout_sidebar(
    sidebar = sidebar(
      width = 430,
      div(class = "small text-muted mb-2", "Answer for the trial being planned. The page updates as you answer."),
      accordion(id = ns("blocks"), open = blocks, multiple = TRUE,
        lapply(blocks, function(b) accordion_panel(b, lapply(Filter(function(q) q$block == b, PLAN_QUESTIONS), q_input))))),
    div(class = "alert alert-info small py-2",
        bsicons::bs_icon("cone-striped", class = "me-1"),
        strong(sprintf("Draft decision aid, version %s. ", PLAN_VERSION)),
        "The questions and rules are being reviewed. They support the study team's judgement and the guidance (NICE TSD 24; the FDA and EMA documents on treatment switching), and do not replace them."),
    card(card_header("Methods for this plan", help_icon("feasibility")), uiOutput(ns("methods"))),
    card(card_header("Suggested analyses"), uiOutput(ns("suggest"))),
    card(card_header("What the SAP should state", help_icon("tsd24")), uiOutput(ns("prespec"))),
    card(card_header("Draft SAP wording"),
      p(class = "small text-muted", "Fill in the study details; the drafts update. Edit the text below before downloading. Square brackets mark choices still to make."),
      tags$details(class = "mb-2", tags$summary(class = "small", "Study details"),
        div(class = "row row-cols-md-3 g-2 small",
          div(class = "col", textInput(ns("f_endpoint"), "Endpoint", PLAN_FIELDS$endpoint)),
          div(class = "col", textInput(ns("f_arm"), "Switching arm (adjective)", PLAN_FIELDS$arm)),
          div(class = "col", textInput(ns("f_treatment"), "Switched-to treatment", PLAN_FIELDS$treatment)),
          div(class = "col", textInput(ns("f_event"), "Event that allows switching", PLAN_FIELDS$event)),
          div(class = "col", selectInput(ns("f_exposure"), "Exposure (RPSFTM, IPE)", c("ever-treated", "as-treated"))),
          div(class = "col", textInput(ns("f_test"), "g-estimation test", PLAN_FIELDS$test)),
          div(class = "col", textInput(ns("f_covariates"), "Covariates", PLAN_FIELDS$covariates)),
          div(class = "col", selectInput(ns("f_aft"), "AFT distribution", c("Weibull", "log-logistic", "log-normal", "exponential"))),
          div(class = "col", textInput(ns("f_early"), "Switches before the secondary baseline", PLAN_FIELDS$early)),
          div(class = "col", numericInput(ns("f_n_boot"), "Bootstrap replicates", PLAN_FIELDS$n_boot, min = 100, step = 100)),
          div(class = "col", textInput(ns("f_seed"), "Seed", PLAN_FIELDS$seed)))),
      uiOutput(ns("texts")),
      div(class = "d-flex gap-2 mt-2",
          downloadButton(ns("docx"), "Download as Word", class = "btn-sm btn-outline-primary"),
          downloadButton(ns("txt"), "Download as text", class = "btn-sm btn-outline-secondary")))
  )
}

plannerServer <- function(id, request = reactiveVal(NULL)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    answers <- reactive(stats::setNames(lapply(PLAN_QUESTIONS, function(q) input[[q$id]] %||% q$selected),
                                        vapply(PLAN_QUESTIONS, `[[`, "", "id")))
    assess <- reactive(plan_assess(answers()))
    suggest <- reactive(plan_suggest(assess(), answers()))
    fields <- reactive(list(endpoint = input$f_endpoint, arm = input$f_arm, treatment = input$f_treatment, event = input$f_event,
                            exposure = input$f_exposure, test = input$f_test, covariates = input$f_covariates, aft = input$f_aft,
                            early = input$f_early, n_boot = input$f_n_boot %||% 1000, seed = input$f_seed))
    text_methods <- reactive({
      s <- suggest()
      unique(c(s$main, if (any(grepl("^IPE", s$sensitivity))) "ipe"))
    })
    drafts <- reactive(plan_sap_text(text_methods(), answers(), Filter(function(v) !is.null(v) && nzchar(as.character(v)), fields())))

    output$methods <- renderUI({
      a <- assess()
      tags$table(class = "table table-sm align-middle small mb-0",
        tags$thead(tags$tr(tags$th("Method"), tags$th("For this plan"), tags$th("Why"), tags$th(""))),
        tags$tbody(lapply(seq_len(nrow(a)), function(i) {
          m <- a$method[i]
          tags$tr(tags$td(class = "text-nowrap", strong(METHODS[[m]]$label)),
                  tags$td(span(class = paste("badge", PLAN_BADGE[[a$status[i]]]), PLAN_STATUS[[a$status[i]]])),
                  tags$td(a$reason[i]),
                  tags$td(actionButton(ns(paste0("try_", m)), "Try it", class = "btn-sm btn-outline-primary py-0 text-nowrap",
                                       title = "Open this method with an example in the Analysis tab")))
        })))
    })
    lapply(names(METHODS), function(m) observeEvent(input[[paste0("try_", m)]], {
      request(list(example = first_example_for(m), method = m, go = "analysis", nonce = stats::runif(1)))
    }, ignoreInit = TRUE))

    output$suggest <- renderUI({
      s <- suggest()
      tagList(
        p(s$text),
        if (length(s$sensitivity)) p(strong("Sensitivity analyses: "), paste0(paste(s$sensitivity, collapse = "; "), ".")),
        if (length(s$others)) p(class = "small text-muted", "Also possible: ",
                                paste0(paste(vapply(s$others, function(m) METHODS[[m]]$label, ""), collapse = ", "), ".")),
        lapply(intersect(s$main, names(PLAN_TIMING)), function(m) p(class = "small", strong(sprintf("%s, timing: ", METHODS[[m]]$label)), PLAN_TIMING[[m]])))
    })

    output$prespec <- renderUI({
      ms <- text_methods()
      tagList(
        h6("For every adjusted analysis"), tags$ul(class = "small", lapply(PLAN_PRESPEC$all, tags$li)),
        lapply(ms, function(m) tagList(h6(METHODS[[m]]$label), tags$ul(class = "small", lapply(PLAN_PRESPEC[[m]], tags$li)))),
        p(class = "small text-muted mb-0", "trtswitch's summary() prints the NICE TSD 24 reporting checklist for each method; the Analysis tab shows it under summary(fit)."))
    })

    output$texts <- renderUI({
      d <- drafts()
      if (!length(d)) return(p(class = "text-muted small", "No method fits the answers, so there is no draft."))
      tagList(lapply(names(d), function(m) div(class = "mb-2",
        tags$label(class = "form-label small fw-semibold", METHODS[[m]]$title,
                   if (!m %in% c("rpsftm", "tsesimp")) span(class = "badge text-bg-light border ms-1", "new draft, to review")),
        textAreaInput(ns(paste0("txt_", m)), NULL, d[[m]], width = "100%", height = "170px", resize = "vertical"))))
    })
    current_texts <- function() {
      d <- drafts()
      stats::setNames(lapply(names(d), function(m) input[[paste0("txt_", m)]] %||% d[[m]]), names(d))
    }

    output$docx <- downloadHandler(
      filename = function() sprintf("trtswitch_SAP_plan_%s.docx", format(Sys.Date(), "%Y%m%d")),
      content = function(file) plan_docx(file, answers(), assess(), suggest(), current_texts(), fields()))
    output$txt <- downloadHandler(
      filename = function() sprintf("trtswitch_SAP_plan_%s.txt", format(Sys.Date(), "%Y%m%d")),
      content = function(file) {
        tx <- current_texts()
        writeLines(c(sprintf("Treatment switching: draft SAP wording (trtswitch app SAP planner %s, %s)", PLAN_VERSION, format(Sys.Date())), "",
                     suggest()$text, "", unlist(lapply(names(tx), function(m) c(METHODS[[m]]$title, tx[[m]], "")))), file)
      })

    list(answers = answers, assess = assess, suggest = suggest)
  })
}

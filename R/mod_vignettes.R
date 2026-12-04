# Vignettes tab: the vignettes installed with trtswitch, shown as they are,
# with a button that loads each vignette example into the Analysis tab with
# the vignette's own settings. Returns a reactive request:
# list(example = key, method = method, nonce = ...), or NULL.

VIGNETTE_PATH <- "trtswitch-doc"   # resource path registered in app.R

vignetteUI <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 320,
      radioButtons(ns("which"), "trtswitch vignette",
                   choices = stats::setNames(names(VIGNETTES), VIGNETTES), selected = "rpsftm"),
      hr(),
      h6("Run this vignette's example in the app"),
      uiOutput(ns("run_buttons")),
      helpText(sprintf("The vignettes installed with trtswitch %s. Equations are typeset by MathJax, which needs an internet connection.",
                       utils::packageVersion("trtswitch")))),
    uiOutput(ns("frame"))
  )
}

vignetteServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    request <- reactiveVal(NULL)

    output$frame <- renderUI({
      req(input$which)
      tags$iframe(src = sprintf("%s/%s.html", VIGNETTE_PATH, input$which),
                  title = VIGNETTES[[input$which]],
                  style = "width: 100%; height: calc(100vh - 150px); border: 0;")
    })

    output$run_buttons <- renderUI({
      keys <- vignette_examples(input$which)
      if (!length(keys)) return(p(class = "small text-muted", "No example for this vignette."))
      tagList(lapply(keys, function(k) {
        ex <- EXAMPLES[[k]]
        div(class = "mb-3",
            actionButton(ns(paste0("run_", k)), sub("^Vignette [a-z]+: ", "", ex$label),
                         icon = icon("play"), class = "btn-outline-primary btn-sm w-100 text-start"),
            div(class = "form-text small", ex$description))
      }))
    })

    lapply(names(Filter(function(e) !is.null(e$vignette), EXAMPLES)), function(key)
      observeEvent(input[[paste0("run_", key)]], {
        request(list(example = key, method = names(EXAMPLES[[key]]$presets)[1], nonce = stats::runif(1)))
      }, ignoreInit = TRUE))

    request
  })
}

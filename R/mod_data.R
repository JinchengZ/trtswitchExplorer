# Data module: a bundled example, an uploaded file, or counting-process data
# built from ADaM with trtswitch::preptdc(); optional data steps (rx, the
# administrative censoring time, the secondary baseline at the switch, then
# one row per patient); a screening of what the data support; a preview.
#
# Returns a reactive list: data, code (rebuilds the data in a script), truth
# and truth_code (simulated examples), key (example key, or NULL), name,
# label, steps (data steps applied), screen (see screen_data()).

dataUI <- function(id) {
  ns <- NS(id)
  pv <- lapply(names(PREPTDC_VARS), function(k) textInput(ns(paste0("pv_", k)), k, PREPTDC_VARS[[k]]))
  layout_sidebar(
    sidebar = sidebar(
      width = 380,
      radioButtons(ns("source"), "Data source",
                   if (allow_upload()) c("Bundled example" = "example", "Upload a file" = "upload", "Build from ADaM (preptdc)" = "adam")
                   else c("Bundled example" = "example", "Build from ADaM (preptdc)" = "adam")),
      if (!allow_upload()) div(class = "alert alert-light border small py-2",
        "This public version uses the bundled data only. To analyze your own data, run the app on your computer: see Learn, Methods and references."),
      conditionalPanel(
        sprintf("input['%s'] == 'example'", ns("source")),
        selectInput(ns("example"), "Example", choices = example_choices(), selected = "immdef"),
        uiOutput(ns("example_text"))),
      # the public version (uploads off) does not render the upload fields at all
      if (allow_upload()) conditionalPanel(
        sprintf("input['%s'] == 'upload'", ns("source")),
        fileInput(ns("file"), "File (csv, txt, xlsx, sas7bdat, xpt, rds)",
                  accept = c(".csv", ".txt", ".xlsx", ".xls", ".sas7bdat", ".xpt", ".rds")),
        helpText("One row per patient for RPSFTM, IPE and simple two-stage; one row per patient",
                 "per interval (tstart, tstop) for two-stage g-estimation, IPCW and MSM.",
                 "The file goes only to the R session that serves the app; Shiny keeps it in a temporary folder",
                 "while the session is open and deletes it when the session ends."),
        templateUI(ns)),
      conditionalPanel(
        sprintf("input['%s'] == 'adam'", ns("source")),
        radioButtons(ns("adam_src"), NULL, if (allow_upload()) c("The adsl and adtdc shipped with trtswitch" = "bundled",
                                                                 "Upload ADSL and the time-dependent data" = "upload")
                                           else c("The adsl and adtdc shipped with trtswitch" = "bundled")),
        if (allow_upload()) conditionalPanel(
          sprintf("input['%s'] == 'upload'", ns("adam_src")),
          fileInput(ns("adsl_file"), "ADSL: one row per patient, with the dates"),
          fileInput(ns("adtdc_file"), "Time-dependent covariates: ID, PARAMCD, ADT, AVAL")),
        tags$details(class = "mb-2", tags$summary(class = "small", "Variable names"),
                     div(class = "row row-cols-2 g-1 small", lapply(pv, function(x) div(class = "col", x)))),
        checkboxInput(ns("adam_nodup"), "Keep only the rows where a covariate changes (nodup)", TRUE),
        actionButton(ns("adam_build"), "Build counting-process data", icon = icon("hammer"), class = "btn-primary w-100 mb-2"),
        helpText("Runs trtswitch::preptdc(): merges ADSL with the covariate history, carries the last value forward,",
                 "and builds tstart, tstop, event, pd, pd_time, swtrt, swtrt_time and censor_time, in days.")),
      hr(),
      uiOutput(ns("data_info")),
      accordion(id = ns("prep"), open = FALSE,
        accordion_panel("Prepare the data", icon = bsicons::bs_icon("tools"), uiOutput(ns("prep_ui"))))),
    card(card_header("What these data support"), uiOutput(ns("screen"))),
    card(card_header("Data preview (first 500 rows)"), DT::DTOutput(ns("preview")), full_screen = TRUE),
    card(card_header("Columns"), tableOutput(ns("columns")))
  )
}

date_like <- function(x) {
  if (inherits(x, c("Date", "POSIXt"))) return(TRUE)
  if (!is.character(x)) return(FALSE)
  v <- utils::head(x[!is.na(x) & nzchar(x)], 20)
  length(v) > 0 && mean(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", v)) > 0.8
}

dataServer <- function(id, request = reactiveVal(NULL)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    adam_built <- reactiveVal(NULL)
    derived <- reactiveVal(NULL)

    # requests from the other tabs: an example, or a data source
    observeEvent(request(), {
      r <- request()
      if (!is.null(r$example)) {
        updateRadioButtons(session, "source", selected = "example")
        updateSelectInput(session, "example", selected = r$example)
      } else if (!is.null(r$source)) {
        updateRadioButtons(session, "source", selected = r$source)
      }
    })

    base <- reactive({
      req(input$source)
      if (input$source == "example") {
        req(input$example)
        ex <- load_example(input$example)
        c(ex, list(key = input$example, name = input$example))
      } else if (input$source == "upload") {
        req(allow_upload(), input$file)
        d <- tryCatch(read_upload(input$file$datapath, input$file$name),
                      error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
        req(d)
        list(data = d, code = upload_code(input$file$name), truth = NULL, truth_code = NULL,
             format = NA, key = NULL, name = input$file$name, label = input$file$name)
      } else {
        b <- adam_built(); req(b); b
      }
    })
    observeEvent(base(), derived(NULL))     # new data: the data steps start again
    register_template_downloads(input, output)

    ds <- reactive({
      d <- derived() %||% base()
      d$screen <- tryCatch(screen_data(d$data, d$key), error = function(e) NULL)
      d
    })

    # ---- ADaM ----
    observeEvent(input$adam_build, {
      vars <- vapply(names(PREPTDC_VARS), function(k) trimws(input[[paste0("pv_", k)]] %||% PREPTDC_VARS[[k]]), "")
      if (identical(input$adam_src, "upload") && allow_upload()) {
        if (is.null(input$adsl_file) || is.null(input$adtdc_file)) {
          showNotification("Upload both files first.", type = "warning"); return()
        }
        rd <- function(f) tryCatch(read_upload(f$datapath, f$name), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
        adsl <- rd(input$adsl_file); adtdc <- rd(input$adtdc_file)
        req(adsl, adtdc)
        ac <- upload_code(input$adsl_file$name, "adsl"); tc <- upload_code(input$adtdc_file$name, "adtdc")
      } else {
        adsl <- as.data.frame(trtswitch::adsl); adtdc <- as.data.frame(trtswitch::adtdc)
        ac <- "adsl <- trtswitch::adsl"; tc <- "adtdc <- trtswitch::adtdc"
      }
      r <- tryCatch(helper_preptdc(adsl, adtdc, vars, isTRUE(input$adam_nodup), ac, tc), error = function(e) {
        showNotification(paste("preptdc stopped:", conditionMessage(e)), type = "error", duration = 12); NULL })
      req(r)
      default <- !identical(input$adam_src, "upload") && all(vars == PREPTDC_VARS) && isTRUE(input$adam_nodup)
      adam_built(list(data = r$data, code = paste(r$code, collapse = "\n"), truth = NULL, truth_code = NULL,
                      format = "counting", key = if (default) "adam" else NULL,
                      name = if (default) "adam" else "ADaM through preptdc",
                      label = if (default) EXAMPLES$adam$label else "ADaM through preptdc"))
    })

    # ---- data steps ----
    apply_step <- function(label, fun, ..., keep_key = TRUE) {
      d <- ds()
      r <- tryCatch(fun(d$data, ...), error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
      if (is.null(r)) return(invisible())
      derived(list(data = r$data, code = paste(c(d$code, "", r$code), collapse = "\n"), truth = d$truth,
                   truth_code = d$truth_code, format = NA, key = if (keep_key) d$key else NULL,
                   name = d$name, label = d$label, steps = c(d$steps, label)))
      showNotification(sprintf("Done: %s. The step is added to the data code of the script.", label), type = "message")
    }
    need <- function(...) {
      v <- list(...)
      ok <- vapply(v, function(x) !is.null(x) && nzchar(x), TRUE)
      if (!all(ok)) showNotification("Choose every column first.", type = "warning")
      all(ok)
    }
    observeEvent(input$undo, derived(NULL))
    observeEvent(input$rx_go, {
      if (!need(input$rx_time, input$rx_treat, input$rx_exp, input$rx_sw, input$rx_swt)) return()
      apply_step("rx from the switch time", helper_rx, time = input$rx_time, treat = input$rx_treat,
                 experimental = input$rx_exp, swtrt = input$rx_sw, swtrt_time = input$rx_swt, name = input$rx_name %||% "rx")
    })
    observeEvent(input$c_go, {
      cut <- if (identical(input$c_mode, "column")) input$c_col else as.character(input$c_date)
      if (!need(input$c_rand, cut)) return()
      apply_step("administrative censoring time from dates", helper_censor, randdt = input$c_rand, dcut = cut,
                 dcut_is_column = identical(input$c_mode, "column"), unit = input$c_unit, name = input$c_name %||% "censor_time")
    })
    observeEvent(input$cl_go, {
      if (!need(input$cl_id, input$cl_tstart, input$cl_tstop)) return()
      apply_step("one row per patient", helper_collapse, id = input$cl_id, tstart = input$cl_tstart, tstop = input$cl_tstop,
                 at_pd = input$cl_atpd %||% character(), pd_time = input$cl_pdtime %||% "", keep_key = FALSE)
    })
    observeEvent(input$sb_go, {
      if (!need(input$sb_pd, input$sb_pdt, input$sb_sw, input$sb_swt)) return()
      apply_step("secondary baseline at the switch", helper_sb_at_switch, pd = input$sb_pd, pd_time = input$sb_pdt,
                 swtrt = input$sb_sw, swtrt_time = input$sb_swt)
    })

    output$prep_ui <- renderUI({
      d <- ds(); cols <- names(d$data); g <- d$screen$guess %||% list()
      pick <- function(id, label, role = NULL, choices = cols, selected = NULL)
        selectInput(ns(id), label, c("(choose)" = "", choices), selected = selected %||% (if (!is.null(role)) g[[role]] %||% "" else ""))
      dates <- cols[vapply(d$data, date_like, TRUE)]
      guess_date <- function(pat) { h <- dates[grepl(pat, dates, ignore.case = TRUE)]; if (length(h)) h[1] else "" }
      counting <- identical(d$screen$format, "counting")
      section <- function(title, text, ...) div(class = "mb-3 pb-2 border-bottom", h6(class = "mb-1", title),
                                                div(class = "form-text small mb-2", text), ...)
      tagList(
        if (length(d$steps)) div(class = "alert alert-info py-1 px-2 small",
          strong("Applied: "), paste(d$steps, collapse = "; "), ". ", actionLink(ns("undo"), "Undo all")),
        section("rx from the switch time",
          "For RPSFTM and IPE: the share of follow-up on the experimental treatment. Control switchers get (time - switch time) / time; experimental switchers (two-way switching) get switch time / time.",
          pick("rx_time", "Survival time", "time"), pick("rx_treat", "Randomized treatment", "treat"),
          uiOutput(ns("rx_exp_ui")), pick("rx_sw", "Switch indicator", "swtrt"), pick("rx_swt", "Time to switch", "swtrt_time"),
          textInput(ns("rx_name"), "New column", "rx"),
          actionButton(ns("rx_go"), "Add rx", class = "btn-sm btn-outline-primary")),
        section("Administrative censoring time C from dates",
          "C = data cut-off minus randomization + 1 day, for every patient, including those with events, in the time unit of the analysis.",
          if (!length(dates)) p(class = "small text-muted", "No date columns found in these data.") else tagList(
            pick("c_rand", "Randomization date", choices = dates, selected = guess_date("^rand")),
            radioButtons(ns("c_mode"), "Data cut-off", c("One date" = "date", "A column" = "column"), inline = TRUE,
                         selected = if (nzchar(guess_date("^dcut|cut"))) "column" else "date"),
            conditionalPanel(sprintf("input['%s'] == 'date'", ns("c_mode")), dateInput(ns("c_date"), NULL, value = Sys.Date())),
            conditionalPanel(sprintf("input['%s'] == 'column'", ns("c_mode")),
                             pick("c_col", NULL, choices = dates, selected = guess_date("^dcut|cut"))),
            selectInput(ns("c_unit"), "Time unit of the analysis", names(UNIT_DAYS)),
            textInput(ns("c_name"), "New column", "censor_time"),
            actionButton(ns("c_go"), "Add C", class = "btn-sm btn-outline-primary"))),
        section("Secondary baseline at the switch",
          "For two-stage methods. Patients who switched without progression get pd = 1 at the switch, and those who switched before progression get pd_time = switch time. The fit applies this rule by itself, but the time to progression also decides at which interval the covariates at the secondary baseline are read: with interval data, recode before 'One row per patient'.",
          pick("sb_pd", "Progression indicator", "pd"), pick("sb_pdt", "Time to progression", "pd_time"),
          pick("sb_sw", "Switch indicator", "swtrt"), pick("sb_swt", "Time to switch", "swtrt_time"),
          actionButton(ns("sb_go"), "Recode", class = "btn-sm btn-outline-primary")),
        if (counting) section("One row per patient from the intervals",
          "For RPSFTM, IPE and simple two-stage: keeps the last interval of each patient (time = its tstop). Covariates chosen below are taken at the last interval starting on or before progression, as in the tsesimp vignette. For patients who switched without, or before, progression, apply 'Secondary baseline at the switch' first, so that their covariates are read at the switch.",
          pick("cl_id", "Subject ID", "id"), pick("cl_tstart", "tstart", "tstart"), pick("cl_tstop", "tstop", "tstop"),
          pick("cl_pdtime", "Time to progression (optional)", "pd_time"),
          selectizeInput(ns("cl_atpd"), "Covariates at the secondary baseline", choices = d$screen$time_varying %||% cols,
                         multiple = TRUE, options = list(placeholder = "none")),
          actionButton(ns("cl_go"), "Collapse", class = "btn-sm btn-outline-primary")))
    })
    output$rx_exp_ui <- renderUI({
      tr <- input$rx_treat
      req(tr, tr %in% names(ds()$data))
      x <- ds()$data[[tr]]
      lv <- sort(unique(as.character(x[!is.na(x)])))
      selectInput(ns("rx_exp"), "Experimental arm", lv, selected = if ("1" %in% lv) "1" else lv[1])
    })

    # ---- screening ----
    output$screen <- renderUI({
      sc <- ds()$screen
      if (is.null(sc)) return(p(class = "text-muted small", "The screening could not run on these data."))
      screening_ui(sc, ns)
    })
    lapply(names(METHODS), function(key)
      observeEvent(input[[paste0("go_", key)]], request(list(method = key, go = "analysis", nonce = stats::runif(1))),
                   ignoreInit = TRUE))

    output$example_text <- renderUI({
      ex <- EXAMPLES[[input$example]]
      req(ex)
      tagList(p(class = "small text-muted", ex$description),
              p(class = "small", strong("Presets for: "),
                paste(vapply(names(ex$presets), function(k) METHODS[[k]]$label, ""), collapse = ", ")))
    })

    output$data_info <- renderUI({
      d <- ds()
      tagList(
        p(strong(format(nrow(d$data), big.mark = ",")), " rows, ", strong(ncol(d$data)), " columns."),
        if (length(d$steps)) p(class = "small", strong("Data steps: "), paste(d$steps, collapse = "; "), "."),
        if (!is.null(d$truth))
          p(class = "small", "True hazard ratio without switching: ", strong(sprintf("%.3f", d$truth))))
    })

    output$preview <- DT::renderDT({
      d <- utils::head(ds()$data, 500)
      DT::datatable(d, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE, dom = "tip"))
    })

    output$columns <- renderTable({
      d <- ds()$data
      data.frame(
        Column = names(d),
        Type = vapply(d, function(x) class(x)[1], ""),
        `Distinct values` = vapply(d, function(x) length(unique(x)), 0L),
        Missing = vapply(d, function(x) sum(is.na(x)), 0L),
        Example = vapply(d, function(x) paste(utils::head(unique(as.character(x)), 4), collapse = ", "), ""),
        check.names = FALSE)
    }, striped = TRUE, spacing = "xs")

    ds
  })
}

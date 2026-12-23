# Analysis module: method, variable mapping (checked as you map), options,
# run (in the background when possible, with a cancel link), results,
# sensitivity analyses, report, settings.

option_input <- function(ns, o, value) {
  id <- ns(paste0("opt_", o$name))
  note <- if (!is.null(o$pkg_default)) sprintf(" (package default: %s)", format(o$pkg_default)) else ""
  w <- switch(o$type,
    logical = checkboxInput(id, o$label, value = isTRUE(value)),
    numeric = numericInput(id, o$label, value = value,
                           min = if (is.na(o$min)) NA else o$min,
                           max = if (is.na(o$max)) NA else o$max,
                           step = if (is.na(o$step)) NA else o$step),
    select = selectInput(id, o$label, choices = o$choices, selected = value))
  help <- if (!is.null(o$help) || nzchar(note)) div(class = "form-text small mb-2", paste0(o$help %||% "", note))
  el <- tagList(w, help)
  if (!is.null(o$show_if) && o$show_if != "stratum") {
    cond <- if (grepl("=", o$show_if, fixed = TRUE)) {
      kv <- strsplit(o$show_if, "=", fixed = TRUE)[[1]]
      sprintf("input['%s'] == '%s'", ns(paste0("opt_", kv[1])), kv[2])
    } else sprintf("input['%s']", ns(paste0("opt_", o$show_if)))
    el <- conditionalPanel(cond, el)
  }
  el
}

analysisUI <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 400,
      selectInput(ns("method"), "Method", choices = method_choices(), selected = "rpsftm"),
      uiOutput(ns("method_card")),
      accordion(
        id = ns("acc"), open = c("Variables"),
        accordion_panel("Variables", uiOutput(ns("mapping")), uiOutput(ns("experimental")), uiOutput(ns("live_checks"))),
        accordion_panel("Options",
          radioButtons(ns("opt_mode"), NULL, c("Key options" = "simple", "All options" = "full"), inline = TRUE),
          uiOutput(ns("options"))),
        accordion_panel("Also run",
          checkboxInput(ns("also_norecensor"), "The same analysis without re-censoring (TSD 24 asks for both)", TRUE)),
        accordion_panel("Every trtswitch argument (expert)", icon = bsicons::bs_icon("gear"),
          div(class = "form-text small mb-2",
              "The arguments of the trtswitch function that the Options do not cover, at the package defaults. Only those you change are passed, and they appear in the script."),
          uiOutput(ns("expert"))),
        accordion_panel("Save or load settings", icon = bsicons::bs_icon("save"),
          div(class = "form-text small mb-2",
              paste0("The data source, method, variables and options as a JSON file. Loading it sets them again",
                     if (allow_upload()) "; for an uploaded file, upload the same file first." else ".")),
          downloadButton(ns("save_settings"), "Save settings", class = "btn-sm btn-outline-secondary mb-2"),
          fileInput(ns("load_settings"), NULL, accept = ".json", buttonLabel = "Load settings", placeholder = "a .json file"))),
      input_task_button(ns("run"), "Run analysis", icon = icon("play"), label_busy = "Running...", class = "btn-primary w-100"),
      uiOutput(ns("eta")),
      uiOutput(ns("running_ui"))),
    uiOutput(ns("boxes")),
    navset_card_tab(
      id = ns("tabs"), full_screen = TRUE,
      nav_panel("Estimates",
        uiOutput(ns("story")),
        div(class = "small text-muted", "Before and after the adjustment", help_icon("forest")),
        plotOutput(ns("est_plot"), height = "auto"),
        uiOutput(ns("est_plot_dl")),
        tableOutput(ns("est")),
        uiOutput(ns("est_tab_dl")),
        h6("Minimum set to deliver", help_icon("minimum_set")),
        uiOutput(ns("status")),
        uiOutput(ns("run_note")),
        uiOutput(ns("report_ui"))),
      nav_panel("Plots", uiOutput(ns("plots"))),
      nav_panel("Sensitivity",
        p(class = "small text-muted",
          "The analysis as run, then the same analysis with one setting changed at a time: the g-estimation test or the AFT",
          "distribution, the switching model, the weights, re-censoring. Without the bootstrap this takes seconds; compare the",
          "estimates, since the intervals are then too narrow."),
        div(class = "d-flex flex-wrap gap-3 align-items-center mb-2",
          input_task_button(ns("sens_run"), "Run sensitivity analyses", icon = icon("layer-group"),
                            label_busy = "Running...", class = "btn-outline-primary"),
          div(class = "pt-3", checkboxInput(ns("sens_boot"), "Bootstrap every variant (slower)", FALSE))),
        uiOutput(ns("sens_ui"))),
      nav_panel("Diagnostics",
        uiOutput(ns("checks")),
        h6(class = "mt-3", "summary(fit): the NICE TSD 24 reporting items"),
        p(class = "small text-muted",
          "The items that trtswitch prints for this method, in order, with the tables they refer to. The call itself is under Report and code.",
          "How the app's own numbers are checked is in Learn, Methods and references."),
        uiOutput(ns("summary_ui")),
        tags$details(class = "mt-3", tags$summary(class = "small text-muted", "Show as plain text (for copying)"),
                     verbatimTextOutput(ns("summary")))),
      nav_panel("Report and code",
        card(class = "mb-3",
          card_header(class = "d-flex justify-content-between align-items-center",
            span("Methods and results text"),
            tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
                        onclick = sprintf("navigator.clipboard.writeText(document.getElementById('%s').innerText)", ns("writeup_text")),
                        bsicons::bs_icon("clipboard"), " Copy")),
          p(class = "small text-muted mb-2",
            "Written from this run, for a report or an article. Replace the variable names with their descriptions, and check every sentence before use."),
          uiOutput(ns("writeup_ui"))),
        div(class = "d-flex flex-wrap gap-2 mb-3",
            uiOutput(ns("writeup_dl"), inline = TRUE),
            uiOutput(ns("report_button_code"), inline = TRUE),
            downloadButton(ns("download_code"), "Download the R script", class = "btn-sm btn-outline-primary")),
        h6("The R script"),
        p(class = "small text-muted", "The exact call the app ran, with the data steps. Run it in R to reproduce every number on these tabs."),
        uiOutput(ns("share_ui")),
        verbatimTextOutput(ns("code")),
        accordion(class = "mt-3", open = FALSE,
          accordion_panel("Runs in this session", icon = bsicons::bs_icon("clock-history"),
            p(class = "small text-muted", "Every run of this session. Tick runs to see them side by side, or restore the settings of a run."),
            uiOutput(ns("history_ui"))))))
  )
}

# `request` is shared with the other tabs: see app_server().
analysisServer <- function(id, ds, request = reactiveVal(NULL), shared = reactiveVal(NULL)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    res <- reactiveVal(NULL)
    sens <- reactiveVal(NULL)
    hist <- reactiveVal(list())         # the runs of this session
    started <- reactiveVal(NULL)        # when the current run started
    target <- reactiveVal("rpsftm")     # the method wanted, also while the menu is being updated
    override <- reactiveVal(NULL)       # settings from a file: list(data_name, method, preset)
    pending_run <- reactiveVal(NULL)    # run once the requested example is loaded
    runner <- job_runner("Running the analysis")
    sens_runner <- job_runner("Running the sensitivity analyses")
    if (runner$async) bind_task_button(runner$task, "run")
    if (sens_runner$async) bind_task_button(sens_runner$task, "sens_run")

    observeEvent(input$method, target(input$method), ignoreInit = TRUE)

    # the method menu says which methods the current data support
    observeEvent(ds(), {
      feas <- ds()$screen$feasibility
      if (!is.null(feas)) updateSelectInput(session, "method", choices = method_choices_for(feas), selected = isolate(target()))
    })

    current_key <- function() tryCatch(isolate(ds()$key), error = function(e) NULL)

    # a request from another tab: select the method, apply settings, run
    observeEvent(request(), {
      r <- request()
      if (!is.null(r$method)) { target(r$method); updateSelectInput(session, "method", selected = r$method) }
      if (!is.null(r$settings)) {
        override(list(data_name = r$example, method = r$settings$method, preset = settings_preset(r$settings)))
        updateCheckboxInput(session, "also_norecensor", value = isTRUE(r$settings$also_norecensor %||% TRUE))
      }
      if (!is.null(r$example) || !is.null(r$source)) { res(NULL); sens(NULL) }
      if (isTRUE(r$autorun) && !is.null(r$example)) {
        m <- r$method %||% names(EXAMPLES[[r$example]]$presets)[1]
        if (identical(current_key(), r$example)) run_spec(preset_spec(isolate(ds()), m))
        else pending_run(list(example = r$example, method = m))
      }
    })
    observeEvent(ds(), {
      pr <- pending_run()
      if (!is.null(pr) && identical(ds()$key, pr$example)) {
        pending_run(NULL)
        run_spec(preset_spec(ds(), pr$method))
      }
    })

    # one-click examples for the chosen method, shown when the current example
    # has no preset for it
    examples_for <- function(method) names(Filter(function(e) !is.null(e$presets[[method]]), EXAMPLES))
    lapply(names(EXAMPLES), function(key)
      observeEvent(input[[paste0("load_", key)]], {
        request(list(example = key, method = input$method, nonce = stats::runif(1)))
      }, ignoreInit = TRUE))

    # where the variables and options come from: a settings file, an example's
    # preset, or nowhere (the user maps them)
    preset_info <- reactive({
      d <- ds(); m <- input$method; ov <- override()
      if (!is.null(ov) && identical(ov$data_name, d$name) && identical(ov$method, m))
        return(list(preset = ov$preset, source = "settings"))
      if (!is.null(d$key) && !is.null(EXAMPLES[[d$key]]$presets[[m]]))
        return(list(preset = EXAMPLES[[d$key]]$presets[[m]], source = "example"))
      NULL
    })
    preset <- reactive(preset_info()$preset)

    preset_spec <- function(d, m) {
      ov <- isolate(override())
      pr <- if (!is.null(ov) && identical(ov$data_name, d$name) && identical(ov$method, m)) ov$preset
            else EXAMPLES[[d$key]]$presets[[m]]
      list(d = d, m = m,
           map = lapply(stats::setNames(METHODS[[m]]$roles, METHODS[[m]]$roles), function(r) pr$map[[r]] %||% ""),
           options = modifyList(option_defaults(m), pr$options %||% list()),
           experimental = pr$experimental, also_norecensor = pr$also_norecensor %||% TRUE)
    }

    output$method_card <- renderUI({
      m <- METHODS[[input$method]]
      req(m)
      fmt_txt <- if (m$format == "subject") "one row per patient" else "counting process: one row per patient per interval (tstart, tstop)"
      d <- ds(); pi <- preset_info()
      feas <- d$screen$feasibility
      f <- if (!is.null(feas)) feas[feas$method == input$method, , drop = FALSE]
      vig <- if (!is.null(d$key)) EXAMPLES[[d$key]]$vignette
      div(class = "small mb-2",
          p(strong(m$title)),
          p(strong("When: "), m$when),
          p(strong("Rests on: "), m$assumption),
          p(strong("Data: "), fmt_txt),
          if (identical(pi$source, "settings")) div(class = "alert alert-info py-1 px-2",
            "Variables and options from the settings file you loaded."),
          if (!is.null(vig) && identical(pi$source, "example")) div(class = "alert alert-info py-1 px-2",
            sprintf("Settings of the %s vignette, so the results match it. Change one setting at a time to see what it does.", vig)),
          if (is.null(pi) && !is.null(f) && nrow(f) && f$status != "ready") div(class = "alert alert-warning py-1 px-2",
            strong(FEAS_LABEL[[f$status]], ": "), f$reason),
          if (is.null(pi) && !is.null(d$key)) {
            keys <- examples_for(input$method)
            div(class = "alert alert-light border py-2 px-2",
                p(class = "mb-2", sprintf("The current data has no preset for %s. Load an example that has one, or map the variables yourself:",
                                          m$label)),
                lapply(keys, function(k) actionButton(
                  ns(paste0("load_", k)), EXAMPLES[[k]]$label, icon = icon("table"),
                  class = "btn-sm btn-light w-100 text-start mb-1")))
          })
    })

    output$mapping <- renderUI({
      d <- ds()$data; m <- METHODS[[input$method]]; pr <- preset()
      req(m)
      cols <- names(d)
      lapply(m$roles, function(r) {
        sel <- if (!is.null(pr)) pr$map[[r]] %||% "" else if (r %in% MULTI_ROLES) "" else guess_column(r, cols)
        req_mark <- if (r %in% m$required) " *" else ""
        lab <- paste0(ROLE_LABELS[[r]], req_mark)
        if (r %in% MULTI_ROLES) {
          selectizeInput(ns(paste0("map_", r)), lab, choices = union(cols, sel[nzchar(sel)]),
                         selected = sel[nzchar(sel)], multiple = TRUE,
                         options = list(create = r %in% TERM_ROLES, placeholder = if (r %in% TERM_ROLES)
                           "columns, or terms such as a*b" else "none"))
        } else {
          selectInput(ns(paste0("map_", r)), lab, choices = c("(none)" = "", cols), selected = sel)
        }
      })
    })

    output$experimental <- renderUI({
      tr <- input$map_treat
      req(tr, tr %in% names(ds()$data))
      x <- ds()$data[[tr]]
      lv <- sort(unique(as.character(x[!is.na(x)])))
      pr <- preset()
      sel <- if (!is.null(pr) && isTRUE(pr$experimental %in% lv)) pr$experimental else if ("1" %in% lv) "1" else lv[1]
      selectInput(ns("experimental"), "Experimental arm (coded 1)", choices = lv, selected = sel)
    })

    output$options <- renderUI({
      m <- input$method; pr <- preset()
      req(m %in% names(METHODS))
      opts <- method_options(m)
      vals <- modifyList(option_defaults(m), pr$options %||% list())
      if (course_mode() && !is.null(vals$n_boot)) vals$n_boot <- min(vals$n_boot, COURSE_N_BOOT)
      groups <- unique(vapply(opts, `[[`, "", "group"))
      full_only <- function(el) conditionalPanel(sprintf("input['%s'] == 'full'", ns("opt_mode")), el)
      tagList(
        if (course_mode()) div(class = "alert alert-info py-1 px-2 small", sprintf("Course mode: at most %d bootstrap replicates.", COURSE_MAX_BOOT)),
        lapply(groups, function(g) {
          go <- Filter(function(o) o$group == g, opts)
          el <- tagList(h6(class = "mt-2", g, if (g == "Re-censoring") help_icon("recensoring") else if (g == "Inference") help_icon("interval")),
                        lapply(go, function(o) { x <- option_input(ns, o, vals[[o$name]]); if (option_is_key(o)) x else full_only(x) }))
          if (any(vapply(go, option_is_key, TRUE))) el else full_only(el)
        }))
    })

    output$expert <- renderUI({
      m <- input$method; req(m %in% names(METHODS))
      xa <- expert_args(m)
      if (!length(xa)) return(p(class = "small text-muted", "None: the Options cover every argument."))
      tagList(lapply(xa, function(a) expert_input(ns, a)))
    })
    expert_now <- function(m) expert_values(m, function(id) input[[id]])

    collect <- function(m) {
      map <- lapply(stats::setNames(METHODS[[m]]$roles, METHODS[[m]]$roles),
                    function(r) { v <- input[[paste0("map_", r)]]; if (is.null(v)) "" else v })
      opts <- lapply(method_options(m), function(o) input[[paste0("opt_", o$name)]] %||% o$default)
      list(map = map, options = opts)
    }
    prep_for <- function(data, map, experimental) {
      if (nonempty(map$treat) && map$treat %in% names(data) && nonempty(experimental))
        prepare_data(data, map, experimental) else list(data = data, map = map, code = character())
    }
    spec_from_inputs <- function() {
      m <- input$method; cl <- collect(m)
      list(d = ds(), m = m, map = cl$map, options = cl$options, experimental = input$experimental,
           also_norecensor = isTRUE(input$also_norecensor), extra = expert_now(m))
    }

    # the mapping of the current data, for the Compare tab
    observe({
      d <- tryCatch(ds(), error = function(e) NULL); m <- input$method
      req(d, m %in% names(METHODS), !is.null(input[[paste0("map_", METHODS[[m]]$roles[1])]]))
      cl <- collect(m)
      cur <- isolate(shared())
      base <- if (identical(cur$data_name, d$name)) cur$map else list()
      shared(list(data_name = d$name, map = modifyList(base %||% list(), Filter(nonempty, cl$map)),
                  experimental = input$experimental %||% cur$experimental))
    })

    # ---- checks while mapping ----
    live <- reactive({
      d <- ds(); m <- input$method
      req(d$data, m %in% names(METHODS), !is.null(input[[paste0("map_", METHODS[[m]]$roles[1])]]))
      cl <- collect(m)
      prep <- prep_for(d$data, cl$map, input$experimental)
      check_inputs(prep$data, m, prep$map)
    })
    live_d <- debounce(live, 600)
    output$live_checks <- renderUI({
      ch <- tryCatch(live_d(), error = function(e) NULL)
      req(ch)
      li <- function(x) tags$ul(lapply(x, tags$li))
      if (length(ch$errors)) div(class = "alert alert-danger py-1 px-2 live-checks", strong("Before you can run:"), li(ch$errors))
      else if (length(ch$warnings)) div(class = "alert alert-warning py-1 px-2 live-checks", strong("Ready to run. Check:"), li(ch$warnings))
      else div(class = "alert alert-success py-1 px-2 live-checks", bsicons::bs_icon("check2-circle"), " Ready to run: the mapping passes the checks.")
    })

    # ---- run ----
    run_spec <- function(sp) {
      d <- sp$d; m <- sp$m
      out <- list(method = m, data_label = d$label %||% d$name, data_name = d$name)
      prep <- prep_for(d$data, sp$map, sp$experimental)
      chk <- check_inputs(prep$data, m, prep$map)
      out$checks <- chk
      if (length(chk$errors)) {
        res(out); sens(NULL); nav_select("tabs", "Diagnostics"); return(invisible())
      }
      args <- build_args(m, prep$map, sp$options)
      extra <- sp$extra %||% list()
      for (n in setdiff(names(extra), names(args))) args[[n]] <- extra[[n]]
      if (course_mode() && isTRUE(args$boot) && args$n_boot > COURSE_MAX_BOOT) {
        args$n_boot <- COURSE_MAX_BOOT
        showNotification(sprintf("Course mode: the bootstrap uses %d replicates.", COURSE_MAX_BOOT), type = "message")
      }
      args0 <- if (isTRUE(sp$also_norecensor)) norecensor_args(m, args)
      out$args <- args; out$args0 <- args0
      out$script <- make_script(m, args, prep$map, d$code, prep$code, d$truth_code, args0 = args0)
      out$data <- prep$data; out$map <- prep$map; out$truth <- d$truth
      out$settings <- settings_list(d, m, sp$map, sp$options, sp$experimental, sp$also_norecensor)
      started(Sys.time())
      runner$invoke("job_analysis", list(method = m, data = prep$data, args = args, args0 = args0), function(v) {
        started(NULL)
        err <- if (is_job_error(v)) v$error else if (is_job_error(v$main)) v$main$error
        if (!is.null(err)) {
          out$error <- err; res(out); nav_select("tabs", "Diagnostics"); return(invisible())
        }
        out$fit <- v$main$fit; out$warnings <- v$main$warnings; out$seconds <- v$main$seconds
        if (!is.null(v$fit0)) {
          if (is_job_error(v$fit0)) out$fit0_error <- v$fit0$error else out$fit0 <- v$fit0$fit
        }
        out$itt <- tryCatch(itt_reference(m, prep$data, prep$map), error = function(e) NULL)
        out$ph <- tryCatch(ph_check(m, out$fit), error = function(e) NULL)
        h <- isolate(hist())
        out$run_id <- length(h) + 1L
        hist(utils::tail(c(h, list(history_entry(out, out$run_id))), 30))
        res(out); sens(NULL)
        nav_select("tabs", "Estimates")
      })
    }
    observeEvent(input$run, run_spec(spec_from_inputs()))
    observeEvent(input$cancel, runner$cancel())

    output$running_ui <- renderUI({
      st <- started()
      if (runner$running() && !is.null(st)) invalidateLater(1000)
      tagList(
        if (runner$running()) div(class = "small text-muted mt-2",
          if (!is.null(st)) sprintf("Running for %.0f s, in the background; the other tabs stay usable. ",
                                    as.numeric(difftime(Sys.time(), st, units = "secs")))
          else "Running in the background; the other tabs stay usable. ",
          actionLink(ns("cancel"), "Cancel", icon = icon("stop"), class = "text-danger")),
        if (!is.null(runner$note())) div(class = "small text-muted mt-2", runner$note()))
    })

    output$eta <- renderUI({
      d <- tryCatch(ds(), error = function(e) NULL); m <- input$method
      req(d, m %in% names(METHODS))
      e <- history_eta(hist(), m, d$name, isTRUE(input$opt_boot %||% TRUE), as.integer(input$opt_n_boot %||% 1000))
      if (!is.null(e)) div(class = "form-text small mt-1", bsicons::bs_icon("stopwatch", class = "me-1"), e)
    })

    # ---- results ----
    output$boxes <- renderUI({
      r <- res()
      if (is.null(r) || is.null(r$fit)) return(div(class = "text-muted small mb-2",
        "Choose the data, map the variables, and press Run analysis."))
      f <- r$fit
      boxes <- list(
        value_box(title = sprintf("%s hazard ratio", METHODS[[r$method]]$label),
                  value = sprintf("%s (%s, %s)", fmt(f$hr), fmt(f$hr_CI[1]), fmt(f$hr_CI[2])),
                  p(interval_label(f$hr_CI_type, r$method)), theme = "primary",
                  showcase = bsicons::bs_icon("bullseye")),
        if (!is.null(r$itt)) value_box(title = "ITT hazard ratio (unadjusted)",
                  value = sprintf("%s (%s, %s)", fmt(r$itt$hr), fmt(r$itt$lower), fmt(r$itt$upper)),
                  p(p_label(r$itt$p, "log-rank p")), theme = "secondary",
                  showcase = bsicons::bs_icon("people")),
        if (!is.null(r$truth)) value_box(title = "True hazard ratio (simulation)", value = fmt(r$truth),
                  p("without switching"), theme = "success", showcase = bsicons::bs_icon("check2-circle")))
      do.call(layout_columns, c(list(fill = FALSE), Filter(Negate(is.null), boxes)))
    })

    output$est <- renderTable({
      r <- res(); req(r$fit)
      t <- estimate_table(r$method, r$fit, r$itt %||% list(hr = NA, lower = NA, upper = NA, p = NA), r$truth)
      if (!is.null(r$fit0)) {
        f0 <- r$fit0
        t <- rbind(t[1:2, ], data.frame(
          Analysis = paste0(METHODS[[r$method]]$label, ", adjusted, no re-censoring"),
          `HR (95% CI)` = sprintf("%s (%s, %s)", fmt(f0$hr), fmt(f0$hr_CI[1]), fmt(f0$hr_CI[2])),
          p = fmt_p(f0$pvalue), Interval = f0$hr_CI_type %||% "", check.names = FALSE), t[-(1:2), , drop = FALSE])
      }
      t
    }, striped = TRUE, spacing = "s")

    output$story <- renderUI({
      r <- res(); req(r$fit)
      div(class = "alert story shadow-sm mb-3",
          narrative(r$method, r$fit, r$fit0, r$itt, r$truth, r$args))
    })

    plot_rows <- reactive({ r <- res(); req(r$fit); result_rows(r$method, r$fit, r$fit0, r$itt) })
    output$est_plot <- renderPlot({
      r <- res(); req(r$fit)
      estimate_plot(plot_rows(), r$truth)
    }, height = function() {
      r <- res()
      if (is.null(r) || is.null(r$fit)) 1 else 70 + 66 * nrow(result_rows(r$method, r$fit, r$fit0, r$itt))
    }, res = 96)

    output$status <- renderUI({
      r <- res(); req(r$fit)
      status_table_ui(rbind(status_rows(r$method, r$fit, r$args, r$checks$stats %||% list(), r$seconds), ph_status_row(r$ph)))
    })

    output$run_note <- renderUI({
      r <- res(); req(r$fit)
      tagList(
        if (length(r$warnings)) div(class = "alert alert-warning small",
          strong("Warnings from trtswitch: "), paste(r$warnings, collapse = " | ")),
        if (!is.null(r$fit0_error)) div(class = "alert alert-warning small",
          "The run without re-censoring failed: ", r$fit0_error),
        if (!isTRUE(r$args$boot)) div(class = "alert alert-info small",
          "No bootstrap: this interval treats the estimated parameter as known, or uses the ITT p-value, and is too narrow. Tick the bootstrap option for the interval to report."))
    })

    report_button <- function(id) downloadButton(ns(id), "Download the report (HTML)", class = "btn-sm btn-outline-primary")
    output$report_ui <- renderUI({
      r <- res(); req(r$fit)
      div(class = "d-flex flex-wrap gap-2 align-items-center mt-2", report_button("report"),
          span(class = "small text-muted", "One self-contained file: summary, plots, tables, flags, summary(fit), sensitivity analyses if run, the script and the session information."))
    })
    output$report_button_code <- renderUI({ r <- res(); req(r$fit); report_button("report_code") })
    report_handler <- function() downloadHandler(
      filename = function() sprintf("trtswitch_report_%s_%s.html", res()$method %||% "analysis", format(Sys.Date(), "%Y%m%d")),
      content = function(file) write_report(file, res(), if (is.null(sens()$rows)) NULL else sens()))
    output$report <- report_handler()
    output$report_code <- report_handler()

    plots <- reactive({ r <- res(); req(r$fit); fit_plots(r$fit) })
    overlay <- reactive({
      r <- res(); req(r$fit)
      tryCatch(km_overlay_data(r$method, r$fit, r$data, r$map), error = function(e) NULL)
    })
    output$plot_overlay <- renderPlot(km_overlay_plot(overlay()), res = 96)
    output$plots <- renderUI({
      ps <- plots()
      r <- res()
      top <- if (!is.null(overlay())) card(
        card_header("What the adjustment did to the curves",
                    span(class = "text-muted small", " dashed: observed; solid: adjusted. An arm without switching shows its observed curve only.")),
        plotOutput(ns("plot_overlay"), height = 380), plot_downloads_ui(ns, "dl_overlay"))
      else if (identical(r$method, "msm")) div(class = "alert alert-light border small",
        "MSM models the switch as a time-varying treatment, so there is no single adjusted curve for the control arm; see the weights and the outcome model below.")
      boot <- if (isTRUE(r$args$boot) && !is.null(boot_plot(r$fit))) card(
        card_header("Bootstrap distribution of the hazard ratio", help_icon("bootstrap_dist")),
        plotOutput(ns("plot_boot"), height = 300), plot_downloads_ui(ns, "dl_boot"))
      ph <- if (!is.null(r$ph)) card(
        card_header("Proportional hazards of the adjusted analysis", help_icon("ph")),
        p(class = "small mb-1", sprintf("Scaled Schoenfeld residuals for treatment: %s; global test: %s (%s).",
                                       p_label(r$ph$p_treated), p_label(r$ph$p_global), r$ph$engine)),
        plotOutput(ns("plot_ph"), height = 300), plot_downloads_ui(ns, "dl_ph"))
      tagList(top, boot, ph,
        if (!length(ps)) p("No plots returned for this fit.")
        else lapply(names(ps), function(nm) card(
          card_header(PLOT_TITLES[[nm]] %||% nm, span(class = "text-muted small", sprintf(" plot(fit)$%s", nm))),
          plotOutput(ns(paste0("plot_", nm)), height = 380))))
    })
    output$plot_boot <- renderPlot({ r <- res(); req(r$fit); boot_plot(r$fit) }, res = 96)
    output$plot_ph <- renderPlot({ r <- res(); req(r$ph); ph_plot(r$ph) }, res = 96)
    register_plot_downloads(output, "dl_est", function() { r <- res(); estimate_plot(result_rows(r$method, r$fit, r$fit0, r$itt), r$truth) },
                            width = 8, height = function() { r <- res(); 1 + 0.75 * nrow(result_rows(r$method, r$fit, r$fit0, r$itt)) },
                            name = "before_after")
    register_plot_downloads(output, "dl_overlay", function() km_overlay_plot(overlay()), width = 8, height = 5, name = "km_curves")
    register_plot_downloads(output, "dl_boot", function() boot_plot(res()$fit), width = 8, height = 4, name = "bootstrap")
    register_plot_downloads(output, "dl_ph", function() { ph_plot(res()$ph); NULL }, width = 8, height = 4, name = "proportional_hazards")
    output$est_plot_dl <- renderUI({ req(res()$fit); plot_downloads_ui(ns, "dl_est") })
    output$est_tab_dl <- renderUI({ req(res()$fit); table_downloads_ui(ns, "dl_esttab") })
    register_table_downloads(output, "dl_esttab", function() {
      r <- res()
      t <- estimate_table(r$method, r$fit, r$itt %||% list(hr = NA, lower = NA, upper = NA, p = NA), r$truth)
      if (!is.null(r$fit0)) t <- rbind(t[1:2, ], data.frame(Analysis = paste0(METHODS[[r$method]]$label, ", adjusted, no re-censoring"),
        `HR (95% CI)` = ci_text(r$fit0$hr, r$fit0$hr_CI[1], r$fit0$hr_CI[2]), p = fmt_p(r$fit0$pvalue),
        Interval = r$fit0$hr_CI_type %||% "", check.names = FALSE), t[-(1:2), , drop = FALSE])
      t
    }, name = "estimates")

    # ---- history ----
    output$history_ui <- renderUI({
      h <- hist()
      if (!length(h)) return(p(class = "text-muted small", "No runs yet."))
      ids <- vapply(h, function(e) e$id, 0L)
      tagList(
        tableOutput(ns("history_table")),
        div(class = "row g-2 align-items-end",
          div(class = "col-md-7", checkboxGroupInput(ns("hist_pick"), "Show side by side", choices = stats::setNames(ids, paste("Run", ids)),
                                                     selected = utils::tail(ids, 3), inline = TRUE)),
          div(class = "col-md-5 d-flex gap-2 align-items-end",
            selectInput(ns("hist_restore"), "Restore the settings of", choices = stats::setNames(ids, paste("Run", ids)), selected = max(ids)),
            actionButton(ns("hist_restore_go"), "Restore", icon = icon("rotate-left"), class = "btn-sm btn-outline-primary mb-3"))),
        plotOutput(ns("history_plot"), height = "auto"))
    })
    output$history_table <- renderTable(history_table(hist()), striped = TRUE, spacing = "xs")
    picked <- reactive({ h <- hist(); ids <- as.integer(input$hist_pick %||% integer()); Filter(function(e) e$id %in% ids, h) })
    output$history_plot <- renderPlot({ h <- picked(); req(length(h)); estimate_plot(history_plot_rows(h)) },
      height = function() { n <- length(picked()); if (!n) 1 else 70 + 58 * n }, res = 96)
    observeEvent(input$hist_restore_go, {
      h <- Filter(function(e) e$id == as.integer(input$hist_restore), hist())
      req(length(h))
      e <- h[[1]]; d <- ds()
      if (!identical(e$data_name, d$name)) {
        showNotification(sprintf("Run %d used other data (%s). Load those data first.", e$id, e$data), type = "warning"); return()
      }
      override(list(data_name = d$name, method = e$method, preset = settings_preset(e$settings)))
      target(e$method); updateSelectInput(session, "method", selected = e$method)
      updateCheckboxInput(session, "also_norecensor", value = isTRUE(e$settings$also_norecensor))
      showNotification(sprintf("The settings of run %d are back in the sidebar.", e$id), type = "message")
    })
    observe({
      ps <- plots()
      for (nm in names(ps)) local({
        n <- nm
        output[[paste0("plot_", n)]] <- renderPlot(ps[[n]], res = 96)
      })
    })

    output$summary <- renderText({
      r <- res(); req(r$fit)
      paste(summary_text(r$fit), collapse = "\n")
    })
    output$summary_ui <- renderUI({
      r <- res(); req(r$fit)
      tryCatch(div(class = "summary-view", summary_ui(r$fit)),
               error = function(e) div(class = "alert alert-warning small",
                                       "The formatted view failed; the plain text below is complete. ", conditionMessage(e)))
    })

    output$checks <- renderUI({
      r <- res()
      if (is.null(r)) return(p(class = "text-muted", "Run an analysis to see the checks."))
      ch <- r$checks
      li <- function(x) tags$ul(lapply(x, tags$li))
      tagList(
        if (length(ch$errors)) div(class = "alert alert-danger", strong("Fix before running:"), li(ch$errors)),
        if (!is.null(r$error)) div(class = "alert alert-danger", strong("trtswitch stopped with an error: "), r$error),
        if (length(ch$warnings)) div(class = "alert alert-warning", strong("Check:"), li(ch$warnings)),
        if (length(ch$info)) div(class = "alert alert-light", strong("Data summary:"), li(ch$info)))
    })

    output$code <- renderText({
      r <- res(); req(r$script)
      paste(r$script, collapse = "\n")
    })

    output$download_code <- downloadHandler(
      filename = function() sprintf("trtswitch_%s_%s.R", res()$method %||% "analysis", format(Sys.Date(), "%Y%m%d")),
      content = function(file) writeLines(res()$script, file))

    # ---- methods and results text ----
    wu <- reactive({ r <- res(); req(r$fit); writeup(r) })
    output$writeup_ui <- renderUI({
      r <- res()
      if (is.null(r$fit)) return(p(class = "text-muted small mb-0", "Run an analysis to see the text."))
      w <- tryCatch(wu(), error = function(e) NULL)
      if (is.null(w)) return(div(class = "alert alert-warning small mb-0", "The text could not be written for this run."))
      div(id = ns("writeup_text"), class = "writeup",
          h6("Methods"), p(class = "small", w$methods),
          h6("Results"), p(class = "small mb-0", w$results))
    })
    word_ok <- nzchar(system.file(package = "officer"))
    output$writeup_dl <- renderUI({
      req(res()$fit)
      downloadButton(ns("download_writeup"), if (word_ok) "Download the text (Word)" else "Download the text (.txt)",
                     class = "btn-sm btn-outline-primary")
    })
    output$download_writeup <- downloadHandler(
      filename = function() sprintf("trtswitch_%s_methods_results_%s.%s", res()$method %||% "analysis",
                                    format(Sys.Date(), "%Y%m%d"), if (word_ok) "docx" else "txt"),
      content = function(file) if (word_ok) write_writeup_docx(file, wu()) else writeLines(writeup_plain(wu()), file))

    output$share_ui <- renderUI({
      d <- ds(); req(d$key, is.null(d$steps))
      url <- share_link(session$clientData, d$key, input$method)
      div(class = "mb-2",
          tags$label(class = "form-label small text-muted mb-1", "A link that opens this example with this method and runs it:"),
          tags$input(type = "text", class = "form-control form-control-sm font-monospace", readonly = NA, value = url,
                     onclick = "this.select()"))
    })

    # ---- sensitivity ----
    observeEvent(input$sens_run, {
      r <- res()
      if (is.null(r$fit)) { showNotification("Run the analysis first.", type = "warning"); return() }
      sens_runner$invoke("run_sensitivity", list(method = r$method, data = r$data, args = r$args, boot = isTRUE(input$sens_boot)),
                         function(v) sens(if (is_job_error(v)) list(error = v$error) else v))
    })
    observeEvent(input$sens_cancel, sens_runner$cancel())
    output$sens_ui <- renderUI({
      s <- sens()
      tagList(
        if (sens_runner$running()) div(class = "small text-muted mb-2", "Running in the background. ",
          actionLink(ns("sens_cancel"), "Cancel", icon = icon("stop"), class = "text-danger")),
        if (!is.null(sens_runner$note())) div(class = "small text-muted mb-2", sens_runner$note()),
        if (is.null(s)) p(class = "text-muted small", if (is.null(res()$fit)) "Run the analysis first." else "Not run yet.")
        else if (!is.null(s$error)) div(class = "alert alert-danger small", s$error)
        else tagList(
          div(class = "alert story shadow-sm mb-3", sensitivity_story(s)),
          plotOutput(ns("sens_plot"), height = "auto"),
          tableOutput(ns("sens_table")),
          tags$details(tags$summary(class = "small text-muted", "The calls"),
                       tags$pre(class = "small", paste(s$calls, collapse = "\n")))))
    })
    output$sens_plot <- renderPlot({
      s <- sens(); req(s$rows)
      estimate_plot(sensitivity_plot_rows(s, res()$itt))
    }, height = function() { s <- sens(); if (is.null(s$rows)) 1 else 70 + 58 * (nrow(s$rows) + 1) }, res = 96)
    output$sens_table <- renderTable({ s <- sens(); req(s$rows); sensitivity_table(s) }, striped = TRUE, spacing = "s")

    # ---- settings ----
    output$save_settings <- downloadHandler(
      filename = function() sprintf("trtswitch_settings_%s_%s.json", input$method, format(Sys.Date(), "%Y%m%d")),
      content = function(file) {
        sp <- spec_from_inputs()
        writeLines(settings_json(settings_list(sp$d, sp$m, sp$map, sp$options, sp$experimental, sp$also_norecensor)), file)
      })
    observeEvent(input$load_settings, {
      s <- tryCatch(read_settings(input$load_settings$datapath),
                    error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
      if (is.null(s)) return()
      if (identical(s$data$source, "example")) {
        request(list(example = s$data$example, method = s$method, settings = s, go = "analysis", nonce = stats::runif(1)))
      } else {
        d <- ds()
        if (!identical(s$data$name, d$name)) showNotification(sprintf(
          "These settings were saved for %s; the current data is %s. Columns that are not in these data are left empty.",
          s$data$name, d$name %||% "none"), type = "warning", duration = 10)
        override(list(data_name = d$name, method = s$method, preset = settings_preset(s)))
        target(s$method); updateSelectInput(session, "method", selected = s$method)
        updateCheckboxInput(session, "also_norecensor", value = isTRUE(s$also_norecensor))
      }
    })

    res
  })
}

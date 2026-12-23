# Compare methods tab: the applicable methods on one trial, side by side, with
# the ITT reference and, for simulated data, the truth. Each method runs from
# its validated preset; only the inference settings are set here, so that all
# intervals are comparable.

COMPARE_SETS <- list(
  sim = list(
    label = "tsegestsim: simulated trial with known truth (all six methods)",
    description = paste("One simulated trial (seed 2000), one row per patient for RPSFTM, IPE and simple two-stage,",
                        "and counting-process data for two-stage g-estimation, IPCW and MSM. ITT is diluted by",
                        "switching; the true hazard ratio without switching is known."),
    itt = c(example = "sim_subject", method = "rpsftm"),
    methods = c(rpsftm = "sim_subject", ipe = "sim_subject", tsesimp = "sim_subject",
                tsegest = "sim_panel", ipcw = "sim_panel", msm = "sim_panel")),
  shilong = list(
    label = "SHIVA01: switching in both arms (simple two-stage, IPCW)",
    description = paste("Real data with switching in both arms. The trial was negative, so compare the intervals",
                        "rather than the estimates. IPE is left out: it does not converge on these data (see the ipe vignette)."),
    itt = c(example = "shilong", method = "tsesimp"),
    methods = c(tsesimp = "shilong", ipcw = "vig_ipcw_shilong")),
  immdef = list(
    label = "immdef: Concorde-type trial (RPSFTM, IPE)",
    description = "The two methods that rest on the common treatment effect, on the immdef data.",
    itt = c(example = "immdef", method = "rpsftm"),
    methods = c(rpsftm = "immdef", ipe = "immdef"))
)

compare_choices <- function() c(stats::setNames(names(COMPARE_SETS), vapply(COMPARE_SETS, `[[`, "", "label")),
                                 "Your data: the current Data tab, with the variables mapped on the Analysis tab" = "current")

# Which methods can run on the current data, and with which variables: the
# example's preset where there is one, otherwise the variables mapped on the
# Analysis tab (`shared`: list(data_name, map, experimental)). Returns the
# specs, and the methods left out with the reason.
compare_specs <- function(d, shared = NULL) {
  feas <- d$screen$feasibility
  specs <- list(); skipped <- list()
  for (m in names(METHODS)) {
    pr <- if (!is.null(d$key)) EXAMPLES[[d$key]]$presets[[m]]
    if (!is.null(pr)) {
      specs[[m]] <- list(map = lapply(stats::setNames(METHODS[[m]]$roles, METHODS[[m]]$roles), function(r) pr$map[[r]] %||% ""),
                         experimental = pr$experimental, options = pr$options, source = "preset")
      next
    }
    if (!is.null(feas) && identical(feas$status[feas$method == m], "no")) {
      skipped[[m]] <- feas$reason[feas$method == m]; next
    }
    map0 <- if (!is.null(shared) && identical(shared$data_name, d$name)) shared$map else list()
    map <- lapply(stats::setNames(METHODS[[m]]$roles, METHODS[[m]]$roles), function(r) map0[[r]] %||% "")
    miss <- setdiff(METHODS[[m]]$required, names(Filter(nonempty, map)))
    if (length(miss)) { skipped[[m]] <- paste0("Not mapped on the Analysis tab: ", paste(miss, collapse = ", "), "."); next }
    specs[[m]] <- list(map = map, experimental = shared$experimental %||% "1", options = list(), source = "mapping")
  }
  list(specs = specs, skipped = skipped)
}

# job: the applicable methods on the current data
run_compare_data <- function(data, data_code, label, specs, truth = NULL, truth_code = NULL, boot = TRUE, n_boot = 500L, seed = 314159L) {
  infer <- if (boot) list(boot = TRUE, n_boot = n_boot, seed = seed) else list(boot = FALSE)
  rows <- list(); fits <- list(); calls <- character(); prep_code <- character(); itt <- NULL
  for (m in names(specs)) {
    sp <- specs[[m]]
    p <- prepare_data(data, sp$map, sp$experimental)
    prep_code <- union(prep_code, p$code)
    args <- build_args(m, p$map, modifyList(option_defaults(m), modifyList(sp$options %||% list(), infer)))
    chk <- check_inputs(p$data, m, p$map)
    if (length(chk$errors)) {
      rows[[m]] <- data.frame(method = m, hr = NA, lo = NA, hi = NA, type = "", seconds = NA,
                              flags = paste("Not run:", paste(chk$errors, collapse = " ")), stringsAsFactors = FALSE)
      next
    }
    calls <- c(calls, call_code(m, args, var = paste0("fit_", m)))
    r <- tryCatch(run_method(m, p$data, args), error = function(e) e)
    if (inherits(r, "error")) {
      rows[[m]] <- data.frame(method = m, hr = NA, lo = NA, hi = NA, type = "", seconds = NA,
                              flags = paste("Error:", conditionMessage(r)), stringsAsFactors = FALSE)
      next
    }
    f <- r$fit; fits[[m]] <- f
    if (is.null(itt)) itt <- tryCatch(itt_reference(m, p$data, p$map), error = function(e) NULL)
    st <- status_rows(m, f, args, chk$stats %||% list(), r$seconds)
    flagged <- st$Item[st$Status != "ok"]
    rows[[m]] <- data.frame(method = m, hr = f$hr, lo = f$hr_CI[1], hi = f$hr_CI[2], type = f$hr_CI_type, seconds = r$seconds,
                            flags = if (length(flagged)) paste("Check:", paste(flagged, collapse = "; ")) else "",
                            stringsAsFactors = FALSE)
  }
  ms <- names(fits)
  script <- c(sprintf("# Compare methods on %s; trtswitch %s; generated by the trtswitch Shiny app on %s", label,
                      utils::packageVersion("trtswitch"), format(Sys.Date())),
              "library(trtswitch)", "library(survival)", "", "# ---- data ----", data_code, prep_code, "",
              "# ---- the methods ----", calls,
              if (length(ms)) c("", "results <- data.frame(",
                sprintf("  method = c(%s),", paste0('"', ms, '"', collapse = ", ")),
                sprintf("  hr = c(%s),", paste0("fit_", ms, "$hr", collapse = ", ")),
                sprintf("  lower = c(%s),", paste0("fit_", ms, "$hr_CI[1]", collapse = ", ")),
                sprintf("  upper = c(%s))", paste0("fit_", ms, "$hr_CI[2]", collapse = ", ")), "results"),
              if (!is.null(truth_code)) c("", sprintf("%s   # true hazard ratio without switching", truth_code)))
  list(rows = do.call(rbind, rows), fits = fits, itt = itt %||% list(hr = NA, lower = NA, upper = NA, p = NA),
       truth = truth, script = script, set = "current")
}

# Run one comparison. `progress(i, n, label)` is called before each method.
run_compare <- function(set_key, boot = TRUE, n_boot = 500, seed = 314159, progress = NULL) {
  set <- COMPARE_SETS[[set_key]]
  cache <- list()
  get_ex <- function(k) { if (is.null(cache[[k]])) cache[[k]] <<- load_example(k); cache[[k]] }
  prep_for <- function(key, method) {
    pr <- EXAMPLES[[key]]$presets[[method]]
    map <- lapply(stats::setNames(METHODS[[method]]$roles, METHODS[[method]]$roles), function(r) pr$map[[r]] %||% "")
    p <- prepare_data(get_ex(key)$data, map, pr$experimental)
    c(p, list(preset = pr))
  }
  infer <- if (boot) list(boot = TRUE, n_boot = n_boot, seed = seed) else list(boot = FALSE)
  rows <- list(); fits <- list(); calls <- character(); data_keys <- character(); prep_code <- list()
  ms <- names(set$methods)
  for (i in seq_along(ms)) {
    m <- ms[i]; key <- set$methods[[m]]
    if (!is.null(progress)) progress(i, length(ms), METHODS[[m]]$label)
    p <- prep_for(key, m)
    args <- build_args(m, p$map, modifyList(option_defaults(m), modifyList(p$preset$options, infer)))
    if (!key %in% data_keys) { data_keys <- c(data_keys, key); prep_code[[key]] <- p$code }
    calls <- c(calls, call_code(m, args, data_var = paste0("data_", key), var = paste0("fit_", m)))
    r <- tryCatch(run_method(m, p$data, args), error = function(e) e)
    if (inherits(r, "error")) {
      rows[[m]] <- data.frame(method = m, hr = NA, lo = NA, hi = NA, type = "", seconds = NA,
                              flags = paste("Error:", conditionMessage(r)), stringsAsFactors = FALSE)
      next
    }
    f <- r$fit; fits[[m]] <- f
    st <- status_rows(m, f, args, check_inputs(p$data, m, p$map)$stats %||% list(), r$seconds)
    flagged <- st$Item[st$Status != "ok"]
    rows[[m]] <- data.frame(method = m, hr = f$hr, lo = f$hr_CI[1], hi = f$hr_CI[2], type = f$hr_CI_type,
                            seconds = r$seconds,
                            flags = if (length(flagged)) paste("Check:", paste(flagged, collapse = "; ")) else "",
                            stringsAsFactors = FALSE)
  }
  ip <- prep_for(set$itt[["example"]], set$itt[["method"]])
  itt <- itt_reference(set$itt[["method"]], ip$data, ip$map)
  truth <- get_ex(set$itt[["example"]])$truth

  script <- c(
    sprintf("# Compare methods: %s; trtswitch %s; generated by the trtswitch Shiny app on %s",
            set$label, utils::packageVersion("trtswitch"), format(Sys.Date())),
    "library(trtswitch)", "library(survival)")
  for (k in data_keys) script <- c(script, "", sprintf("# ---- data: %s ----", EXAMPLES[[k]]$label),
                                   EXAMPLES[[k]]$code, sprintf("data_%s <- data", k),
                                   gsub("data$", paste0("data_", k, "$"), prep_code[[k]], fixed = TRUE))
  script <- c(script, "", "# ---- the methods ----", calls, "",
              "# ---- ITT reference ----", itt_code(set$itt[["method"]], ip$map, data_var = paste0("data_", set$itt[["example"]])),
              "", "results <- data.frame(",
              sprintf("  method = c(%s),", paste0('"', ms, '"', collapse = ", ")),
              sprintf("  hr = c(%s),", paste0("fit_", ms, "$hr", collapse = ", ")),
              sprintf("  lower = c(%s),", paste0("fit_", ms, "$hr_CI[1]", collapse = ", ")),
              sprintf("  upper = c(%s))", paste0("fit_", ms, "$hr_CI[2]", collapse = ", ")),
              "results",
              if (!is.null(truth)) c("", "sim$sumstat$simtrue_cox_hr   # true hazard ratio without switching"))
  list(rows = do.call(rbind, rows), fits = fits, itt = itt, truth = truth, script = script, set = set_key)
}

compare_plot_rows <- function(cmp) {
  r <- cmp$rows
  out <- data.frame(label = sprintf("ITT, unadjusted\n%s", ci_text(cmp$itt$hr, cmp$itt$lower, cmp$itt$upper)),
                    hr = cmp$itt$hr, lo = cmp$itt$lower, hi = cmp$itt$upper, role = "itt", stringsAsFactors = FALSE)
  rbind(out, data.frame(
    label = sprintf("%s\n%s", vapply(r$method, function(m) METHODS[[m]]$label, ""), ci_text(r$hr, r$lo, r$hi)),
    hr = r$hr, lo = r$lo, hi = r$hi, role = "method", stringsAsFactors = FALSE))
}

compareUI <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      id = ns("side"), width = 360,
      selectInput(ns("set"), "Trial", choices = compare_choices()),
      uiOutput(ns("set_text")),
      checkboxInput(ns("boot"), "Bootstrap every method (recommended)", TRUE),
      conditionalPanel(sprintf("input['%s']", ns("boot")),
        numericInput(ns("n_boot"), "Bootstrap replicates", 500, min = 100, step = 100),
        numericInput(ns("seed"), "Seed", 314159, step = 1)),
      input_task_button(ns("run"), "Compare", icon = icon("play"), label_busy = "Running...", class = "btn-primary w-100"),
      uiOutput(ns("running_ui")),
      helpText("Each method uses its preset for these data, as on the Analysis tab; only the bootstrap settings are set here.",
               "For your data: the example's preset where there is one, otherwise the variables you mapped on the Analysis tab.")),
    navset_card_tab(
      id = ns("ctabs"),
      nav_panel("Compare results",
        uiOutput(ns("story")),
        div(class = "small text-muted", "Hazard ratios, side by side"),
        plotOutput(ns("plot"), height = "auto"),
        tableOutput(ns("table")),
        uiOutput(ns("download_ui"))),
      nav_panel("Methods at a glance", methods_glance_ui()))
  )
}

compareServer <- function(id, ds = reactive(NULL), shared = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    res <- reactiveVal(NULL)
    runner <- job_runner("Comparing methods")
    if (runner$async) bind_task_button(runner$task, "run")
    current <- reactive({
      d <- tryCatch(ds(), error = function(e) NULL)
      if (is.null(d)) NULL else c(compare_specs(d, shared()), list(d = d))
    })
    output$set_text <- renderUI({
      if (!identical(input$set, "current")) return(p(class = "small text-muted", COMPARE_SETS[[input$set]]$description))
      cu <- current()
      if (is.null(cu)) return(p(class = "small text-muted", "Choose the data on the Data tab first."))
      tagList(
        p(class = "small mb-1", strong(cu$d$label %||% cu$d$name), ": ",
          if (length(cu$specs)) paste(vapply(names(cu$specs), function(m) sprintf("%s (%s)", METHODS[[m]]$label,
                                             if (cu$specs[[m]]$source == "preset") "preset" else "your mapping"), ""), collapse = ", ")
          else "no method can run yet."),
        if (length(cu$skipped)) tags$ul(class = "small text-muted ps-3", lapply(names(cu$skipped), function(m)
          tags$li(strong(METHODS[[m]]$label), ": ", cu$skipped[[m]]))))
    })

    observeEvent(input$run, {
      boot <- isTRUE(input$boot); n_boot <- as.integer(input$n_boot %||% 500); seed <- as.integer(input$seed %||% 314159)
      done <- function(v) {
        if (is_job_error(v)) showNotification(paste("The comparison stopped:", v$error), type = "error", duration = 10)
        else { res(v); nav_select("ctabs", "Compare results") }
      }
      if (identical(input$set, "current")) {
        cu <- current()
        if (is.null(cu) || !length(cu$specs)) {
          showNotification("No method can run on the current data yet: map the variables on the Analysis tab.", type = "warning")
          return()
        }
        runner$invoke("run_compare_data", list(data = cu$d$data, data_code = cu$d$code, label = cu$d$label %||% cu$d$name,
                                               specs = cu$specs, truth = cu$d$truth, truth_code = cu$d$truth_code,
                                               boot = boot, n_boot = n_boot, seed = seed), done)
      } else {
        runner$invoke("run_compare", list(set_key = input$set, boot = boot, n_boot = n_boot, seed = seed), done)
      }
    })
    observeEvent(input$cancel, runner$cancel())
    # the table of Methods at a glance needs the full width; the controls belong to Compare results
    observeEvent(input$ctabs, toggle_sidebar("side", open = !identical(input$ctabs, "Methods at a glance")),
                 ignoreInit = TRUE)
    output$running_ui <- renderUI(tagList(
      if (runner$running()) div(class = "small text-muted mt-2", "Running in the background. ",
        actionLink(ns("cancel"), "Cancel", icon = icon("stop"), class = "text-danger")),
      if (!is.null(runner$note())) div(class = "small text-muted mt-2", runner$note())))

    output$story <- renderUI({
      cmp <- res()
      if (is.null(cmp)) return(p(class = "text-muted small",
        "Choose a trial and press Compare. How the six methods differ is under Methods at a glance."))
      s <- compare_summary_text(cmp$rows, cmp$itt$hr, cmp$truth)
      if (is.null(s)) return(div(class = "alert alert-warning small", "No method returned an estimate."))
      if (!is.null(cmp$truth)) s <- paste(s, "Every method should land near the true hazard ratio, while ITT is diluted toward 1.")
      div(class = "alert story shadow-sm mb-3", s)
    })

    rows <- reactive({ cmp <- res(); req(cmp); compare_plot_rows(cmp) })
    output$plot <- renderPlot(estimate_plot(rows(), res()$truth),
                              height = function() if (is.null(res())) 1 else 70 + 58 * nrow(rows()), res = 96)

    output$table <- renderTable({
      cmp <- res(); req(cmp)
      r <- cmp$rows
      data.frame(Method = vapply(r$method, function(m) METHODS[[m]]$label, ""),
                 `HR (95% CI)` = ci_text(r$hr, r$lo, r$hi),
                 Interval = vapply(seq_len(nrow(r)), function(i) interval_label(r$type[i], r$method[i]), ""),
                 `Rests on` = vapply(r$method, function(m) METHODS[[m]]$assumption, ""),
                 Flags = r$flags, Seconds = sprintf("%.1f", r$seconds), check.names = FALSE)
    }, striped = TRUE, spacing = "s")

    output$download_ui <- renderUI({ req(res()); downloadButton(ns("download"), "Download the R script", class = "btn-sm btn-outline-primary") })
    output$download <- downloadHandler(
      filename = function() sprintf("trtswitch_compare_%s_%s.R", res()$set %||% "methods", format(Sys.Date(), "%Y%m%d")),
      content = function(file) writeLines(res()$script, file))

    res
  })
}

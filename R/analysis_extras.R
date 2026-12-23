# Pieces of the Analysis tab kept apart from the module: the key options of
# the simple view, the expert panel of every other trtswitch argument, plot
# and table downloads, the run history, and the app-wide settings.

# ---- app settings: options(trtswitch_app.<name>) or TRTSWITCH_APP_<NAME> ----
app_setting <- function(name, default) {
  v <- getOption(paste0("trtswitch_app.", name))
  if (!is.null(v)) return(v)
  e <- Sys.getenv(toupper(paste0("TRTSWITCH_APP_", name)), "")
  if (!nzchar(e)) return(default)
  if (is.logical(default)) return(toupper(e) %in% c("TRUE", "1", "YES"))
  if (is.numeric(default)) return(as.numeric(e))
  e
}
allow_upload <- function() isTRUE(app_setting("allow_upload", TRUE))

# where uploaded data go, beside every upload field
UPLOAD_NOTE <- paste(
  "Uploaded files stay in your session (online, on a Posit Connect Cloud server) and are deleted when it ends.",
  "To keep your data on your computer, run the app locally (see Learn, Methods and references).")
upload_note <- function() div(class = "form-text small mb-2", bsicons::bs_icon("shield-lock", class = "me-1"), UPLOAD_NOTE)
course_mode <- function() isTRUE(app_setting("course_mode", FALSE))
COURSE_N_BOOT <- 200L
COURSE_MAX_BOOT <- 500L

# ---- simple view: the options that change the result most ----
KEY_GROUPS <- c("Re-censoring", "Inference")
KEY_OPTIONS <- c("psi_test", "aft_dist", "swtrt_control_only", "stabilized_weights", "trunc", "logistic_switching_model", "offset",
                 "treat_modifier")
option_is_key <- function(o) o$group %in% KEY_GROUPS || o$name %in% KEY_OPTIONS

# ---- expert: every other argument of the trtswitch function ----
EXPERT_EXCLUDE <- c("data", "...")

expert_args <- function(method) {
  m <- METHODS[[method]]
  f <- formals(getExportedValue("trtswitch", m$fn))
  nm <- setdiff(names(f), c(EXPERT_EXCLUDE, m$roles, names(method_options(method))))
  out <- list()
  for (n in nm) {
    d <- tryCatch(eval(f[[n]]), error = function(e) NULL)
    if (is.logical(d) && length(d) == 1) out[[n]] <- list(name = n, type = "logical", default = d)
    else if (is.numeric(d) && length(d) == 1) out[[n]] <- list(name = n, type = "numeric", default = d)
    else if (is.character(d) && length(d) > 1) out[[n]] <- list(name = n, type = "select", default = d[1], choices = d)
    else if (is.character(d) && length(d) == 1) out[[n]] <- list(name = n, type = "text", default = d)
  }
  out
}

expert_input <- function(ns, a) {
  id <- ns(paste0("xarg_", a$name))
  switch(a$type,
    logical = checkboxInput(id, code(a$name), a$default),
    numeric = numericInput(id, code(a$name), a$default),
    select = selectInput(id, code(a$name), a$choices, a$default),
    text = textInput(id, code(a$name), a$default))
}

# values that differ from the package default; `get` reads an input
expert_values <- function(method, get) {
  out <- list()
  for (a in expert_args(method)) {
    v <- get(paste0("xarg_", a$name))
    if (is.null(v)) next
    if (a$type == "numeric") { v <- suppressWarnings(as.numeric(v)); if (is.na(v)) next }
    if (!isTRUE(all.equal(v, a$default, check.attributes = FALSE))) out[[a$name]] <- v
  }
  out
}

# ---- downloads ----
plot_downloads_ui <- function(ns, id) {
  div(class = "btn-group btn-group-sm mt-1 mb-2 align-self-start", role = "group", `aria-label` = "Download the plot",
      downloadButton(ns(paste0(id, "_png")), "PNG", class = "btn-outline-secondary btn-sm"),
      downloadButton(ns(paste0(id, "_svg")), "SVG", class = "btn-outline-secondary btn-sm"),
      downloadButton(ns(paste0(id, "_pdf")), "PDF", class = "btn-outline-secondary btn-sm"))
}

# `draw()` returns a ggplot, or draws with base graphics and returns NULL
register_plot_downloads <- function(output, id, draw, width = 8, height = 5, name = id) {
  dev <- list(png = function(f, h) grDevices::png(f, width = width, height = h, units = "in", res = 200),
              svg = function(f, h) grDevices::svg(f, width = width, height = h),
              pdf = function(f, h) grDevices::pdf(f, width = width, height = h))
  for (ext in names(dev)) local({
    e <- ext
    output[[paste0(id, "_", e)]] <- downloadHandler(
      filename = function() sprintf("trtswitch_%s_%s.%s", name, format(Sys.Date(), "%Y%m%d"), e),
      content = function(file) {
        h <- if (is.function(height)) height() else height
        dev[[e]](file, h)
        on.exit(grDevices::dev.off())
        p <- draw()
        if (inherits(p, "ggplot")) print(p)
      })
  })
}

table_downloads_ui <- function(ns, id) {
  div(class = "btn-group btn-group-sm mt-1 mb-2 align-self-start", role = "group", `aria-label` = "Download the table",
      downloadButton(ns(paste0(id, "_csv")), "CSV", class = "btn-outline-secondary btn-sm"),
      downloadButton(ns(paste0(id, "_docx")), "Word", class = "btn-outline-secondary btn-sm"))
}

register_table_downloads <- function(output, id, get, name = id) {
  output[[paste0(id, "_csv")]] <- downloadHandler(
    filename = function() sprintf("trtswitch_%s_%s.csv", name, format(Sys.Date(), "%Y%m%d")),
    content = function(file) utils::write.csv(get(), file, row.names = FALSE))
  output[[paste0(id, "_docx")]] <- downloadHandler(
    filename = function() sprintf("trtswitch_%s_%s.docx", name, format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      if (!requireNamespace("officer", quietly = TRUE)) stop("The officer package is needed for Word tables.")
      d <- officer::body_add_table(officer::read_docx(), get(), style = "table_template")
      print(d, target = file)
    })
}

# ---- run history ----
history_entry <- function(r, id) {
  f <- r$fit
  list(id = id, when = format(Sys.time(), "%H:%M:%S"), method = r$method, data = r$data_label %||% r$data_name,
       data_name = r$data_name, hr = f$hr, lo = f$hr_CI[1], hi = f$hr_CI[2], type = f$hr_CI_type %||% "",
       recensor = if (is.null(r$args$recensor)) NA else isTRUE(r$args$recensor), boot = isTRUE(r$args$boot),
       n_boot = if (isTRUE(r$args$boot)) as.integer(r$args$n_boot) else NA_integer_, seed = r$args$seed %||% NA,
       seconds = r$seconds %||% NA, settings = r$settings,
       changes = history_changes(r$method, r$args))
}

# the arguments that differ from the app defaults, in words
history_changes <- function(method, args) {
  d <- option_defaults(method)
  ch <- character()
  for (n in names(args)) {
    if (n %in% c(METHODS[[method]]$roles, "seed")) next
    v <- args[[n]]
    if (!is.null(d[[n]]) && isTRUE(all.equal(v, d[[n]], check.attributes = FALSE))) next
    ch <- c(ch, sprintf("%s = %s", n, paste(format(v), collapse = ", ")))
  }
  if (length(ch)) paste(ch, collapse = "; ") else "app defaults"
}

history_table <- function(h) {
  data.frame(Run = vapply(h, function(e) e$id, 0L), Time = vapply(h, `[[`, "", "when"),
             Method = vapply(h, function(e) METHODS[[e$method]]$label, ""), Data = vapply(h, `[[`, "", "data"),
             `HR (95% CI)` = vapply(h, function(e) ci_text(e$hr, e$lo, e$hi), ""),
             Interval = vapply(h, function(e) interval_label(e$type, e$method), ""),
             `Settings that differ from the defaults` = vapply(h, `[[`, "", "changes"),
             Seconds = vapply(h, function(e) sprintf("%.1f", e$seconds), ""), check.names = FALSE, stringsAsFactors = FALSE)
}

history_plot_rows <- function(h) {
  data.frame(label = vapply(h, function(e) sprintf("Run %d: %s\n%s", e$id, METHODS[[e$method]]$label, ci_text(e$hr, e$lo, e$hi)), ""),
             hr = vapply(h, `[[`, 0, "hr"), lo = vapply(h, `[[`, 0, "lo"), hi = vapply(h, `[[`, 0, "hi"),
             role = "method", stringsAsFactors = FALSE)
}

# a rough duration from earlier runs of the same method on the same data
history_eta <- function(h, method, data_name, boot, n_boot) {
  same <- Filter(function(e) identical(e$method, method) && identical(e$data_name, data_name) && is.finite(e$seconds), h)
  if (!length(same)) return(NULL)
  e <- same[[length(same)]]
  scale <- if (isTRUE(boot) && isTRUE(e$boot) && is.finite(e$n_boot) && e$n_boot > 0) n_boot / e$n_boot else if (isTRUE(boot) != isTRUE(e$boot)) NA else 1
  if (!is.finite(scale)) return(sprintf("The last %s run on these data, %s the bootstrap, took %.1f s.", METHODS[[method]]$label,
                                        if (e$boot) "with" else "without", e$seconds))
  sprintf("About %.0f s, from the last %s run on these data.", max(1, e$seconds * scale), METHODS[[method]]$label)
}

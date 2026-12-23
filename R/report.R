# A self-contained HTML report of one analysis (no pandoc needed): the
# summary, the plots as embedded PNG images, the tables, the OK/Check/Problem
# flags, summary(fit), sensitivity analyses if run, the R script and the
# session information. The app's own Bootstrap CSS is inlined, so the report
# looks like the app and opens offline.

REPORT_CSS <- "
body { background: #fff; }
.report { max-width: 1080px; margin: 2rem auto 4rem auto; padding: 0 1.25rem; }
.report h1 { font-size: 1.6rem; font-weight: 600; margin-bottom: .25rem; }
.report h2 { font-size: 1.2rem; font-weight: 600; margin: 2rem 0 .75rem 0; padding-bottom: .3rem; border-bottom: 2px solid #e6e5e0; color: #12304f; }
.report .meta { color: #52514e; font-size: .9rem; }
.report img { max-width: 100%; height: auto; border: 1px solid #eeede9; border-radius: .4rem; }
.report pre { white-space: pre-wrap; overflow-wrap: anywhere; background: #f7f7f5; border: 1px solid #e6e5e0; border-radius: .4rem; padding: .75rem; font-size: .8rem; }
.report .keybox { border: 1px solid #e6e5e0; border-radius: .6rem; padding: .7rem 1rem; }
.report .keybox .v { font-size: 1.35rem; font-weight: 600; }
@media print { .report h2 { break-after: avoid; } .report img, .report table { break-inside: avoid; } }
"

report_bootstrap_css <- function() {
  tryCatch({
    deps <- bslib::bs_theme_dependencies(app_theme())
    bs <- Filter(function(d) identical(d$name, "bootstrap"), deps)[[1]]
    files <- file.path(bs$src$file, bs$stylesheet)
    paste(unlist(lapply(files, readLines, warn = FALSE, encoding = "UTF-8")), collapse = "\n")
  }, error = function(e) "")
}

plot_uri <- function(p, width = 1000, height = 450) {
  if (is.null(p)) return(NULL)
  f <- tempfile(fileext = ".png")
  on.exit(unlink(f))
  grDevices::png(f, width = width, height = height, res = 110)
  ok <- tryCatch({ if (is.function(p)) p() else print(p); TRUE }, error = function(e) FALSE, finally = grDevices::dev.off())
  if (!ok) return(NULL)
  base64enc::dataURI(file = f, mime = "image/png")
}

# an MD5 checksum of the analysis data (written as CSV), to tell later
# whether a rerun used the same data
data_fingerprint <- function(data) {
  f <- tempfile(fileext = ".csv"); on.exit(unlink(f))
  utils::write.csv(data, f, row.names = FALSE)
  unname(tools::md5sum(f))
}

logo_uri <- function() {
  f <- system.file("help", "figures", "logo.svg", package = "trtswitch")
  if (nzchar(f)) base64enc::dataURI(file = f, mime = "image/svg+xml")
}

cite_text <- function() paste(format(utils::citation("trtswitch"), style = "text"), collapse = " ")

df_table <- function(df) {
  tags$table(class = "table table-sm table-striped small",
    tags$thead(tags$tr(lapply(names(df), tags$th))),
    tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(lapply(df[i, , drop = TRUE], function(x) tags$td(as.character(x)))))))
}

# r: the result list of the Analysis tab; sens: sensitivity results or NULL
report_html <- function(r, sens = NULL) {
  m <- METHODS[[r$method]]
  f <- r$fit
  itt <- r$itt %||% list(hr = NA, lower = NA, upper = NA, p = NA)
  rows <- result_rows(r$method, f, r$fit0, r$itt)
  est <- estimate_table(r$method, f, itt, r$truth)
  if (!is.null(r$fit0)) est <- rbind(est[1:2, ], data.frame(
    Analysis = paste0(m$label, ", adjusted, no re-censoring"), `HR (95% CI)` = ci_text(r$fit0$hr, r$fit0$hr_CI[1], r$fit0$hr_CI[2]),
    p = fmt_p(r$fit0$pvalue), Interval = r$fit0$hr_CI_type %||% "", check.names = FALSE), est[-(1:2), , drop = FALSE])
  st <- rbind(status_rows(r$method, f, r$args, r$checks$stats %||% list(), r$seconds %||% NA), ph_status_row(r$ph))
  ov <- tryCatch(km_overlay_plot(km_overlay_data(r$method, f, r$data, r$map)), error = function(e) NULL)
  fp <- fit_plots(f)
  img <- function(uri, alt) if (!is.null(uri)) tags$img(src = uri, alt = alt)
  sess <- utils::capture.output(print(utils::sessionInfo()))

  body <- div(class = "report",
    if (!is.null(logo_uri())) tags$img(src = logo_uri(), alt = "trtswitch logo", style = "height: 80px; float: right; border: 0;"),
    h1(sprintf("%s: %s", m$title, r$data_label %||% "")),
    div(class = "meta", sprintf("trtswitch explorer report, %s. R %s; trtswitch %s.", format(Sys.time(), "%Y-%m-%d %H:%M"),
                                getRversion(), utils::packageVersion("trtswitch"))),
    if (!is.null(r$data)) div(class = "meta", sprintf("Analysis data: %s rows, %s columns; MD5 checksum %s.",
                                                     format(nrow(r$data), big.mark = ","), ncol(r$data), data_fingerprint(r$data))),
    h2("Summary"),
    div(class = "alert story", narrative(r$method, f, r$fit0, r$itt, r$truth, r$args)),
    div(class = "row g-3",
      div(class = "col", div(class = "keybox", div(class = "small text-muted", sprintf("%s hazard ratio", m$label)),
          div(class = "v", ci_text(f$hr, f$hr_CI[1], f$hr_CI[2])), div(class = "small", interval_label(f$hr_CI_type, r$method)))),
      if (!is.null(r$itt)) div(class = "col", div(class = "keybox", div(class = "small text-muted", "ITT hazard ratio (unadjusted)"),
          div(class = "v", ci_text(itt$hr, itt$lower, itt$upper)), div(class = "small", p_label(itt$p, "log-rank p")))),
      if (!is.null(r$truth)) div(class = "col", div(class = "keybox", div(class = "small text-muted", "True hazard ratio (simulation)"),
          div(class = "v", fmt(r$truth)), div(class = "small", "without switching")))),
    h2("Before and after the adjustment"),
    img(plot_uri(estimate_plot(rows, r$truth), height = 120 + 100 * nrow(rows)), "Hazard ratios"),
    df_table(est),
    h2("Methods and results text"),
    p(class = "small text-muted", "Written from this run. Replace the variable names with their descriptions, and check every sentence before use."),
    {
      w <- tryCatch(writeup(r), error = function(e) NULL)
      if (!is.null(w)) div(class = "writeup", h6("Methods"), p(w$methods), h6("Results"), p(w$results))
    },
    h2("Minimum set to deliver"),
    status_table_ui(st),
    if (length(r$warnings)) div(class = "alert alert-warning small", strong("Warnings from trtswitch: "), paste(r$warnings, collapse = " | ")),
    h2("Data checks"),
    tags$ul(class = "small", lapply(c(r$checks$info, r$checks$warnings), tags$li)),
    if (!is.null(ov) || length(fp)) h2("Plots"),
    if (!is.null(ov)) tagList(h6("What the adjustment did to the curves (dashed: observed; solid: adjusted)"),
                              img(plot_uri(ov, height = 520), "Kaplan-Meier curves")),
    if (isTRUE(r$args$boot) && !is.null(boot_plot(f))) tagList(h6("Bootstrap distribution of the hazard ratio"),
                                                               img(plot_uri(boot_plot(f), height = 380), "Bootstrap distribution")),
    if (!is.null(r$ph)) tagList(h6(sprintf("Proportional hazards of the adjusted analysis: %s for treatment (%s)", p_label(r$ph$p_treated), r$ph$engine)),
                                img(plot_uri(function() ph_plot(r$ph), height = 380), "Scaled Schoenfeld residuals")),
    lapply(names(fp), function(nm) tagList(h6(PLOT_TITLES[[nm]] %||% nm, span(class = "text-muted small", sprintf(" plot(fit)$%s", nm))),
                                           img(plot_uri(fp[[nm]], height = 520), nm))),
    if (!is.null(sens) && !is.null(sens$rows)) tagList(
      h2("Sensitivity analyses"),
      p(sensitivity_story(sens)),
      img(plot_uri(estimate_plot(sensitivity_plot_rows(sens, r$itt)), height = 120 + 90 * (nrow(sens$rows) + 1)), "Sensitivity analyses"),
      df_table(sensitivity_table(sens))),
    h2("summary(fit): the NICE TSD 24 reporting items"),
    tryCatch(summary_ui(f), error = function(e) tags$pre(paste(summary_text(f), collapse = "\n"))),
    h2("R script"),
    p(class = "small text-muted", "Runs the same call with the same arguments and reproduces every number in this report."),
    tags$pre(paste(c(r$script, if (!is.null(sens)) c("", "# ---- sensitivity analyses ----", sens$calls)), collapse = "\n")),
    h2("Session information"),
    tags$pre(paste(sess, collapse = "\n")),
    h2("How to cite"),
    p(class = "small", cite_text()))

  # written out by hand: htmltools would move a <head> out of the tag tree
  paste0('<!DOCTYPE html>\n<html lang="en">\n<head>\n<meta charset="utf-8">\n',
         '<meta name="viewport" content="width=device-width, initial-scale=1">\n',
         '<title>', htmltools::htmlEscape(sprintf("trtswitch report: %s", m$label)), '</title>\n',
         '<style>', report_bootstrap_css(), '</style>\n<style>', APP_CSS, REPORT_CSS, '</style>\n</head>\n<body>\n',
         as.character(body), '\n</body>\n</html>\n')
}

write_report <- function(file, r, sens = NULL) {
  con <- file(file, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  writeLines(report_html(r, sens), con, useBytes = FALSE)
  invisible(file)
}

# summary(fit) as structured HTML instead of plain text.
#
# Order: taken from trtswitch's own print() output, so each table appears
# after the checklist item that refers to it, for every method, without
# hard-coding the positions of a particular trtswitch version.
# Content: taken from the summary object's data frames where a section is
# recognized; anything else is shown as the printed text, so nothing is lost.

SECTION_MAP <- list(
  "Analysis population" = "population",
  "Estimation procedure" = "estimation",
  "Causal parameter estimates" = "estimates",
  "Outcome model parameter estimates" = "outcome_estimates",
  "AFT model parameter estimates" = "aft_estimates",
  "Switching model parameter estimates" = c("switching_estimates", "switch_estimates"),
  "Weight distribution" = "weight_summary",
  "Bootstrap performance" = "bootstrap",
  "Covariate summary by treatment arm and switch status" = c("covariate_balance", "covariate_summary"),
  "Missing switching-model predictors" = c("missing_predictors", "missing_switch_predictors"),
  "Switching-model predictor missingness" = c("missing_switch_predictors", "missing_predictors"),
  "AFT-model predictor missingness" = "aft_missing_predictors",
  "Treatment effect estimate" = ".hr",
  "Adjusted hazard ratio" = ".hr")

ITEM_RE <- "^([A-Za-z]+[0-9]+): (.*)$"

# split the printed summary into an ordered list of blocks
summary_blocks <- function(lines, items) {
  blocks <- list()
  i <- 2                                  # line 1 is the title
  n <- length(lines)
  while (i <= n) {
    ln <- lines[i]
    if (!nzchar(trimws(ln)) || ln == "Call:" || grepl("reporting checklist$", ln)) {
      if (ln == "Call:") { while (i < n && nzchar(trimws(lines[i + 1]))) i <- i + 1 }
      i <- i + 1; next
    }
    m <- regmatches(ln, regexec(ITEM_RE, ln))[[1]]
    if (length(m) && m[2] %in% items) {
      blocks[[length(blocks) + 1]] <- list(type = "item", id = m[2])
      i <- i + 1; next
    }
    # a section: its header and the lines that follow, up to a blank line
    j <- i
    while (j < n && nzchar(trimws(lines[j + 1])) && !grepl(ITEM_RE, lines[j + 1])) j <- j + 1
    blocks[[length(blocks) + 1]] <- list(type = "section", title = ln,
                                         text = if (j > i) lines[(i + 1):j] else character())
    i <- j + 1
  }
  blocks
}

fmt_cell <- function(x, col) {
  if (!is.numeric(x)) return(ifelse(is.na(x), "", as.character(x)))
  if (grepl("_pct$", col)) return(ifelse(is.na(x), "", formatC(x, format = "f", digits = 1)))
  if (col %in% c("p", "pvalue")) return(ifelse(is.na(x), "", ifelse(x < 1e-4, "<.0001", formatC(x, format = "f", digits = 4))))
  if (all(is.na(x) | abs(x - round(x)) < 1e-9)) return(ifelse(is.na(x), "", format(round(x), big.mark = ",", trim = TRUE)))
  digits <- if (col %in% c("estimate", "lower", "upper")) 3 else 4
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
}

# readable headers for the columns trtswitch uses most; others keep their name
COL_LABELS <- c(n = "N", event_n = "Events", event_pct = "Events %", pd_n = "Progressed", pd_pct = "Progressed %",
                switch_n = "Switched", switch_pct = "Switched %", event_out_n = "Events in outcome model",
                event_out_pct = "Events in outcome model %", estimand = "Estimand", estimate = "Estimate",
                lower = "Lower", upper = "Upper", ci_method = "CI method", param = "Parameter",
                requested = "Requested", successful = "Successful", failed = "Failed", failure_pct = "Failed %",
                nonfinite_psi = "Non-finite psi", nonfinite_hr = "Non-finite HR")

html_table <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  num <- vapply(df, is.numeric, TRUE)
  # the missing-predictor tables hold the number included in `missing` on the
  # "Included in model" row: use the neutral header of trtswitch's print method
  inclusion <- "predictor" %in% names(df) && any(df$predictor %in% "Included in model")
  head_lab <- function(nm) {
    if (inclusion && nm %in% c("missing", "missing_pct"))
      return(span(title = paste(nm, "(the number included on the row 'Included in model')"),
                  if (nm == "missing") "Observations, n" else "Observations, %"))
    if (!is.na(COL_LABELS[nm])) span(title = nm, COL_LABELS[[nm]]) else nm
  }
  tags$div(class = "table-responsive",
    tags$table(class = "table table-sm table-hover summary-table mb-0",
      tags$thead(tags$tr(lapply(seq_along(df), function(k)
        tags$th(class = if (num[k]) "text-end", head_lab(names(df)[k]))))),
      tags$tbody(lapply(seq_len(nrow(df)), function(r) tags$tr(lapply(seq_along(df), function(k)
        tags$td(class = if (num[k]) "text-end font-monospace", fmt_cell(df[[k]][r], names(df)[k]))))))))
}

# a component may be a data frame, a list of data frames (one per arm), or a
# key/value data frame
component_ui <- function(x) {
  if (is.null(x)) return(NULL)
  if (is.data.frame(x)) {
    if (identical(names(x), c("item", "value")) || identical(names(x), c("item", "information")))
      return(tags$dl(class = "summary-kv mb-0 small", lapply(seq_len(nrow(x)), function(r) tagList(
        tags$dt(class = "fw-normal text-muted", x[[1]][r]),
        tags$dd(class = "mb-0 font-monospace", as.character(x[[2]][r]))))))
    return(html_table(x))
  }
  if (is.list(x)) {
    parts <- lapply(seq_along(x), function(k) {
      el <- x[[k]]
      nm <- names(x)[k] %||% ""
      if (is.list(el) && !is.data.frame(el)) {
        dfs <- Filter(is.data.frame, el)
        lab <- paste(vapply(Filter(function(v) is.atomic(v) && length(v) == 1, el), as.character, ""), collapse = ", ")
        return(tagList(if (nzchar(lab)) div(class = "small text-muted mt-2", lab), lapply(dfs, html_table)))
      }
      if (is.data.frame(el)) tagList(if (nzchar(nm)) div(class = "small text-muted mt-2", nm), html_table(el))
    })
    return(tagList(parts))
  }
  NULL
}

hr_block_ui <- function(s) {
  if (is.null(s$hr)) return(NULL)
  div(class = "d-flex flex-wrap gap-2 align-items-baseline",
      span(class = "fs-5 fw-semibold", sprintf("%s (%s, %s)", fmt(s$hr), fmt(s$hr_CI[1]), fmt(s$hr_CI[2]))),
      span(class = "badge text-bg-light border", sprintf("CI: %s", s$hr_CI_type %||% "")),
      if (!is.null(s$pvalue)) span(class = "badge text-bg-light border",
                                   sprintf("p = %s (%s)", fmt(s$pvalue, 4), s$pvalue_type %||% "")))
}

# turn the LaTeX-like notation of the checklist into readable HTML
pretty_math <- function(txt) {
  x <- htmltools::htmlEscape(txt)
  # written as \u escapes so that the package code stays ASCII
  greek <- c("\\psi" = "\u03c8", "\\alpha" = "\u03b1", "\\beta" = "\u03b2", "\\gamma" = "\u03b3",
             "\\lambda" = "\u03bb", "\\theta" = "\u03b8", "\\infty" = "\u221e", "\\times" = "\u00d7",
             "\\leq" = "\u2264", "\\geq" = "\u2265", "\\le" = "\u2264", "\\ge" = "\u2265")
  for (k in names(greek)) x <- gsub(k, greek[[k]], x, fixed = TRUE)
  conv <- function(x, mark, tag) {
    re <- paste0("\\", mark, "\\{([^{}]*)\\}")
    repeat {
      m <- regexpr(re, x, perl = TRUE)
      if (m < 0) break
      inner <- sub(re, "\\1", regmatches(x, m), perl = TRUE)
      inner <- gsub("_([A-Za-z0-9])", "<sub>\\1</sub>", inner, perl = TRUE)   # T_{C_i}: nested subscript
      regmatches(x, m) <- sprintf("<%s>%s</%s>", tag, inner, tag)
    }
    x
  }
  x <- conv(x, "_", "sub")
  x <- conv(x, "^", "sup")
  x <- gsub("\\b(p_[a-z_]+|plot\\(object\\)|summary\\(object\\))", "<code>\\1</code>", x, perl = TRUE)
  HTML(x)
}

summary_ui <- function(fit) {
  s <- summary(fit)
  lines <- utils::capture.output(print(s))
  rep <- s$reporting
  items <- rep[[1]]
  blocks <- summary_blocks(lines, items)
  section_ui <- function(b) {
    key <- NULL
    for (h in names(SECTION_MAP)) if (startsWith(b$title, h)) { key <- SECTION_MAP[[h]]; break }
    body <- if (identical(key, ".hr")) hr_block_ui(s) else {
      comp <- NULL
      for (k in key) if (!is.null(s[[k]])) { comp <- s[[k]]; break }
      component_ui(comp)
    }
    if (is.null(body)) body <- tags$pre(class = "summary-raw mb-0", paste(b$text, collapse = "\n"))
    div(class = "summary-section", div(class = "summary-section-title", b$title), body)
  }
  item_ui <- function(id) {
    k <- match(id, items)
    div(class = "summary-item d-flex gap-2",
        span(class = "badge rounded-pill text-bg-primary summary-badge", id),
        div(pretty_math(rep[[2]][k])))
  }
  tagList(
    div(class = "summary-title", lines[1]),
    lapply(blocks, function(b) if (b$type == "item") item_ui(b$id) else section_ui(b)))
}

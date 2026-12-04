# What do these data support? Before anything is mapped: guess each role from
# the column names (or take it from an example's presets), detect the format,
# answer the screening questions that the data can answer, and mark each
# method as ready, needing work (a mapping or a derived column), or needing
# the data reshaped first.

# patterns in order of preference: in counting-process data from ADaM, the
# interval indicator `event` must win over the patient-level DIED
GUESS <- list(
  id = "^(id|usubjid|subjid|patid|subject)$",
  time = c("^time$", "^(os|aval|survtime|futime|progyrs|osdy)$"),
  tstart = "^tstart$", tstop = "^tstop$",
  event = c("^event$", "^status$", "^(died|death)$"),
  treat = "^(treat|trt|arm|trtrand|trt01p|trt01pn|trt01a|imm|bras\\.f)$",
  rx = "^rx$",
  censor_time = c("^censor_time$", "^(censyrs|dcut|admin_censor|cutoff_time)$"),
  pd = c("^pd$", "^progressed$"),
  pd_time = c("^pd_time$", "^(dpd|timepfsobs|pdtime)$"),
  swtrt = c("^swtrt$", "^(xo|co|switch)$"),
  swtrt_time = c("^swtrt_time$", "^(xotime|dco)$"))

guess_column <- function(role, cols) {
  for (pat in GUESS[[role]]) {
    hit <- cols[grepl(pat, cols, ignore.case = TRUE)]
    if (length(hit)) return(hit[1])
  }
  ""
}

guess_map <- function(cols) lapply(stats::setNames(names(GUESS), names(GUESS)), guess_column, cols = cols)

# one row per patient: the last interval of each patient
last_rows <- function(data, id, tstop = NULL) {
  o <- if (nonempty(tstop) && tstop %in% names(data)) order(data[[id]], data[[tstop]]) else order(data[[id]])
  d <- data[o, , drop = FALSE]
  d[!duplicated(d[[id]], fromLast = TRUE), , drop = FALSE]
}

# columns whose value changes within a patient: candidate confounders. Dates
# and copies of the time axis (such as preptdc's ady, equal to tstart) are not.
time_varying_columns <- function(data, id, exclude = character(), time_axis = character()) {
  cand <- setdiff(names(data), c(id, exclude))
  cand <- cand[!vapply(cand, function(v) inherits(data[[v]], c("Date", "POSIXt")), TRUE)]
  axis <- intersect(time_axis, names(data))
  same_as_axis <- function(v) any(vapply(axis, function(a) isTRUE(all.equal(data[[v]], data[[a]], check.attributes = FALSE)), TRUE))
  cand <- cand[!vapply(cand, same_as_axis, TRUE)]
  n_id <- length(unique(data[[id]]))
  cand[vapply(cand, function(v) nrow(unique(data.frame(a = data[[id]], b = data[[v]]))) > n_id, TRUE)]
}

as01 <- function(x) {
  if (is.logical(x)) return(as.integer(x))
  suppressWarnings(as.integer(as.character(x)))
}

pct <- function(a, b) if (b > 0) sprintf("%d of %d (%.0f%%)", as.integer(a), as.integer(b), 100 * a / b) else "0 of 0"

screen_data <- function(data, key = NULL) {
  cols <- names(data)
  presets <- if (!is.null(key) && !is.null(EXAMPLES[[key]])) EXAMPLES[[key]]$presets else list()
  g <- guess_map(cols)
  # the presets know the roles better than the column names do
  for (pr in presets) for (r in names(pr$map)) if (r %in% names(g) && !nonempty(g[[r]]) && length(pr$map[[r]]) == 1)
    g[[r]] <- pr$map[[r]]
  g <- lapply(g, function(v) if (nonempty(v) && all(v %in% cols)) v else "")

  # format
  n_rows <- nrow(data)
  if (!nonempty(g$id)) {
    format <- "unknown"; n_id <- NA
    format_text <- "No column is named like a subject ID (id, USUBJID, SUBJID), so the format cannot be detected."
  } else {
    n_id <- length(unique(data[[g$id]]))
    if (n_id == n_rows) {
      format <- "subject"
      format_text <- sprintf("One row per patient: %s patients.", format(n_id, big.mark = ","))
    } else if (nonempty(g$tstart) && nonempty(g$tstop)) {
      format <- "counting"
      format_text <- sprintf("Counting process: %s rows for %s patients (tstart, tstop).",
                             format(n_rows, big.mark = ","), format(n_id, big.mark = ","))
    } else {
      format <- "long"
      format_text <- sprintf("%s rows for %s patients, without tstart and tstop columns.",
                             format(n_rows, big.mark = ","), format(n_id, big.mark = ","))
    }
  }

  per <- if (format %in% c("counting", "long")) last_rows(data, g$id, g$tstop) else data
  roles_used <- unlist(g[c("id", "tstart", "tstop", "event", "treat", "time", "censor_time", "pd", "pd_time",
                           "swtrt", "swtrt_time", "rx")])
  tv <- if (format == "counting") time_varying_columns(data, g$id, exclude = roles_used[nzchar(roles_used)],
                                                       time_axis = c(g$tstart, g$tstop)) else character()

  # per patient: 1 if the indicator is 1 on any row
  ever <- function(col, ids) {
    if (format != "counting") return(as01(per[[col]])[match(ids, per[[g$id]])])
    v <- stats::ave(as01(data[[col]]), data[[g$id]], FUN = function(x) suppressWarnings(max(x, na.rm = TRUE)))
    v[match(ids, data[[g$id]])]
  }

  # Q1: which arm switches, and how much
  q1 <- if (nonempty(g$treat) && (nonempty(g$swtrt) || nonempty(g$rx))) {
    arms <- sort(unique(as.character(per[[g$treat]][!is.na(per[[g$treat]])])))
    parts <- vapply(arms, function(a) {
      d <- per[as.character(per[[g$treat]]) == a, , drop = FALSE]
      ids <- if (nonempty(g$id)) d[[g$id]] else seq_len(nrow(d))
      sw <- if (nonempty(g$swtrt) && nonempty(g$id)) ever(g$swtrt, ids) == 1 else d[[g$rx]] > 0 & d[[g$rx]] < 1
      s <- sprintf("%s = %s: %s switched", g$treat, a, pct(sum(sw, na.rm = TRUE), nrow(d)))
      if (nonempty(g$pd) && nonempty(g$id)) {
        pdv <- ever(g$pd, ids) == 1
        if (sum(pdv, na.rm = TRUE) > 0)
          s <- paste0(s, sprintf(", %s of those who progressed", pct(sum(sw & pdv, na.rm = TRUE), sum(pdv, na.rm = TRUE))))
      }
      s
    }, "")
    how <- if (nonempty(g$swtrt)) sprintf("from %s", g$swtrt) else sprintf("0 < %s < 1", g$rx)
    list(status = "yes", text = sprintf("%s (%s).", paste(parts, collapse = "; "), how))
  } else list(status = "no", text = "Map the randomized treatment and a switch indicator (or rx) to answer this.")

  # Q2: a secondary baseline with covariates
  q2 <- if (nonempty(g$pd) && nonempty(g$pd_time)) {
    n_pd <- if (nonempty(g$id)) sum(ever(g$pd, per[[g$id]]) == 1, na.rm = TRUE) else sum(as01(per[[g$pd]]) == 1, na.rm = TRUE)
    list(status = "yes", text = sprintf("Progression is recorded (%s, %s): %s patients progressed. Covariates for stage 1 must be measured at or before it.",
                                        g$pd, g$pd_time, pct(n_pd, nrow(per))))
  } else list(status = "no", text = "No progression indicator and time found (pd, pd_time). Simple two-stage and two-stage with g-estimation need them.")

  # Q3: drivers of switching measured over time
  q3 <- if (format == "counting" && length(tv)) {
    list(status = "yes", text = sprintf("Values change within patient for: %s. Candidates for the switching model.",
                                        paste(utils::head(tv, 8), collapse = ", ")))
  } else if (format == "counting") {
    list(status = "no", text = "Counting-process data, but no column changes within patient: the switching model would use baseline covariates only.")
  } else list(status = "no", text = "One row per patient, so no covariate history. Two-stage with g-estimation, IPCW and MSM need counting-process data.")

  q4 <- list(status = "judgement", text = paste(
    "A clinical judgement, not in the data: does the switched-to treatment work as well after progression as from randomization?",
    "RPSFTM and IPE rest on it; if it is doubtful, prefer methods that do not, and report it as a limitation."))

  sc <- list(format = format, format_text = format_text, n_id = n_id, guess = g, time_varying = tv,
             presets = presets, answers = list(q1 = q1, q2 = q2, q3 = q3, q4 = q4))
  sc$feasibility <- method_feasibility(sc)
  sc
}

QUESTIONS <- c(q1 = "Which arm switches, and how much?",
               q2 = "Is there a secondary baseline with covariates?",
               q3 = "Were the drivers of switching measured over time?",
               q4 = "Is a common treatment effect plausible?")

FEAS_LABEL <- c(ready = "Ready", work = "Check variables", no = "Reshape first")
FEAS_BADGE <- c(ready = "text-bg-success", work = "text-bg-warning", no = "text-bg-secondary")

method_feasibility <- function(sc) {
  rows <- lapply(names(METHODS), function(k) {
    m <- METHODS[[k]]
    status <- "ready"; why <- character()
    if (!is.null(sc$presets[[k]])) {
      return(data.frame(method = k, status = "ready", reason = "This example has a preset for the method.", stringsAsFactors = FALSE))
    }
    if (sc$format == "unknown") {
      status <- "work"; why <- "Map the subject ID first."
    } else if (m$format == "subject" && sc$format != "subject") {
      status <- "no"; why <- "Needs one row per patient: collapse the intervals (Data tab, Prepare the data)."
    } else if (m$format == "counting" && sc$format != "counting") {
      status <- "no"; why <- "Needs one row per interval (tstart, tstop) with the covariate history; build it from ADaM on the Data tab."
    } else {
      single <- setdiff(m$required, MULTI_ROLES)
      miss <- single[!vapply(single, function(r) nonempty(sc$guess[[r]]), TRUE)]
      if (length(miss)) {
        status <- "work"
        fix <- c(rx = "rx (derive it from the switch time: Prepare the data)",
                 censor_time = "the administrative censoring time (derive it from dates: Prepare the data)")
        why <- c(why, paste0("Not found by name: ", paste(ifelse(miss %in% names(fix), fix[miss], ROLE_LABELS[miss]), collapse = "; "), "."))
      }
      multi <- intersect(m$required, MULTI_ROLES)
      if (length(multi)) {
        if (status == "ready") status <- "work"
        why <- c(why, if (length(sc$time_varying))
          sprintf("Choose the confounders (time-varying candidates: %s).", paste(utils::head(sc$time_varying, 4), collapse = ", "))
          else "Choose the confounders; no column changes within patient.")
      }
      if (status == "ready") why <- "All required columns found by name; check the mapping."
    }
    data.frame(method = k, status = status, reason = paste(why, collapse = " "), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# the method menu, annotated with the feasibility for the current data
method_choices_for <- function(feas = NULL) {
  if (is.null(feas)) return(method_choices())
  lab <- vapply(names(METHODS), function(k) {
    s <- feas$status[feas$method == k]
    suffix <- switch(s, ready = "", work = " (check variables)", no = " (reshape data first)")
    paste0(METHODS[[k]]$label, suffix)
  }, "")
  stats::setNames(names(METHODS), lab)
}

screening_ui <- function(sc, ns = NULL) {
  ans_badge <- c(yes = "text-bg-success", no = "text-bg-light border", judgement = "text-bg-info")
  ans_text <- c(yes = "Yes", no = "No", judgement = "Judgement")
  f <- sc$feasibility
  tagList(
    p(class = "mb-2", bsicons::bs_icon("table", class = "me-1"), sc$format_text),
    tags$ol(class = "small ps-3 mb-3", lapply(names(QUESTIONS), function(q) {
      a <- sc$answers[[q]]
      tags$li(class = "mb-1", strong(QUESTIONS[[q]]), " ",
              span(class = paste("badge", ans_badge[[a$status]]), ans_text[[a$status]]), " ", a$text)
    })),
    tags$table(class = "table table-sm align-middle small mb-0",
      tags$thead(tags$tr(tags$th("Method"), tags$th("These data"), tags$th("Why"), tags$th(""))),
      tags$tbody(lapply(seq_len(nrow(f)), function(i) {
        k <- f$method[i]
        tags$tr(
          tags$td(METHODS[[k]]$label),
          tags$td(span(class = paste("badge", FEAS_BADGE[[f$status[i]]]), FEAS_LABEL[[f$status[i]]])),
          tags$td(f$reason[i]),
          tags$td(if (!is.null(ns) && f$status[i] != "no")
            actionButton(ns(paste0("go_", k)), "Analyze", class = "btn-sm btn-outline-primary py-0")))
      }))))
}

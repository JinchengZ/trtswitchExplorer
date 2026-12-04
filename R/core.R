# Core logic, independent of Shiny so that it can be tested directly:
#   prepare_data()  recode the randomized treatment to 0/1 (experimental = 1)
#   check_inputs()  pre-run checks: errors stop the run, warnings are shown
#   build_args()    the argument list for the trtswitch call
#   make_script()   the R script that reproduces the run, from the SAME args
#   run_method()    run the call, capturing warnings and timing
#   itt_reference() the unadjusted ITT hazard ratio and log-rank p-value
#   summarize_fit() estimates, the minimum set to deliver, and diagnostics

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || identical(a, "")) b else a

nonempty <- function(x) !is.null(x) && length(x) > 0 && !all(x == "")

# ---- data preparation ---------------------------------------------------
# trtswitch reads a two-level factor in level order, which silently decides
# which arm is "experimental". The app always passes an explicit 0/1 column.
prepare_data <- function(data, map, experimental) {
  code <- character()
  tr <- map$treat
  if (!nonempty(tr) || !tr %in% names(data)) return(list(data = data, map = map, code = code))
  x <- data[[tr]]
  vals <- sort(unique(as.character(x[!is.na(x)])))
  is01 <- is.numeric(x) && all(vals %in% c("0", "1"))
  if (!(is01 && identical(as.character(experimental), "1"))) {
    new <- "treat01"
    while (new %in% names(data)) new <- paste0(new, "_")
    data[[new]] <- as.integer(as.character(x) == as.character(experimental))
    code <- c(code, sprintf('data$%s <- as.integer(as.character(data$%s) == "%s")  # experimental arm = 1',
                            new, tr, experimental))
    map$treat <- new
  }
  list(data = data, map = map, code = code)
}

# ---- checks -------------------------------------------------------------
check_inputs <- function(data, method, map) {
  m <- METHODS[[method]]
  err <- character(); warn <- character(); info <- character(); stats <- list()
  cols <- names(data)

  missing_req <- setdiff(m$required, names(Filter(nonempty, map)))
  if (length(missing_req))
    err <- c(err, paste0("Required: ", paste(ROLE_LABELS[missing_req], collapse = "; "), "."))

  used <- unlist(map[setdiff(names(Filter(nonempty, map)), TERM_ROLES)], use.names = FALSE)
  notfound <- setdiff(used, cols)
  if (length(notfound)) err <- c(err, paste0("Columns not in the data: ", paste(notfound, collapse = ", "), "."))
  term_vars <- unique(unlist(lapply(unlist(map[TERM_ROLES]), function(t) all.vars(stats::as.formula(paste("~", t))))))
  term_vars <- term_vars[!is.na(term_vars)]
  bad_terms <- setdiff(term_vars, cols)
  if (length(bad_terms)) err <- c(err, paste0("Model terms use columns not in the data: ", paste(bad_terms, collapse = ", "), "."))
  if (length(err)) return(list(errors = err, warnings = warn, info = info, stats = stats))

  id <- data[[map$id]]
  n_id <- length(unique(id))
  if (m$format == "subject" && anyDuplicated(id))
    err <- c(err, sprintf("%s needs one row per patient, but %d IDs repeat. Use a counting-process method or collapse the data.",
                          m$label, sum(duplicated(id))))
  if (m$format == "counting") {
    bad <- sum(data[[map$tstop]] <= data[[map$tstart]], na.rm = TRUE)
    if (bad) err <- c(err, sprintf("%d rows have tstop <= tstart.", bad))
  }

  tr <- data[[map$treat]]
  lv <- unique(tr[!is.na(tr)])
  if (length(lv) != 2) err <- c(err, sprintf("Randomized treatment must have exactly two values; found %d.", length(lv)))

  for (r in intersect(BINARY_ROLES, names(Filter(nonempty, map)))) {
    v <- data[[map[[r]]]]
    ok <- is.logical(v) || all(v[!is.na(v)] %in% c(0, 1))
    if (!ok) err <- c(err, sprintf("%s must be 0/1 or logical.", ROLE_LABELS[[r]]))
  }
  if (length(err)) return(list(errors = err, warnings = warn, info = info, stats = stats))

  # one row per patient view, for the summaries below
  per <- if (m$format == "counting") {
    o <- order(data[[map$id]], data[[map$tstop]])
    d <- data[o, ]
    d[!duplicated(d[[map$id]], fromLast = TRUE), ]
  } else data
  ctl <- per[per[[map$treat]] == 0, , drop = FALSE]

  info <- c(info, sprintf("%d patients: %d experimental, %d control.", n_id,
                          sum(per[[map$treat]] == 1), nrow(ctl)))

  if (nonempty(map$rx)) {
    rx <- data[[map$rx]]
    if (any(is.na(rx) | rx < 0 | rx > 1)) warn <- c(warn, "rx should lie in [0, 1] for every patient.")
    n_sw <- sum(ctl[[map$rx]] > 0, na.rm = TRUE)
    info <- c(info, sprintf("Control patients with any time on experimental treatment (rx > 0): %d of %d (%.0f%%).",
                            n_sw, nrow(ctl), 100 * n_sw / max(1, nrow(ctl))))
  }
  if (nonempty(map$censor_time)) {
    tt <- if (m$format == "counting") per[[map$tstop]] else per[[map$time]]
    over <- sum(tt > per[[map$censor_time]] + 1e-8, na.rm = TRUE)
    if (over) warn <- c(warn, sprintf(
      "%d patients have follow-up beyond the administrative censoring time. C should be the data cut-off minus randomization (+1), for every patient, including those with events.", over))
  }
  if (nonempty(map$pd) && nonempty(map$swtrt)) {
    pd <- as.integer(ctl[[map$pd]]); sw <- as.integer(ctl[[map$swtrt]])
    n_pd <- sum(pd == 1, na.rm = TRUE); n_sw <- sum(pd == 1 & sw == 1, na.rm = TRUE)
    n_non <- n_pd - n_sw
    stats$n_pd <- n_pd; stats$n_sw <- n_sw; stats$n_non <- n_non
    info <- c(info, sprintf("Control arm: %d progressed; %d switched and %d did not (the stage-1 comparison group).",
                            n_pd, n_sw, n_non))
    if (n_non < 10) warn <- c(warn, sprintf(
      "Only %d progressed control patients did not switch: stage 1 will be fragile and bootstrap replicates may fail.", n_non))
    if (nonempty(map$pd_time) && nonempty(map$swtrt_time)) {
      s <- ctl[sw == 1 & !is.na(sw), , drop = FALSE]
      gap <- s[[map$swtrt_time]] - s[[map$pd_time]]
      gap <- gap[!is.na(gap)]
      if (length(gap)) stats$gap <- c(median = stats::median(gap), max = max(gap), negative = sum(gap < 0))
      if (length(gap)) {
        info <- c(info, sprintf("Time from progression to switch among control switchers: median %.3g, IQR %.3g to %.3g, max %.3g.",
                                stats::median(gap), stats::quantile(gap, 0.25), stats::quantile(gap, 0.75), max(gap)))
        if (any(gap < 0)) warn <- c(warn, sprintf(
          "%d switchers switched before progression. trtswitch then uses the switch date as their secondary baseline; whether that is clinically justified must be assessed, and the rule stated in the SAP.", sum(gap < 0)))
      }
    }
    n_nopd <- sum(sw == 1 & pd != 1, na.rm = TRUE)
    stats$n_sw_nopd <- n_nopd
    if (n_nopd > 0) warn <- c(warn, sprintf(
      "%d control switchers have no progression recorded. trtswitch then uses the switch date as their secondary baseline; whether that is clinically justified must be assessed, and the rule stated in the SAP.", n_nopd))
  }
  cov <- unique(c(unlist(map[c("base_cov", "base2_cov", "stratum")]), term_vars))
  cov <- cov[cov %in% cols]
  nas <- vapply(cov, function(v) sum(is.na(data[[v]])), 0)
  if (any(nas > 0)) warn <- c(warn, paste0("Missing values: ", paste(sprintf("%s (%d)", names(nas)[nas > 0], nas[nas > 0]), collapse = ", "),
                                          ". Rows with missing covariates may be dropped from a model."))
  stats$n_ctl <- nrow(ctl)
  list(errors = err, warnings = warn, info = info, stats = stats)
}

# ---- arguments ----------------------------------------------------------
option_active <- function(o, options, map) {
  cond <- o$show_if
  if (is.null(cond)) return(TRUE)
  if (cond == "stratum") return(nonempty(map$stratum))
  if (grepl("=", cond, fixed = TRUE)) {
    kv <- strsplit(cond, "=", fixed = TRUE)[[1]]
    return(identical(as.character(options[[kv[1]]]), kv[2]))
  }
  isTRUE(options[[cond]])
}

ALWAYS_SHOW <- c("recensor", "admin_recensor_only", "boot", "n_boot", "seed", "swtrt_control_only", "psi_test")

build_args <- function(method, map, options) {
  m <- METHODS[[method]]
  fn <- getExportedValue("trtswitch", m$fn)
  pkg <- formals(fn)
  args <- list()
  for (r in m$roles) if (nonempty(map[[r]])) args[[r]] <- unname(unlist(map[[r]]))
  for (o in method_options(method)) {
    if (!o$name %in% names(pkg)) next
    if (!option_active(o, options, map)) next
    v <- options[[o$name]] %||% o$default
    if (o$type == "numeric") v <- suppressWarnings(as.numeric(v))
    if (o$type == "numeric" && (length(v) == 0 || is.na(v))) v <- o$default   # emptied input box
    if (o$type == "logical") v <- isTRUE(v)
    if (o$name %in% c("n_boot", "seed", "nthreads", "n_eval_z", "ns_df")) v <- as.integer(round(v))
    dflt <- tryCatch(eval(pkg[[o$name]]), error = function(e) NULL)
    if (o$name %in% ALWAYS_SHOW || !isTRUE(all.equal(v, dflt, check.attributes = FALSE)))
      args[[o$name]] <- v
  }
  args
}

lit <- function(v) {
  if (is.character(v)) {
    q <- paste0('"', gsub('"', '\\"', v, fixed = TRUE), '"')
    return(if (length(q) == 1) q else paste0("c(", paste(q, collapse = ", "), ")"))
  }
  if (is.logical(v)) return(if (length(v) == 1) as.character(v) else paste0("c(", paste(v, collapse = ", "), ")"))
  if (is.integer(v)) return(paste(v, collapse = ", "))
  out <- vapply(v, function(x) format(x, digits = 15), "")
  if (length(out) == 1) out else paste0("c(", paste(out, collapse = ", "), ")")
}

call_code <- function(method, args, data_var = "data", var = "fit") {
  fn <- METHODS[[method]]$fn
  lines <- c(sprintf("  data = %s", data_var), sprintf("  %s = %s", names(args), vapply(args, lit, "")))
  paste0(var, " <- ", fn,"(\n", paste(lines, collapse = ",\n"), ")")
}

itt_code <- function(method, map, data_var = "data") {
  m <- METHODS[[method]]
  st <- if (nonempty(map$stratum)) paste0(" + strata(", paste(map$stratum, collapse = ", "), ")") else ""
  if (m$format == "subject") {
    sprintf(paste0('itt <- coxph(Surv(%s, %s) ~ %s%s, data = %s, ties = "efron")\n',
                   'survdiff(Surv(%s, %s) ~ %s%s, data = %s)   # log-rank p-value'),
            map$time, map$event, map$treat, st, data_var, map$time, map$event, map$treat, st, data_var)
  } else {
    paste0(sprintf('one <- %s[order(%s$%s, %s$%s), ]\n', data_var, data_var, map$id, data_var, map$tstop),
           sprintf('one <- one[!duplicated(one$%s, fromLast = TRUE), ]   # last interval per patient\n', map$id),
           sprintf('itt <- coxph(Surv(%s, %s) ~ %s%s, data = one, ties = "efron")\n', map$tstop, map$event, map$treat, st),
           sprintf('survdiff(Surv(%s, %s) ~ %s%s, data = one)   # log-rank p-value', map$tstop, map$event, map$treat, st))
  }
}

make_script <- function(method, args, map, data_code, prep_code, truth_code = NULL, args0 = NULL) {
  v <- as.character(utils::packageVersion("trtswitch"))
  c(sprintf("# %s with trtswitch %s, generated by the trtswitch Shiny app on %s", METHODS[[method]]$title, v,
            format(Sys.Date())),
    sprintf("# %s", R.version.string),
    "library(trtswitch)",
    "library(survival)",
    "",
    "# ---- data ----------------------------------------------------------------",
    data_code,
    prep_code,
    "",
    "# ---- adjusted analysis -------------------------------------------------------",
    call_code(method, args),
    "summary(fit)   # NICE TSD 24 reporting items",
    "plot(fit)      # diagnostics",
    "c(hr = fit$hr, lower = fit$hr_CI[1], upper = fit$hr_CI[2])",
    if (!is.null(args0)) c("", "# the same analysis without re-censoring (NICE TSD 24 asks for both)",
                           call_code(method, args0, var = "fit0"),
                           "c(hr = fit0$hr, lower = fit0$hr_CI[1], upper = fit0$hr_CI[2])"),
    "",
    "# ---- ITT reference -------------------------------------------------------------",
    itt_code(method, args),
    if (!is.null(truth_code)) c("", sprintf("%s   # true hazard ratio without switching (simulated data)", truth_code)),
    "",
    "sessionInfo()")
}

# ---- running ------------------------------------------------------------
# The call is built from symbols (rpsftm(data = data, id = "id", ...)) rather
# than with do.call(), so that fit$call, and the "Call:" printed by summary(),
# is the short call of the exported script instead of the function body and
# the whole data frame.
run_method <- function(method, data, args) {
  env <- new.env(parent = asNamespace("trtswitch"))
  env$data <- data
  cl <- as.call(c(as.name(METHODS[[method]]$fn), list(data = quote(data)), args))
  warns <- character()
  t0 <- Sys.time()
  fit <- withCallingHandlers(
    eval(cl, envir = env),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
  list(fit = fit, warnings = unique(warns), seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

# The trtswitch calls of one analysis: the main run and, if asked, the same
# run without re-censoring. A job function: it runs in a daemon or in-process
# (see async.R), so it uses only its arguments.
job_analysis <- function(method, data, args, args0 = NULL) {
  main <- tryCatch(run_method(method, data, args), error = function(e) job_error(conditionMessage(e)))
  out <- list(main = main)
  if (!is.null(args0) && !is_job_error(main))
    out$fit0 <- tryCatch(run_method(method, data, args0), error = function(e) job_error(conditionMessage(e)))
  out
}

# the same arguments without re-censoring, or NULL when the method has no
# re-censoring or it is already off
norecensor_args <- function(method, args) {
  if (!"recensor" %in% names(method_options(method)) || !isTRUE(args$recensor)) return(NULL)
  a <- modifyList(args, list(recensor = FALSE))
  a$admin_recensor_only <- NULL
  a
}

itt_reference <- function(method, data, map) {
  m <- METHODS[[method]]
  d <- data
  time <- map$time
  if (m$format == "counting") {
    d <- d[order(d[[map$id]], d[[map$tstop]]), ]
    d <- d[!duplicated(d[[map$id]], fromLast = TRUE), ]
    time <- map$tstop
  }
  rhs <- map$treat
  if (nonempty(map$stratum)) rhs <- paste0(rhs, " + strata(", paste(map$stratum, collapse = ", "), ")")
  f <- stats::as.formula(sprintf("survival::Surv(%s, %s) ~ %s", time, map$event, rhs))
  cx <- survival::coxph(f, data = d, ties = "efron")
  lr <- survival::survdiff(f, data = d)
  b <- stats::coef(cx)[[1]]; se <- sqrt(stats::vcov(cx)[1, 1])
  z <- stats::qnorm(0.975)
  list(hr = exp(b), lower = exp(b - z * se), upper = exp(b + z * se),
       p = stats::pchisq(lr$chisq, df = 1, lower.tail = FALSE),
       n = nrow(d), events = sum(d[[map$event]] == 1, na.rm = TRUE))
}

# ---- summaries ----------------------------------------------------------
fmt <- function(x, d = 2) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = d))
fmt_p <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
# "p < 0.001" or "p = 0.056"
p_label <- function(p, prefix = "p") ifelse(is.na(p), "", ifelse(p < 0.001, sprintf("%s < 0.001", prefix), sprintf("%s = %s", prefix, fmt_p(p))))

estimate_table <- function(method, fit, itt, truth = NULL) {
  rows <- data.frame(
    Analysis = c("ITT, unadjusted (Cox; log-rank p)", paste0(METHODS[[method]]$label, ", adjusted")),
    `HR (95% CI)` = c(sprintf("%s (%s, %s)", fmt(itt$hr), fmt(itt$lower), fmt(itt$upper)),
                      sprintf("%s (%s, %s)", fmt(fit$hr), fmt(fit$hr_CI[1]), fmt(fit$hr_CI[2]))),
    p = c(fmt_p(itt$p), fmt_p(fit$pvalue)),
    `Interval` = c("Cox model", fit$hr_CI_type %||% ""),
    check.names = FALSE, stringsAsFactors = FALSE)
  if (!is.null(fit$psi) && length(fit$psi) == 1 && !is.na(fit$psi)) {
    ci <- fit$psi_CI
    rows <- rbind(rows, data.frame(
      Analysis = "psi (trtswitch sign: psi < 0 means benefit)",
      `HR (95% CI)` = sprintf("%s (%s, %s)", fmt(fit$psi, 3), fmt(ci[1], 3), fmt(ci[2], 3)),
      p = "", Interval = fit$psi_CI_type %||% "", check.names = FALSE, stringsAsFactors = FALSE))
    rows <- rbind(rows, data.frame(
      Analysis = "e^psi, factor applied to time on the switched-to treatment",
      `HR (95% CI)` = sprintf("%s (%s, %s)", fmt(exp(fit$psi), 3), fmt(exp(ci[1]), 3), fmt(exp(ci[2]), 3)),
      p = "", Interval = fit$psi_CI_type %||% "", check.names = FALSE, stringsAsFactors = FALSE))
  }
  if (!is.null(truth)) rows <- rbind(rows, data.frame(
    Analysis = "True HR without switching (simulation)", `HR (95% CI)` = fmt(truth), p = "", Interval = "",
    check.names = FALSE, stringsAsFactors = FALSE))
  rows
}

n_failed <- function(fit) if (is.null(fit$fail_boots)) 0L else sum(as.integer(fit$fail_boots), na.rm = TRUE)

minimum_set <- function(method, fit, args, seconds) {
  es <- fit$event_summary
  ctl <- if (!is.null(es)) es[es$treated == 0, , drop = FALSE] else NULL
  lost <- if (!is.null(ctl) && nrow(ctl) && all(c("event_n", "event_out_n") %in% names(ctl)))
    ctl$event_n - ctl$event_out_n else NA
  diag <- switch(method,
    rpsftm = sprintf("Z(psi) grid; roots found: %d", length(fit$psi_roots %||% numeric())),
    tsegest = sprintf("Z(psi) for the switching-model coefficient; roots found: %d", length(fit$psi_roots %||% numeric())),
    ipe = "AFT residuals (p_res)", tsesimp = "Stage-1 AFT residuals (p_res)",
    ipcw = , msm = {
      w <- fit$weight_summary
      if (!is.null(w)) sprintf("Weights in the control arm: median %.2f, max %.2f", w$Median[1], w$Max[1]) else "Weights (p_w)"
    })
  data.frame(
    Item = c("Diagnostics", "Counterfactual or weighted KM by arm",
             if (method %in% c("ipcw", "msm")) "Control events after censoring at switch" else "Control events lost to re-censoring",
             "Failed bootstrap replicates", "Software, version, seed"),
    `In this run` = c(
      diag,
      "Plots tab (p_kmstar / p_km)",
      if (is.na(lost)) "not available" else sprintf("%d of %d", as.integer(lost), as.integer(ctl$event_n)),
      if (isTRUE(args$boot)) sprintf("%d of %d", n_failed(fit), as.integer(args$n_boot)) else "no bootstrap (interval treats the estimated parameter as known)",
      sprintf("R %s; trtswitch %s; seed %s; %.1f s", getRversion(), utils::packageVersion("trtswitch"),
              if (isTRUE(args$boot)) args$seed else "n/a", seconds)),
    check.names = FALSE, stringsAsFactors = FALSE)
}

# summary(fit) as text, without the "Call:" block (the R code tab shows the call)
summary_text <- function(fit) {
  lines <- utils::capture.output(print(summary(fit)))
  i <- match("Call:", lines)
  if (is.na(i)) return(lines)
  j <- i
  while (j < length(lines) && nzchar(trimws(lines[j + 1]))) j <- j + 1
  lines[-(i:min(length(lines), j + 1))]
}

fit_plots <- function(fit) {
  p <- tryCatch(plot(fit), error = function(e) list())
  if (inherits(p, "ggplot")) p <- list(plot = p)
  Filter(function(x) inherits(x, "ggplot"), p)
}

PLOT_TITLES <- c(
  p_z = "Z(psi) over the search range: the estimate is where Z crosses 0",
  p_kmstar = "Counterfactual untreated survival by randomized arm",
  p_km = "Kaplan-Meier: experimental arm observed, control arm counterfactual",
  p_res = "Residuals of the AFT model",
  p_km_switch = "Time from the secondary baseline to switching (control arm)",
  p_w = "Distribution of the weights")

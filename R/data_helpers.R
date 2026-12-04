# Data steps offered on the Data tab. Each takes the current data and returns
# list(data, code): the new data, and the R code that makes the same change,
# which is appended to the data code of the exported script. Column names in
# the code are written with [[ ]] so that any name works.

qs <- function(x) paste0('"', x, '"')
colref <- function(v) sprintf('data[[%s]]', qs(v))

# rx: the share of follow-up on the experimental treatment. Control patients
# who switch get (time - switch time) / time; experimental patients who switch
# (two-way switching: they leave the experimental treatment) get
# switch time / time; everyone else 1 (experimental) or 0 (control).
helper_rx <- function(data, time, treat, experimental, swtrt, swtrt_time, name = "rx") {
  code <- c(
    sprintf('# rx: share of follow-up on the experimental treatment (%s = "%s" is experimental)', treat, experimental),
    sprintf('sw <- as.logical(%s) & !is.na(%s)', colref(swtrt), colref(swtrt_time)),
    sprintf('exp_arm <- as.character(%s) == "%s"', colref(treat), experimental),
    sprintf('data[[%s]] <- ifelse(exp_arm, ifelse(sw, %s / %s, 1), ifelse(sw, (%s - %s) / %s, 0))',
            qs(name), colref(swtrt_time), colref(time), colref(time), colref(swtrt_time), colref(time)),
    sprintf('data[[%s]] <- pmin(1, pmax(0, data[[%s]]))', qs(name), qs(name)))
  env <- new.env(); env$data <- data
  eval(parse(text = code), envir = env)
  list(data = env$data, code = code)
}

# C, the administrative censoring time: data cut-off minus randomization
# (+ 1 day), for every patient, in the time unit of the analysis
UNIT_DAYS <- c(days = 1, weeks = 7, months = 30.4375, years = 365.25)
helper_censor <- function(data, randdt, dcut, dcut_is_column = FALSE, unit = "days", name = "censor_time") {
  for (v in c(randdt, if (dcut_is_column) dcut)) if (is.numeric(data[[v]]) && !inherits(data[[v]], "Date"))
    stop(sprintf("%s is a number, not a date. Convert it to a date first (SAS dates count days from 1960-01-01).", v))
  d_rand <- sprintf('as.Date(%s)', colref(randdt))
  d_cut <- if (dcut_is_column) sprintf('as.Date(%s)', colref(dcut)) else sprintf('as.Date("%s")', format(as.Date(dcut)))
  div <- UNIT_DAYS[[unit]]
  code <- c(
    sprintf('# administrative censoring time C = data cut-off - randomization + 1 day, in %s', unit),
    sprintf('data[[%s]] <- (as.numeric(%s - %s) + 1)%s', qs(name), d_cut, d_rand,
            if (div == 1) "" else sprintf(' / %s', format(div))))
  env <- new.env(); env$data <- data
  eval(parse(text = code), envir = env)
  if (all(is.na(env$data[[name]]))) stop("Could not compute C: check that the columns are dates (or ISO text such as 2024-01-31).")
  list(data = env$data, code = code)
}

# one row per patient from counting-process data: the last interval, with
# `at_pd` covariates taken at the last interval that starts on or before
# progression (the secondary baseline), as in the tsesimp vignette
helper_collapse <- function(data, id, tstart, tstop, at_pd = character(), pd_time = "") {
  code <- c('# one row per patient: the last interval',
            sprintf('data <- data[order(%s, %s), ]', colref(id), colref(tstop)),
            sprintf('last <- data[!duplicated(%s, fromLast = TRUE), ]', colref(id)))
  if (length(at_pd) && nonempty(pd_time)) {
    code <- c(code,
      '# covariates at the last interval starting on or before progression',
      sprintf('pre <- data[is.na(%s) | %s <= %s, ]', colref(pd_time), colref(tstart), colref(pd_time)),
      sprintf('pre <- pre[!duplicated(pre[[%s]], fromLast = TRUE), c(%s)]', qs(id), paste(qs(c(id, at_pd)), collapse = ", ")),
      sprintf('last <- merge(last[, setdiff(names(last), c(%s))], pre, by = %s, all.x = TRUE)', paste(qs(at_pd), collapse = ", "), qs(id)))
  }
  code <- c(code, sprintf('last$time <- last[[%s]]', qs(tstop)), 'data <- as.data.frame(last)')
  env <- new.env(); env$data <- data
  eval(parse(text = code), envir = env)
  list(data = env$data, code = code)
}

# secondary baseline at the switch for patients who switched without, or
# before, progression: the recode of the tsesimp vignette
helper_sb_at_switch <- function(data, pd, pd_time, swtrt, swtrt_time) {
  code <- c(
    '# secondary baseline at the switch when switching came without, or before, progression (tsesimp vignette)',
    sprintf('sw <- as.logical(%s) & !is.na(%s); prog <- as.logical(%s)', colref(swtrt), colref(swtrt_time), colref(pd)),
    sprintf('%s <- ifelse(sw & !prog, %s, %s)', colref(pd_time), colref(swtrt_time), colref(pd_time)),
    sprintf('%s <- ifelse(sw & !prog, 1, as.integer(prog))', colref(pd)),
    sprintf('%s <- ifelse(sw & %s < %s, %s, %s)', colref(pd_time), colref(swtrt_time), colref(pd_time), colref(swtrt_time), colref(pd_time)))
  env <- new.env(); env$data <- data
  eval(parse(text = code), envir = env)
  list(data = env$data, code = code)
}

# ---- ADaM: adsl + time-dependent covariates, through trtswitch::preptdc ----
PREPTDC_VARS <- c(id = "SUBJID", randdt = "RANDDT", trtsdt = "TRTSDT", pddt = "PDDT", xodt = "XODT",
                  osdt = "OSDT", died = "DIED", dcutdt = "DCUTDT", paramcd = "PARAMCD", adt = "ADT", aval = "AVAL")
PREPTDC_DATES <- c("randdt", "trtsdt", "pddt", "xodt", "osdt", "dcutdt")

# `adsl_code` / `adtdc_code` rebuild the inputs in a script; vars as PREPTDC_VARS
helper_preptdc <- function(adsl, adtdc, vars = PREPTDC_VARS, nodup = TRUE,
                           adsl_code = "adsl <- trtswitch::adsl", adtdc_code = "adtdc <- trtswitch::adtdc") {
  code <- c(adsl_code, adtdc_code)
  # preptdc needs every date in the same class. Dates read from csv arrive as
  # text, and Excel can mix text and date-times: then convert all to Date.
  dcols <- intersect(unname(vars[PREPTDC_DATES]), names(adsl))
  adt <- vars[["adt"]]
  cls <- c(vapply(dcols, function(v) class(adsl[[v]])[1], ""), if (adt %in% names(adtdc)) class(adtdc[[adt]])[1])
  if (length(unique(cls)) > 1 || any(!cls %in% c("Date", "POSIXct"))) {
    conv <- dcols[vapply(dcols, function(v) !inherits(adsl[[v]], "Date"), TRUE)]
    if (length(conv)) code <- c(code, sprintf('adsl[c(%s)] <- lapply(adsl[c(%s)], as.Date)',
                                              paste(qs(conv), collapse = ", "), paste(qs(conv), collapse = ", ")))
    if (adt %in% names(adtdc) && !inherits(adtdc[[adt]], "Date"))
      code <- c(code, sprintf('adtdc[[%s]] <- as.Date(adtdc[[%s]])', qs(adt), qs(adt)))
  }
  non_default <- vars[vars != PREPTDC_VARS[names(vars)]]
  extra <- c(if (length(non_default)) sprintf('%s = %s', names(non_default), qs(non_default)),
             if (!isTRUE(nodup)) "nodup = FALSE")
  code <- c(code, sprintf('data <- as.data.frame(trtswitch::preptdc(adsl, adtdc%s))',
                          if (length(extra)) paste0(", ", paste(extra, collapse = ", ")) else ""))
  env <- new.env(); env$adsl <- adsl; env$adtdc <- adtdc
  eval(parse(text = code[-(1:2)]), envir = env)
  list(data = env$data, code = code)
}

# One-click sensitivity analyses: the analysis as run, then the same analysis
# with one setting changed at a time. By default without the bootstrap, so
# that it takes seconds: compare the estimates, not the intervals, which are
# then too narrow. With boot = TRUE every variant is bootstrapped as the base.

AFT_VARIANTS <- list(
  "AFT distribution: Weibull" = list(aft_dist = "weibull"),
  "AFT distribution: log-logistic" = list(aft_dist = "loglogistic"),
  "AFT distribution: log-normal" = list(aft_dist = "lognormal"),
  "AFT distribution: exponential" = list(aft_dist = "exponential"))
WEIGHT_VARIANTS <- list(
  "Unstabilized weights" = list(stabilized_weights = FALSE),
  "Weights truncated at the 99th percentile" = list(trunc = 0.01, trunc_upper_only = TRUE),
  "Weights truncated at the 95th percentile" = list(trunc = 0.05, trunc_upper_only = TRUE))
NORECENSOR <- list("Without re-censoring" = list(recensor = FALSE, admin_recensor_only = NULL))
# the common treatment effect: a smaller effect in control-arm switchers (trtswitch >= 0.2.9)
MODIFIER_VARIANTS <- list(
  "Smaller effect in control-arm switchers (treat_modifier 0.8)" = list(treat_modifier = 0.8),
  "Smaller effect in control-arm switchers (treat_modifier 0.5)" = list(treat_modifier = 0.5))

sensitivity_variants <- function(method, args) {
  v <- switch(method,
    rpsftm = c(list(
      "g-estimation test: log-rank" = list(psi_test = "logrank", aft_dist = NULL),
      "g-estimation test: Cox model (phreg)" = list(psi_test = "phreg", aft_dist = NULL),
      "g-estimation test: Weibull AFT (lifereg)" = list(psi_test = "lifereg", aft_dist = "weibull")), MODIFIER_VARIANTS, NORECENSOR),
    ipe = c(AFT_VARIANTS, MODIFIER_VARIANTS, NORECENSOR),
    tsesimp = c(AFT_VARIANTS, NORECENSOR),
    tsegest = c(list(
      "Switching model: time as a spline, 3 df" = list(ns_df = 3L),
      "Switching model: time linear (1 df)" = list(ns_df = 1L),
      "Switching model: time as a spline, 5 df" = list(ns_df = 5L),
      "Switching model: Firth penalized likelihood" = list(firth = TRUE)), NORECENSOR),
    ipcw = c(WEIGHT_VARIANTS, list(
      "Switching model: pooled logistic" = list(logistic_switching_model = TRUE),
      "Switching model: Cox" = list(logistic_switching_model = FALSE))),
    msm = WEIGHT_VARIANTS,
    list())
  # drop the variants that change nothing (the setting as run, whether set
  # explicitly or left at the package default) or do not apply
  keep <- vapply(v, function(ch) {
    if ("recensor" %in% names(ch) && !isTRUE(args$recensor)) return(FALSE)
    !all(vapply(names(ch), function(nm) {
      if (is.null(ch[[nm]])) return(TRUE)        # removing an argument that does not apply
      isTRUE(all.equal(arg_value(method, nm, args), ch[[nm]], check.attributes = FALSE))
    }, TRUE))
  }, TRUE)
  v[keep]
}

# the value an argument takes in a call: as passed, or the package default
arg_value <- function(method, name, args) {
  if (!is.null(args[[name]])) return(args[[name]])
  f <- formals(getExportedValue("trtswitch", METHODS[[method]]$fn))
  if (!name %in% names(f)) return(NULL)
  v <- tryCatch(eval(f[[name]]), error = function(e) NULL)
  if (is.character(v) && length(v) > 1) v[1] else v      # match.arg-style choices
}

# A job function (runs in a daemon or in-process): the base and each variant.
run_sensitivity <- function(method, data, args, boot = FALSE) {
  base <- args
  if (!boot) base$boot <- FALSE
  variants <- c(list("Analysis as run" = list()), sensitivity_variants(method, args))
  rows <- list(); calls <- character()
  for (i in seq_along(variants)) {
    a <- utils::modifyList(base, variants[[i]])
    lab <- names(variants)[i]
    calls <- c(calls, sprintf("# %s", lab), call_code(method, a, var = sprintf("sens%d", i)))
    r <- tryCatch(run_method(method, data, a), error = function(e) e)
    rows[[i]] <- if (inherits(r, "error"))
      data.frame(label = lab, hr = NA_real_, lo = NA_real_, hi = NA_real_, type = "", seconds = NA_real_,
                 error = conditionMessage(r), stringsAsFactors = FALSE)
    else data.frame(label = lab, hr = r$fit$hr, lo = r$fit$hr_CI[1], hi = r$fit$hr_CI[2],
                    type = r$fit$hr_CI_type %||% "", seconds = r$seconds, error = "", stringsAsFactors = FALSE)
  }
  list(rows = do.call(rbind, rows), calls = calls, boot = boot, method = method)
}

sensitivity_plot_rows <- function(sens, itt = NULL) {
  r <- sens$rows[is.finite(sens$rows$hr), , drop = FALSE]
  out <- data.frame(label = sprintf("%s\n%s", r$label, ci_text(r$hr, r$lo, r$hi)), hr = r$hr, lo = r$lo, hi = r$hi,
                    role = ifelse(r$label == "Analysis as run", "adjusted", "method"), stringsAsFactors = FALSE)
  if (!is.null(itt)) out <- rbind(data.frame(label = sprintf("ITT, unadjusted\n%s", ci_text(itt$hr, itt$lower, itt$upper)),
                                             hr = itt$hr, lo = itt$lower, hi = itt$upper, role = "itt",
                                             stringsAsFactors = FALSE), out)
  out
}

sensitivity_table <- function(sens) {
  r <- sens$rows
  base <- r$hr[r$label == "Analysis as run"][1]
  data.frame(Analysis = r$label,
             `HR (95% CI)` = ifelse(is.finite(r$hr), ci_text(r$hr, r$lo, r$hi), "failed"),
             `Change from the analysis as run` = ifelse(is.finite(r$hr) & is.finite(base) & r$label != "Analysis as run",
                                                        sprintf("%+.0f%%", 100 * (r$hr / base - 1)), ""),
             Note = ifelse(nzchar(r$error), r$error, ""),
             check.names = FALSE, stringsAsFactors = FALSE)
}

sensitivity_story <- function(sens) {
  r <- sens$rows[is.finite(sens$rows$hr), , drop = FALSE]
  if (nrow(r) < 2) return("The variants did not run; see the table.")
  s <- if (fmt(min(r$hr)) == fmt(max(r$hr)))
    sprintf("Across %d variants of the %s analysis, the hazard ratio stays at %s: none of these choices drives the result.",
            nrow(r) - 1, METHODS[[sens$method]]$label, fmt(min(r$hr)))
  else sprintf("Across %d variants of the %s analysis, the hazard ratio ranges from %s to %s (as run: %s).",
               nrow(r) - 1, METHODS[[sens$method]]$label, fmt(min(r$hr)), fmt(max(r$hr)),
               fmt(r$hr[r$label == "Analysis as run"][1]))
  if (!isTRUE(sens$boot)) s <- paste(s, "The intervals here are not bootstrapped and are too narrow: compare the estimates.")
  if (any(nzchar(sens$rows$error))) s <- paste(s, sprintf("%d variant(s) failed; see the table.", sum(nzchar(sens$rows$error))))
  s
}

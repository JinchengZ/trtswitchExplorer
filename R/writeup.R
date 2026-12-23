# Methods and results text for a report or an article, written from one run:
# the settings trtswitch used (fit$settings, with the package defaults filled
# in) and the numbers it returned. Past tense, measured wording; variable
# names are kept as they are in the data, for the user to replace.

PSI <- "\u03c8"
WRITEUP_REF <- c(rpsftm = "Robins and Tsiatis, 1991", ipe = "Branson and Whitehead, 2002",
                 tsesimp = "Latimer et al., 2017", tsegest = "Latimer et al., 2020",
                 ipcw = "Robins and Finkelstein, 2000", msm = "Robins, Hern\u00e1n and Brumback, 2000")
WRITEUP_TITLE <- c(rpsftm = "the rank preserving structural failure time model",
                   ipe = "iterative parameter estimation", tsesimp = "the simple two-stage method",
                   tsegest = "two-stage estimation with g-estimation",
                   ipcw = "inverse probability of censoring weights", msm = "a marginal structural model")
# the abbreviations of the JSS article
WRITEUP_ABBR <- c(rpsftm = "RPSFTM", ipe = "IPE", tsesimp = "TSEsimp", tsegest = "TSEgest", ipcw = "IPCW", msm = "MSM")
AFT_NAME <- c(weibull = "Weibull", loglogistic = "log-logistic", lognormal = "log-normal", exponential = "exponential")

wu_and <- function(x) {
  x <- x[nzchar(x)]
  if (length(x) <= 1) return(paste(x, collapse = ""))
  paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
}
# model terms in words: a*b gives a, b and the interaction of a and b; a:b the interaction alone
wu_term <- function(t) {
  t <- trimws(t)
  inter <- function(p) paste("the interaction of", wu_and(p))
  if (grepl("*", t, fixed = TRUE)) { p <- trimws(strsplit(t, "*", fixed = TRUE)[[1]]); return(c(p, inter(p))) }
  if (grepl(":", t, fixed = TRUE)) return(inter(trimws(strsplit(t, ":", fixed = TRUE)[[1]])))
  t
}
wu_vars <- function(x) {
  x <- unlist(x); x <- x[!is.na(x) & nzchar(x)]
  if (!length(x)) return("")
  wu_and(unique(unlist(lapply(x, wu_term))))
}
wu_num <- function(x, d = 3) formatC(x, format = "f", digits = d)
wu_ci <- function(est, lo, hi, d = 2, level = 95) sprintf("%s (%s%% CI %s, %s)", fmt(est, d), level, fmt(lo, d), fmt(hi, d))
wu_aft <- function(s) { a <- s$aft_dist %||% "weibull"; AFT_NAME[[a]] %||% a }

# the arms in which switching was adjusted for
wu_arms <- function(fit) {
  es <- fit$event_summary
  arms <- if (!is.null(es) && !is.null(es$switch_n)) es$treated[es$switch_n > 0] else 0
  if (all(c(0, 1) %in% arms)) "both arms" else if (identical(as.numeric(arms), 1)) "the experimental arm" else "the control arm"
}

# patients who switched with no progression recorded, or before it (their
# secondary baseline is the switch date)
sb_at_switch_n <- function(data, map) {
  need <- c("id", "pd", "pd_time", "swtrt", "swtrt_time")
  if (is.null(data) || !all(vapply(need, function(k) nonempty(map[[k]]), TRUE))) return(NA_integer_)
  d <- data[!duplicated(data[[map$id]], fromLast = TRUE), , drop = FALSE]
  sw <- as.integer(d[[map$swtrt]]) == 1 & !is.na(d[[map$swtrt_time]])
  pd <- as.integer(d[[map$pd]]) == 1
  as.integer(sum(sw & (is.na(pd) | !pd | d[[map$swtrt_time]] < d[[map$pd_time]]), na.rm = TRUE))
}

wu_level <- function(s) round(100 * (1 - (s$alpha %||% 0.05)))

wu_recensor <- function(s, fit, fit0) {
  if (!isTRUE(s$recensor)) return("Counterfactual survival times were not re-censored.")
  times <- if (isTRUE(s$admin_recensor_only)) "administrative censoring time" else "censoring time"
  paste0(sprintf("The counterfactual survival times of all patients in %s were re-censored at their %s, rescaled by the estimated time ratio.",
                 wu_arms(fit), times),
         if (!is.null(fit0)) " The analysis was repeated without re-censoring." else "")
}

wu_outcome <- function(s, weighted = FALSE, extra = "") {
  cov <- wu_vars(s$base_cov); strat <- wu_vars(s$stratum)
  sprintf("The hazard ratio was estimated with a %sCox model%s%s%s.", if (weighted) "weighted " else "",
          if (nzchar(extra)) paste0(" ", extra) else "",
          if (nzchar(cov)) paste0(", adjusted for ", cov) else "",
          if (nzchar(strat)) paste0(", stratified by ", strat) else "")
}

wu_weights <- function(s) {
  w <- if (isTRUE(s$stabilized_weights)) "Stabilized weights were used" else "Unstabilized weights were used"
  tr <- s$trunc %||% 0
  if (tr > 0) w <- paste0(w, if (isTRUE(s$trunc_upper_only)) sprintf(", truncated at the %s quantile", wu_num(1 - tr, 2))
                         else sprintf(", truncated at the %s and %s quantiles", wu_num(tr, 2), wu_num(1 - tr, 2)))
  paste0(w, ".")
}

# "a pooled logistic regression (with a natural cubic spline for time, 3 degrees of freedom)"
wu_switch_model <- function(s, logistic = TRUE) {
  extras <- c(if ((s$ns_df %||% 0) > 0) sprintf("a natural cubic spline for time, %s degrees of freedom", s$ns_df),
              if (isTRUE(s$firth)) "Firth's penalized likelihood")
  paste0(if (logistic) "a pooled logistic regression" else "a Cox model",
         if (length(extras)) sprintf(" (with %s)", paste(extras, collapse = "; ")) else "")
}

wu_interval <- function(method, fit, s, args) {
  lev <- wu_level(s)
  if (isTRUE(s$boot %||% args$boot)) {
    nb <- as.integer(s$n_boot %||% args$n_boot); nf <- n_failed(fit)
    return(sprintf("The %d%% confidence interval was obtained by bootstrapping the whole procedure (%s resamples, seed %s)%s.",
                   lev, format(nb, big.mark = ","), format(s$seed %||% args$seed), if (nf > 0) sprintf("; %d resamples failed", nf) else ""))
  }
  type <- fit$hr_CI_type %||% ""
  if (grepl("log-rank p-value", type, fixed = TRUE))
    return(sprintf("The %d%% confidence interval was chosen to preserve the p-value of the ITT log-rank test.", lev))
  what <- switch(method, tsesimp = , tsegest = "the first stage", ipcw = , msm = "the estimated weights", "the estimated causal parameter")
  sprintf("The %d%% confidence interval is from the %sCox model and does not reflect the uncertainty in %s.",
          lev, if (method %in% c("ipcw", "msm")) "weighted " else "", what)
}

CTE <- "The method assumes a common treatment effect: the effect of the experimental treatment is the same whether it is received from randomization or after switching."

wu_modifier <- function(s) if (!is.null(s$treat_modifier) && s$treat_modifier != 1)
  sprintf("For control-arm switchers, the treatment effect was multiplied by %s on the log time-ratio scale, as a sensitivity analysis of the common treatment effect.", format(s$treat_modifier))

wu_secondary_baseline <- function(s, r) {
  k <- sb_at_switch_n(r$data, r$map)
  sprintf("The secondary baseline was disease progression (%s)%s.", wu_vars(s$pd_time),
          if (!is.na(k) && k > 0) sprintf("; for the %d patients who switched with no progression recorded, or before it, it was the date of switching", k) else "")
}

writeup_methods <- function(r) {
  m <- r$method; fit <- r$fit; s <- modifyList(as.list(r$args), fit$settings %||% list())
  intro <- sprintf("Treatment switching was adjusted for with %s (%s; %s).", WRITEUP_TITLE[[m]], WRITEUP_ABBR[[m]], WRITEUP_REF[[m]])
  body <- switch(m,
    rpsftm = {
      test <- switch(s$psi_test %||% "logrank", logrank = "a log-rank test", phreg = "a Wald test from a Cox model",
                     lifereg = sprintf("a Wald test from a %s accelerated failure time model", wu_aft(s)))
      strat <- wu_vars(s$stratum)
      c(CTE, sprintf("Exposure was the proportion of follow-up on the experimental treatment (%s).", wu_vars(s$rx)),
        sprintf("The causal parameter %s was estimated by g-estimation with %s%s, using %s over [%s, %s].", PSI, test,
                if (nzchar(strat)) paste0(" stratified by ", strat) else "",
                if (isTRUE(s$gridsearch)) "a grid search" else "root finding", format(s$low_psi), format(s$hi_psi)),
        wu_modifier(s), wu_recensor(s, fit, r$fit0), wu_outcome(s, extra = "of the counterfactual survival times"))
    },
    ipe = c(CTE, sprintf("Exposure was the proportion of follow-up on the experimental treatment (%s).", wu_vars(s$rx)),
      sprintf("The causal parameter %s was estimated with a %s accelerated failure time model, iterating until %s equalled the negative of the treatment coefficient of the model refitted at %s.",
              PSI, wu_aft(s), PSI, PSI),
      wu_modifier(s), wu_recensor(s, fit, r$fit0), wu_outcome(s, extra = "of the counterfactual survival times")),
    tsesimp = {
      b2 <- wu_vars(s$base2_cov)
      c(wu_secondary_baseline(s, r),
        sprintf("In the first stage, survival after the secondary baseline was modeled in %s with a %s accelerated failure time model including a switching indicator%s.",
                wu_arms(fit), wu_aft(s), if (nzchar(b2)) paste0(" and ", b2) else ""),
        "For switchers, survival after the secondary baseline was rescaled by the estimated causal survival time ratio.",
        "The method assumes no unmeasured confounding of switching at the secondary baseline.",
        wu_recensor(s, fit, r$fit0), wu_outcome(s, extra = "of the counterfactual survival times"))
    },
    tsegest = c(wu_secondary_baseline(s, r),
      sprintf("After the secondary baseline, switching was modeled in %s with %s on %s.", wu_arms(fit), wu_switch_model(s), wu_vars(s$conf_cov)),
      sprintf("The causal parameter %s was estimated by g-estimation, as the value at which the martingale residual of the counterfactual survival time was not associated with switching in this model (%s over [%s, %s]).",
              PSI, if (isTRUE(s$gridsearch)) "grid search" else "root finding", format(s$low_psi), format(s$hi_psi)),
      "The method assumes no unmeasured confounding of switching, given the covariate history.",
      wu_recensor(s, fit, r$fit0), wu_outcome(s, extra = "of the counterfactual survival times")),
    ipcw = c(sprintf("Patients in %s were censored at switching, and follow-up before switching was weighted by the inverse of the probability of remaining unswitched.", wu_arms(fit)),
      sprintf("This probability was estimated with %s; the numerator model included %s, and the denominator model %s.",
              wu_switch_model(s, !isFALSE(s$logistic_switching_model)), wu_vars(s$numerator), wu_vars(s$denominator)),
      wu_weights(s), "The method assumes no unmeasured confounding of switching, and positivity.",
      wu_outcome(s, weighted = TRUE)),
    msm = c(sprintf("Switching in %s was modeled as a time-varying treatment, with inverse probability of treatment weights from %s; the numerator model included %s, and the denominator model %s.",
                    wu_arms(fit), wu_switch_model(s), wu_vars(s$numerator), wu_vars(s$denominator)),
      wu_weights(s), "The method assumes no unmeasured confounding of switching, and positivity.",
      wu_outcome(s, weighted = TRUE, extra = paste0("including the switch as a time-varying treatment",
                                                    if (isTRUE(s$treat_alt_interaction)) " and its interaction with the randomized treatment" else ""))))
  software <- sprintf("Analyses were performed in R %s with the trtswitch package, version %s (Lu, 2026).",
                      getRversion(), utils::packageVersion("trtswitch"))
  paste(c(intro, body, wu_interval(m, fit, s, r$args), software), collapse = " ")
}

writeup_results <- function(r) {
  m <- r$method; fit <- r$fit; s <- modifyList(as.list(r$args), fit$settings %||% list())
  lev <- wu_level(s); out <- character()
  if (m == "ipe") {
    cv <- ipe_convergence(fit)
    if (!is.null(cv) && !cv$ok) out <- c(out, sprintf(
      "IPE did not converge: %s = %s, whereas the model refitted at this value gave %s for the negative of the treatment coefficient; the IPE estimate should therefore not be reported.",
      PSI, wu_num(cv$psi, 4), wu_num(cv$refit, 4)))
  }
  es <- fit$event_summary
  arm_txt <- function(tr, name) {
    a <- es[es$treated == tr, , drop = FALSE]
    if (!nrow(a) || is.null(a$switch_n) || a$switch_n == 0) return(NULL)
    sprintf("in the %s arm, %d of %d patients (%s%%)", name, as.integer(a$switch_n), as.integer(a$n), fmt(a$switch_pct, 1))
  }
  if (!is.null(es)) {
    sw <- unlist(Filter(Negate(is.null), list(arm_txt(0, "control"), arm_txt(1, "experimental"))))
    if (length(sw)) { s1 <- paste(sw, collapse = ", and "); out <- c(out, paste0(toupper(substr(s1, 1, 1)), substring(s1, 2), " switched treatment.")) }
  }
  if (!is.null(r$itt)) out <- c(out, sprintf("The ITT hazard ratio was %s.", wu_ci(r$itt$hr, r$itt$lower, r$itt$upper, level = lev)))
  out <- c(out, sprintf("After adjustment with %s, the hazard ratio was %s.", WRITEUP_ABBR[[m]], wu_ci(fit$hr, fit$hr_CI[1], fit$hr_CI[2], level = lev)))
  if (m %in% c("rpsftm", "ipe", "tsesimp", "tsegest") && is.finite(fit$psi[1] %||% NA)) {
    ci <- fit$psi_CI; has_ci <- length(ci) >= 2 && all(is.finite(ci[1:2]))
    out <- c(out, sprintf("The estimated causal parameter was %s = %s%s, corresponding to a causal survival time ratio exp(-%s) of %s%s.",
      PSI, wu_num(fit$psi[1]), if (has_ci) sprintf(" (%d%% CI %s, %s)", lev, wu_num(ci[1]), wu_num(ci[2])) else "",
      PSI, wu_num(exp(-fit$psi[1]), 2), if (has_ci) sprintf(" (%s, %s)", wu_num(exp(-ci[2]), 2), wu_num(exp(-ci[1]), 2)) else ""))
  }
  if (!is.null(r$fit0)) out <- c(out, sprintf("Without re-censoring, the hazard ratio was %s.",
                                              wu_ci(r$fit0$hr, r$fit0$hr_CI[1], r$fit0$hr_CI[2], level = lev)))
  ctl <- if (!is.null(es)) es[es$treated == 0, , drop = FALSE]
  if (!is.null(ctl) && nrow(ctl) && all(c("event_n", "event_out_n") %in% names(ctl))) {
    lost <- as.integer(ctl$event_n - ctl$event_out_n)
    if (m == "ipcw") out <- c(out, sprintf("After censoring at switching, %d of %d control-arm events remained in the weighted analysis.",
                                           as.integer(ctl$event_out_n), as.integer(ctl$event_n)))
    else if (m != "msm" && isTRUE(s$recensor) && lost > 0)
      out <- c(out, sprintf("Re-censoring converted %d of %d control-arm events to censored observations.", lost, as.integer(ctl$event_n)))
  }
  if (m %in% c("ipcw", "msm") && !is.null(fit$weight_summary)) {
    ws <- fit$weight_summary
    w <- ws[ws$treated == 0, , drop = FALSE]
    if (nrow(w)) out <- c(out, sprintf("In the control arm, the %s weights had a median of %s and ranged from %s to %s.",
                                       if (isTRUE(s$stabilized_weights)) "stabilized" else "unstabilized",
                                       fmt(w$Median[1]), fmt(w$Min[1]), fmt(w$Max[1])))
  }
  if (!is.null(r$truth)) out <- c(out, sprintf("The true hazard ratio in the simulated trial was %s.", fmt(r$truth)))
  paste(out, collapse = " ")
}

writeup <- function(r) list(methods = writeup_methods(r), results = writeup_results(r))

writeup_plain <- function(w) paste0("Methods\n", w$methods, "\n\nResults\n", w$results, "\n")

write_writeup_docx <- function(file, w, title = "Treatment-switching adjustment") {
  d <- officer::read_docx()
  d <- officer::body_add_par(d, title, style = "heading 1")
  d <- officer::body_add_par(d, "Methods", style = "heading 2")
  d <- officer::body_add_par(d, w$methods, style = "Normal")
  d <- officer::body_add_par(d, "Results", style = "heading 2")
  d <- officer::body_add_par(d, w$results, style = "Normal")
  print(d, target = file)
  invisible(file)
}

# one sentence for the Compare tab: the range of the adjusted estimates
compare_summary_text <- function(rows, itt = NULL, truth = NULL) {
  ok <- rows[is.finite(rows$hr), , drop = FALSE]
  if (!nrow(ok)) return(NULL)
  lab <- unname(WRITEUP_ABBR[ok$method])
  rng <- if (nrow(ok) == 1) sprintf("the %s hazard ratio was %s", lab, fmt(ok$hr))
         else sprintf("the adjusted hazard ratios ranged from %s (%s) to %s (%s)",
                      fmt(min(ok$hr)), lab[which.min(ok$hr)], fmt(max(ok$hr)), lab[which.max(ok$hr)])
  paste0(sprintf("Across the %d method%s, ", nrow(ok), if (nrow(ok) > 1) "s" else ""), rng,
         if (!is.null(itt) && is.finite(itt)) sprintf(", against an ITT hazard ratio of %s", fmt(itt)) else "",
         if (!is.null(truth) && is.finite(truth)) sprintf(" and a true hazard ratio of %s", fmt(truth)) else "", ".")
}

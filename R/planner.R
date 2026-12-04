# SAP planner (draft decision aid, v0.1): questions answered before the data
# exist, a status for each method with the reasons, a suggested pair of
# analyses that rest on different assumptions, what the SAP should state, and
# draft SAP wording.
#
# The questions separate four things that the four screening questions of the
# method summary ask together: the estimand and the role of the analysis; the
# switching pattern (in particular WHEN switching can happen, which separates
# the two-stage methods from IPCW); the data that will exist; and the
# untestable assumptions. The rules are deliberately simple and say why.
# The RPSFTM and simple two-stage wording follows SAP drafts already reviewed;
# the IPE, two-stage g-estimation, IPCW and MSM wording is new.

PLAN_VERSION <- "0.1 (draft)"

PLAN_QUESTIONS <- list(
  list(id = "a_to", block = "Estimand and role", text = "What do patients switch to?",
       choices = c("The experimental treatment (crossover)" = "exp", "Another active therapy" = "other", "Both" = "both"), selected = "exp"),
  list(id = "a_arms", block = "Estimand and role", text = "Who can switch?",
       choices = c("Control arm only" = "ctl", "Both arms" = "both"), selected = "ctl"),
  list(id = "a_role", block = "Estimand and role", text = "What is the adjusted analysis for?",
       choices = c("Supplementary to the ITT primary analysis" = "supp", "A health technology assessment (for example NICE)" = "hta",
                   "A request from a regulator" = "request"), selected = "supp"),
  list(id = "a_stage", block = "Estimand and role", text = "Where are you?",
       choices = c("Planning: protocol or first SAP" = "plan", "Data available: SAP amendment or post hoc" = "data"), selected = "plan"),
  list(id = "b_when", block = "Switching pattern", text = "When can patients switch?",
       choices = c("Only after a defined event, usually progression" = "after_event", "At any time, also before progression" = "anytime"),
       selected = "after_event"),
  list(id = "b_gap", block = "Switching pattern", text = "After that event, when do they switch?",
       choices = c("Soon (for example, at the next visit)" = "soon", "Often after weeks or months" = "delay", "Not known yet" = "unknown"),
       selected = "soon", show_if = "b_when=after_event"),
  list(id = "b_share", block = "Switching pattern", text = "What share of eligible patients is expected to switch?",
       choices = c("Under about 30%" = "low", "About 30% to 70%" = "mid", "Over about 70%" = "high", "Not known yet" = "unknown"),
       selected = "mid"),
  list(id = "c_dates", block = "Data", text = "Will the date of the switch be recorded?",
       choices = c("Yes" = "yes", "No" = "no"), selected = "yes"),
  list(id = "c_event_cov", block = "Data", text = "Will prognostic covariates be measured at the event that allows switching (for example ECOG, LDH, tumor burden at progression)?",
       choices = c("Yes" = "yes", "Some" = "partly", "No" = "no"), selected = "yes"),
  list(id = "c_tv_cov", block = "Data", text = "Will they be measured repeatedly, at regular visits, until the switch?",
       choices = c("Yes" = "yes", "Some" = "partly", "No" = "no"), selected = "partly"),
  list(id = "d_cte", block = "Assumptions", text = "Would the switched-to treatment work as well as it does from randomization (a common treatment effect)?",
       choices = c("Plausible" = "yes", "Doubtful (for example, it is given later, or alone)" = "doubtful", "No" = "no"), selected = "doubtful"),
  list(id = "d_nuc", block = "Assumptions", text = "Do the measured covariates capture why patients switch (no unmeasured confounding)?",
       choices = c("Largely" = "yes", "Partly" = "partly", "No" = "no"), selected = "partly")
)

plan_defaults <- function() stats::setNames(lapply(PLAN_QUESTIONS, `[[`, "selected"), vapply(PLAN_QUESTIONS, `[[`, "", "id"))

PLAN_STATUS <- c(candidate = "Good fit", possible = "Possible, with conditions", not = "Not suitable")
PLAN_BADGE <- c(candidate = "text-bg-success", possible = "text-bg-warning", not = "text-bg-secondary")

# status and reasons for each method; `a` is a named list of answers
plan_assess <- function(a) {
  a <- modifyList(plan_defaults(), a)
  out <- list()
  add <- function(m, status, why) out[[m]] <<- list(method = m, status = status, why = why)
  worst <- function(...) { s <- c(...); if ("not" %in% s) "not" else if ("possible" %in% s) "possible" else "candidate" }

  # randomization-based: RPSFTM, IPE
  st <- "candidate"; why <- "Identifies the effect from randomization, with no model for the switching decision."
  if (a$c_dates == "no") { st <- "not"; why <- c(why, "Needs the switch dates to compute the time on treatment (rx).") }
  if (a$d_cte == "no") { st <- "not"; why <- c(why, "Rests on a common treatment effect, which is judged not to hold.") }
  else if (a$d_cte == "doubtful") { st <- worst(st, "possible"); why <- c(why, "The common treatment effect is doubtful: report it as a sensitivity analysis and vary the effect in the switchers.") }
  if (a$a_to %in% c("other", "both")) { st <- worst(st, "possible"); why <- c(why, "Switching to another therapy is adjusted only by assuming that it acts like the experimental treatment; state this in the SAP.") }
  if (a$b_share == "high") why <- c(why, "Copes with a high share of switching.")
  if (a$a_arms == "both") why <- c(why, "Switching in both arms: rx counts the time on the experimental treatment in each arm.")
  add("rpsftm", st, why)
  ipe_st <- if (st == "candidate") "possible" else st
  add("ipe", ipe_st, c("The parametric (AFT) version of the same idea; usually a sensitivity analysis to RPSFTM, with a check that it converged.",
                       if (st != "candidate") why[-1]))

  # observational, after a secondary baseline: the two-stage methods
  tse_common <- function(st, why) {
    if (a$c_dates == "no") { st <- "not"; why <- c(why, "Needs the switch dates.") }
    if (a$b_when == "anytime") { st <- "not"; why <- c(why, "Patients can switch before the secondary baseline, which the two-stage methods do not allow for.") }
    if (a$d_nuc == "no") { st <- "not"; why <- c(why, "Rests on no unmeasured confounding of the switching decision, which is judged not to hold.") }
    else if (a$d_nuc == "partly") { st <- worst(st, "possible"); why <- c(why, "No unmeasured confounding holds only partly: say which drivers of switching are not measured.") }
    if (a$b_share == "high") { st <- worst(st, "possible"); why <- c(why, "With most patients switching, few non-switchers are left to compare with: stage 1 becomes fragile.") }
    list(st = st, why = why)
  }
  r <- tse_common("candidate", "Compares switchers with non-switchers after the secondary baseline; no common treatment effect needed.")
  if (a$c_event_cov == "no") { r$st <- "not"; r$why <- c(r$why, "Needs covariates measured at the secondary baseline.") }
  else if (a$c_event_cov == "partly") { r$st <- worst(r$st, "possible"); r$why <- c(r$why, "Only some covariates at the secondary baseline.") }
  if (a$b_when == "after_event" && a$b_gap == "delay") { r$st <- worst(r$st, "possible"); r$why <- c(r$why, "Switching often comes weeks or months after the secondary baseline; trtswitch counts that gap as treated. Two-stage with g-estimation or IPCW handle it better.") }
  if (a$b_when == "after_event" && a$b_gap == "unknown") r$why <- c(r$why, "Report the distribution of the time from the secondary baseline to switching.")
  add("tsesimp", r$st, r$why)

  r <- tse_common("candidate", "As simple two-stage, but switching may happen any time after the secondary baseline, driven by covariates measured at visits.")
  if (a$c_tv_cov == "no") { r$st <- "not"; r$why <- c(r$why, "Needs covariates measured repeatedly after the secondary baseline.") }
  else if (a$c_tv_cov == "partly") { r$st <- worst(r$st, "possible"); r$why <- c(r$why, "Only some covariates are measured repeatedly.") }
  if (a$b_when == "after_event" && a$b_gap == "delay") r$why <- c(r$why, "Handles a delay between the secondary baseline and the switch.")
  add("tsegest", r$st, r$why)

  # observational, at any time: IPCW and MSM
  ipw <- function(first) {
    st <- "candidate"; why <- first
    if (a$c_dates == "no") { st <- "not"; why <- c(why, "Needs the switch dates.") }
    if (a$c_tv_cov == "no" && a$c_event_cov == "no") { st <- "not"; why <- c(why, "Needs covariates that predict switching, ideally measured over time.") }
    else if (a$c_tv_cov != "yes") { st <- worst(st, "possible"); why <- c(why, "Without covariates measured over time, time-dependent confounding is only partly addressed.") }
    if (a$d_nuc == "no") { st <- "not"; why <- c(why, "Rests on no unmeasured confounding, which is judged not to hold.") }
    else if (a$d_nuc == "partly") { st <- worst(st, "possible"); why <- c(why, "No unmeasured confounding holds only partly.") }
    if (a$b_share == "high") { st <- worst(st, "possible"); why <- c(why, "With most patients switching, the weights become extreme (positivity): truncate, and report the weight distribution.") }
    if (a$b_when == "anytime") why <- c(why, "Allows switching at any time, also before progression.")
    list(st = st, why = why)
  }
  r <- ipw("Censors switchers at the switch and re-weights the patients who have not switched.")
  add("ipcw", r$st, r$why)
  r <- ipw("Models the switch as a time-varying treatment, with the same weights as IPCW.")
  if (a$a_arms == "both") r$why <- c(r$why, "Models switching in both arms as a time-varying treatment.")
  add("msm", r$st, r$why)

  do.call(rbind, lapply(out, function(x) data.frame(method = x$method, status = x$status,
                                                     reason = paste(unique(x$why), collapse = " "), stringsAsFactors = FALSE)))
}

# two analyses that fail in different ways, beside ITT; sensitivity analyses
plan_suggest <- function(as, a) {
  a <- modifyList(plan_defaults(), a)
  ok <- function(m, s = c("candidate", "possible")) as$status[as$method == m] %in% s
  rand <- if (ok("rpsftm")) "rpsftm"
  obs_order <- if (a$b_when == "after_event" && a$b_gap == "soon") c("tsesimp", "tsegest", "ipcw", "msm")
               else if (a$b_when == "after_event") c("tsegest", "ipcw", "tsesimp", "msm") else c("ipcw", "msm")
  obs <- NULL
  for (s in list("candidate", "possible")) for (m in obs_order) if (is.null(obs) && ok(m, s)) obs <- m
  main <- c(rand, obs)
  sens <- c(if (!is.null(rand) && ok("ipe")) "IPE as a sensitivity analysis to RPSFTM",
            if (any(main %in% c("rpsftm", "tsesimp", "tsegest"))) "results with and without re-censoring",
            if (!is.null(rand)) "a different g-estimation test, and a smaller treatment effect in the switchers",
            if (any(main %in% c("tsesimp"))) "other AFT distributions in stage 1",
            if (any(main %in% c("ipcw", "msm", "tsegest"))) "the switching model (covariates, spline for time)",
            if (any(main %in% c("ipcw", "msm"))) "stabilized and truncated weights")
  others <- setdiff(as$method[as$status != "not"], main)
  list(main = main, sensitivity = sens, others = others,
       fallback = length(main) == 0,
       text = if (!length(main)) "No method fits these answers. Report ITT with a description of switching, and consider a tipping-point analysis."
              else if (length(main) == 1) sprintf("Report %s beside ITT. A second method that rests on different assumptions does not fit these answers; say why in the SAP.", METHODS[[main]]$label)
              else sprintf("Report %s and %s beside ITT: they rest on different assumptions, so agreement is reassuring and disagreement shows which assumption to check. ITT stays the primary analysis.",
                           METHODS[[main[1]]]$label, METHODS[[main[2]]]$label))
}

# what the SAP should state, by method
PLAN_PRESPEC <- list(
  all = c("The estimand: the hypothetical effect had patients not switched, and the role of the analysis (supplementary; ITT stays primary)",
          "Which therapies count as switching, and the date that defines the switch",
          "The same stratification as the ITT analysis, in every step",
          "The bootstrap of the whole procedure: replicates, seed, and the rule for failed replicates",
          "Software and package versions; results presented beside ITT"),
  rpsftm = c("Exposure: ever-treated or as-treated, and which is the base case",
             "The g-estimation test (for example, the log-rank test stratified as the ITT analysis)",
             "The psi search range and the rule for multiple roots",
             "Re-censoring: all patients in the switching arm, on administrative censoring times; results with and without"),
  ipe = c("The AFT distribution", "A convergence check, and what is done when it fails",
          "Re-censoring as for RPSFTM"),
  tsesimp = c("The definition of the secondary baseline (for example, the date of radiographic progression)",
              "The covariates, measured at or before the secondary baseline",
              "The AFT distribution", "The handling of switches before the secondary baseline",
              "The distribution of the time from the secondary baseline to switching, to be reported",
              "The re-censoring rule"),
  tsegest = c("The definition of the secondary baseline",
              "The time-varying covariates and the visit schedule",
              "The switching model: pooled logistic regression, the spline for time, and penalization if events are few",
              "The psi search range and the rule for multiple roots", "The re-censoring rule"),
  ipcw = c("The switching model: baseline covariates (numerator) and baseline and time-varying covariates (denominator); pooled logistic or Cox",
           "Stabilized weights, and the truncation rule", "Switchers censored at the switch",
           "The weight distribution, to be reported"),
  msm = c("The weight model, as for IPCW", "The outcome model with the switch as a time-varying treatment",
          "The interaction of randomized and switched-to treatment when both arms switch",
          "The weight distribution, to be reported"))

PLAN_TIMING <- list(
  rpsftm = "When non-negligible switching is expected, a common choice is to include it in the first SAP as a supplementary analysis that 'may be conducted'; otherwise keep the wording and code ready.",
  tsesimp = "Often not in the first SAP; added as a supplementary analysis if a regulator asks before database lock and the SAP can still be amended.")

# ---- draft SAP wording ----
PLAN_FIELDS <- list(endpoint = "overall survival (OS)", arm = "control-arm", treatment = "the experimental treatment",
                    event = "disease progression", exposure = "ever-treated", test = "log-rank test stratified by the randomization factors",
                    covariates = "[list]", aft = "Weibull", n_boot = 1000L, seed = "[xxxx]", early = "assigned a secondary baseline at the date of switching")

plan_sap_text <- function(methods, a, f = list()) {
  a <- modifyList(plan_defaults(), a)
  f <- modifyList(PLAN_FIELDS, f)
  verb <- if (a$a_stage == "plan") "may" else "will"
  soft <- sprintf("R %s with the trtswitch package, version %s", getRversion(), utils::packageVersion("trtswitch"))
  est <- sprintf("The estimand is the hypothetical effect had %s patients not switched; the ITT analysis remains the primary, treatment-policy analysis.",
                 f$arm)
  boot_txt <- function(what) sprintf("its 95%% confidence interval by bootstrapping %s (%s replicates, seed %s); the number of failed replicates will be reported",
                                     what, format(f$n_boot), f$seed)
  boot <- boot_txt("the whole procedure")
  tx <- list(
    rpsftm = sprintf(paste(
      "A supplementary analysis of %s %s be conducted using a rank-preserving structural failure time model (RPSFTM) to adjust for switching of %s patients to %s after %s.",
      "Time on %s will be defined as %s. The causal parameter will be estimated by g-estimation with a %s, using a grid search over [-2, 2]; if more than one root is found, the root closest to zero will be used.",
      "Counterfactual survival times of all patients in the %s, switchers and non-switchers alike, will be re-censored at their administrative censoring time rescaled by the estimated acceleration factor.",
      "The hazard ratio will be estimated with a stratified Cox model, and %s. Results with and without re-censoring will be presented alongside the ITT analysis. %s Analyses will be run in %s."),
      f$endpoint, verb, f$arm, f$treatment, f$event, f$treatment, f$exposure, f$test, sub("-arm$", " arm", f$arm), boot, est, soft),
    ipe = sprintf(paste(
      "As a sensitivity analysis to the RPSFTM, the causal parameter %s be estimated by iterative parameter estimation (IPE) with a %s accelerated failure time model,",
      "with the same definition of exposure and the same re-censoring rule. Convergence will be checked by refitting the model at the final estimate;",
      "if the algorithm does not converge, the IPE result will not be used. The hazard ratio will be estimated with a stratified Cox model, and %s."),
      verb, f$aft, boot),
    tsesimp = sprintf(paste(
      "A supplementary analysis of %s %s be conducted using the simple two-stage method (Latimer et al., 2017) to adjust for switching of %s patients to %s.",
      "The secondary baseline will be the date of %s. Survival after the secondary baseline in the %s will be modeled with a %s accelerated failure time model",
      "including a switching indicator and the following covariates measured at or before the secondary baseline: %s.",
      "Survival after switching will be shrunk by the estimated acceleration factor, with re-censoring at the administrative censoring time.",
      "Patients who switch before the secondary baseline will be %s. The hazard ratio will be estimated with a stratified Cox model, and %s.",
      "The distribution of the time from the secondary baseline to switching will be reported. %s The report will state that randomization is not preserved. Analyses will be run in %s."),
      f$endpoint, verb, f$arm, f$treatment, f$event, sub("-arm$", " arm", f$arm), f$aft, f$covariates, f$early,
      boot_txt("both stages together"), est, soft),
    tsegest = sprintf(paste(
      "A supplementary analysis of %s %s be conducted using two-stage estimation with g-estimation (Latimer et al., 2020) to adjust for switching of %s patients to %s,",
      "which may occur at any time after the secondary baseline (the date of %s). The switching decision will be modeled with pooled logistic regression on the following covariates,",
      "measured at scheduled visits after the secondary baseline: %s, with a spline for time. The acceleration factor will be estimated by g-estimation",
      "over a grid of values, and counterfactual survival times will be re-censored at the administrative censoring time.",
      "The hazard ratio will be estimated with a stratified Cox model, and %s. %s Analyses will be run in %s."),
      f$endpoint, verb, f$arm, f$treatment, f$event, f$covariates, boot, est, soft),
    ipcw = sprintf(paste(
      "A supplementary analysis of %s %s be conducted using inverse probability of censoring weights (IPCW), in which %s patients are censored at the time of switching to %s",
      "and the remaining patients are weighted by the inverse of their probability of not having switched. The switching model will include baseline covariates",
      "(numerator) and baseline and time-varying covariates (denominator): %s. Stabilized weights will be used, truncated at [the 99th percentile] in a sensitivity analysis,",
      "and the weight distribution will be reported. The hazard ratio will be estimated with a weighted stratified Cox model, and %s. %s Analyses will be run in %s."),
      f$endpoint, verb, f$arm, f$treatment, f$covariates, boot, est, soft),
    msm = sprintf(paste(
      "A supplementary analysis of %s %s be conducted using a marginal structural model (MSM), with switching to %s as a time-varying treatment and stabilized inverse probability",
      "of treatment weights from a switching model including baseline and time-varying covariates: %s. The weight distribution will be reported.",
      "The hazard ratio of the randomized treatment will be estimated with a weighted Cox model, and %s. %s Analyses will be run in %s."),
      f$endpoint, verb, f$treatment, f$covariates, boot, est, soft))
  tx[intersect(methods, names(tx))]
}

plan_docx <- function(file, answers, assess, suggest, texts, fields) {
  if (!requireNamespace("officer", quietly = TRUE)) stop("The officer package is needed for the Word download.")
  d <- officer::read_docx()
  d <- officer::body_add_par(d, "Treatment switching: SAP planning notes", style = "heading 1")
  d <- officer::body_add_par(d, sprintf("Draft from the trtswitch app SAP planner, version %s, %s. A decision aid: it supports, and does not replace, the study team's judgement.",
                                        PLAN_VERSION, format(Sys.Date())), style = "Normal")
  d <- officer::body_add_par(d, "Answers", style = "heading 2")
  for (q in PLAN_QUESTIONS) {
    v <- answers[[q$id]]; lab <- names(q$choices)[match(v, q$choices)]
    if (!is.null(lab) && !is.na(lab)) d <- officer::body_add_par(d, sprintf("%s %s", q$text, lab), style = "Normal")
  }
  d <- officer::body_add_par(d, "Methods", style = "heading 2")
  tab <- data.frame(Method = vapply(assess$method, function(m) METHODS[[m]]$label, ""), Status = PLAN_STATUS[assess$status],
                    Why = assess$reason, check.names = FALSE)
  d <- officer::body_add_table(d, tab, style = "table_template")
  d <- officer::body_add_par(d, "Suggested analyses", style = "heading 2")
  d <- officer::body_add_par(d, suggest$text, style = "Normal")
  if (length(suggest$sensitivity)) d <- officer::body_add_par(d, paste("Sensitivity analyses:", paste(suggest$sensitivity, collapse = "; "), "."), style = "Normal")
  d <- officer::body_add_par(d, "Draft SAP wording", style = "heading 2")
  for (m in names(texts)) {
    d <- officer::body_add_par(d, METHODS[[m]]$title, style = "heading 3")
    d <- officer::body_add_par(d, texts[[m]], style = "Normal")
  }
  d <- officer::body_add_par(d, "What the SAP should state", style = "heading 2")
  for (m in c("all", names(texts))) for (it in PLAN_PRESPEC[[m]]) d <- officer::body_add_par(d, paste0(if (m == "all") "All: " else paste0(METHODS[[m]]$label, ": "), it), style = "Normal")
  print(d, target = file)
  invisible(file)
}

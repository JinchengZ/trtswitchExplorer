# Method registry: the single source of truth for the variables each trtswitch
# function needs, the options it exposes, and the defaults the app uses.
#
# App defaults follow NICE DSU TSD 24 and the trtswitch documentation. Where the app default differs from the package
# default, the option carries `pkg_default` so the help text can say so:
#   * boot = TRUE for every method (rpsftm, ipe, ipcw and msm default to FALSE),
#     because an interval that treats the causal parameter or the weights as
#     known is too narrow;
#   * a fixed seed, so a run can be reproduced.

ROLE_LABELS <- c(
  id = "Subject ID",
  stratum = "Stratification factors",
  time = "Survival time",
  tstart = "Interval start (tstart)",
  tstop = "Interval stop (tstop)",
  event = "Event indicator (1 = event)",
  treat = "Randomized treatment",
  rx = "Proportion of follow-up on experimental treatment (rx)",
  censor_time = "Administrative censoring time (data cut-off minus randomization)",
  pd = "Progression indicator (secondary baseline reached)",
  pd_time = "Time to progression (secondary baseline)",
  swtrt = "Switch indicator",
  swtrt_time = "Time to switch",
  base_cov = "Baseline covariates (outcome model)",
  base2_cov = "Covariates for the stage-1 AFT model (at or before the secondary baseline)",
  conf_cov = "Confounders in the switching model (may be time-dependent; terms allowed)",
  numerator = "Numerator switching model covariates (baseline only)",
  denominator = "Denominator switching model covariates (baseline and time-dependent)"
)

# roles that take several columns (or model terms)
MULTI_ROLES <- c("stratum", "base_cov", "base2_cov", "conf_cov", "numerator", "denominator")
# roles that accept model terms such as "bprog*cattdc", not only column names
TERM_ROLES <- c("conf_cov", "numerator", "denominator")
# roles that must be 0/1 (logical is converted)
BINARY_ROLES <- c("event", "pd", "swtrt")

opt <- function(name, label, type, default, group, help = NULL, choices = NULL,
                min = NA, max = NA, step = NA, pkg_default = NULL, show_if = NULL) {
  list(name = name, label = label, type = type, default = default, group = group,
       help = help, choices = choices, min = min, max = max, step = step,
       pkg_default = pkg_default, show_if = show_if)
}

# ---- option building blocks ---------------------------------------------
opt_recensor <- function() list(
  opt("recensor", "Apply re-censoring", "logical", TRUE, "Re-censoring",
      help = "Re-censor every patient in the switching arm at min(C, e^psi C). NICE TSD 24 asks for results with and without re-censoring; run both."),
  opt("admin_recensor_only", "Administrative censoring times only", "logical", TRUE, "Re-censoring",
      help = "Recommended. Using dropout times as well over-corrects (simulation bias about -12%).",
      show_if = "recensor")
)
opt_autoswitch <- function() list(
  opt("autoswitch", "No re-censoring in an arm where nobody switches", "logical", TRUE, "Re-censoring")
)
opt_psi_search <- function(grid = TRUE) {
  out <- list(
    opt("low_psi", "Lower limit of psi", "numeric", -2, "Causal parameter", step = 0.1),
    opt("hi_psi", "Upper limit of psi", "numeric", 2, "Causal parameter", step = 0.1))
  if (grid) out <- c(out, list(
    opt("gridsearch", "Grid search (root closest to zero; extreme roots for the CI)", "logical", TRUE,
        "Causal parameter", help = "Recommended. Brent's method returns one root with no guarantee it is the one closest to zero."),
    opt("n_eval_z", "Grid points", "numeric", 101, "Causal parameter", min = 11, step = 10, show_if = "gridsearch")))
  c(out, list(opt("root_finding", "Root finding", "select", "brent", "Causal parameter",
                  choices = c("brent", "bisection"))))
}
# treat_modifier (m): since trtswitch 0.2.9 it applies to the control arm only,
# U = T_C + exp(m psi) T_E there, so m < 1 gives control-arm switchers a
# smaller treatment effect: the sensitivity analysis of the common treatment
# effect (NICE TSD 24). (In 0.2.8 it rescaled psi for every patient.)
opt_treat_modifier <- function() list(
  opt("treat_modifier", "Treatment-effect modifier for control-arm switchers (m)", "numeric", 1, "Causal parameter",
      min = 0, step = 0.1,
      help = "1 = common treatment effect. m < 1 gives control-arm switchers a smaller effect on the log time-ratio scale (for example 0.5): a sensitivity analysis of the common treatment effect.")
)
opt_aft <- function(group = "Model", show_if = NULL) list(
  opt("aft_dist", "AFT distribution", "select", "weibull", group,
      choices = c("weibull", "loglogistic", "lognormal", "exponential"), show_if = show_if)
)
opt_switch_model <- function(logistic = FALSE) {
  out <- list(
    opt("ns_df", "Spline df for time in the switching model", "numeric", 3, "Switching model", min = 0, step = 1),
    opt("firth", "Firth penalized likelihood", "logical", FALSE, "Switching model"),
    opt("flic", "Intercept correction (FLIC)", "logical", FALSE, "Switching model"))
  if (logistic) out <- c(list(opt("logistic_switching_model", "Pooled logistic switching model", "logical",
                                  FALSE, "Switching model",
                                  help = "Otherwise a Cox model is used for the switching hazard.")), out)
  out
}
opt_weights <- function() list(
  opt("stabilized_weights", "Stabilized weights", "logical", TRUE, "Weights"),
  opt("trunc", "Truncation fraction of the weights", "numeric", 0, "Weights", min = 0, max = 0.5, step = 0.01,
      help = "0 = no truncation. Report the weight distribution either way."),
  opt("trunc_upper_only", "Truncate upper tail only", "logical", TRUE, "Weights")
)
opt_switch_arm <- function() list(
  opt("swtrt_control_only", "Switching in the control arm only", "logical", TRUE, "Model",
      help = "Untick for two-way switching (both arms can switch), as in the SHIVA01 (shilong) example.")
)
opt_offset <- function() list(
  opt("offset", "Offset for time from progression", "numeric", 1, "Model", step = 1,
      help = "1 if time is in days (package default); 1/30.4375 for months; 1/365.25 for years; 0 for none.")
)
opt_model_common <- function() list(
  opt("strata_main_effect_only", "Strata as main effects only", "logical", TRUE, "Model",
      show_if = "stratum"),
  opt("alpha", "Significance level", "numeric", 0.05, "Model", min = 0.001, max = 0.5, step = 0.01),
  opt("ties", "Ties in the Cox model", "select", "efron", "Model", choices = c("efron", "breslow"))
)
opt_boot <- function(pkg_default) list(
  opt("boot", "Bootstrap the whole procedure", "logical", TRUE, "Inference",
      pkg_default = pkg_default,
      help = "Recommended for every method: an interval that treats the causal parameter, the acceleration factor or the weights as known is too narrow."),
  opt("n_boot", "Bootstrap replicates (trtswitch needs at least 100)", "numeric", 1000, "Inference", min = 100, step = 100, show_if = "boot"),
  opt("seed", "Seed", "numeric", 314159, "Inference", step = 1, show_if = "boot",
      pkg_default = 0, help = "Fix the seed so the interval can be reproduced; report it."),
  opt("nthreads", "Threads (0 = RcppParallel default)", "numeric", 0, "Inference", min = 0, step = 1,
      show_if = "boot")
)

# ---- the six methods ----------------------------------------------------
METHODS <- list(
  rpsftm = list(
    fn = "rpsftm", label = "RPSFTM", title = "Rank preserving structural failure time model",
    format = "subject",
    roles = c("id", "time", "event", "treat", "rx", "censor_time", "stratum", "base_cov"),
    required = c("id", "time", "event", "treat", "rx", "censor_time"),
    when = "Switching of any size; identifies the effect from randomization, with no covariate model.",
    assumption = "Common treatment effect: the drug works the same whether received at randomization or after switching.",
    options = c(
      list(opt("psi_test", "Test for g-estimation", "select", "logrank", "Causal parameter",
               choices = c("logrank", "phreg", "lifereg"),
               help = "Use the same test, and the same stratification, as the ITT analysis.")),
      opt_aft("Causal parameter", show_if = "psi_test=lifereg"),
      opt_psi_search(TRUE), opt_treat_modifier(), opt_recensor(), opt_autoswitch(),
      opt_boot(pkg_default = FALSE), opt_model_common())),
  ipe = list(
    fn = "ipe", label = "IPE", title = "Iterative parameter estimation",
    format = "subject",
    roles = c("id", "time", "event", "treat", "rx", "censor_time", "stratum", "base_cov"),
    required = c("id", "time", "event", "treat", "rx", "censor_time"),
    when = "As RPSFTM, with a parametric AFT model; usually a sensitivity analysis to RPSFTM.",
    assumption = "Common treatment effect, and the AFT distribution.",
    options = c(opt_aft("Causal parameter"), opt_psi_search(FALSE), opt_treat_modifier(),
                opt_recensor(), opt_autoswitch(), opt_boot(pkg_default = FALSE), opt_model_common())),
  tsesimp = list(
    fn = "tsesimp", label = "Two-stage (simple)", title = "Simple two-stage estimation",
    format = "subject",
    roles = c("id", "time", "event", "treat", "censor_time", "pd", "pd_time", "swtrt", "swtrt_time",
              "stratum", "base_cov", "base2_cov"),
    required = c("id", "time", "event", "treat", "censor_time", "pd", "pd_time", "swtrt", "swtrt_time"),
    when = "Switching at or soon after a secondary baseline, usually progression, with covariates measured there.",
    assumption = "No unmeasured confounding at the secondary baseline (untestable); enough non-switchers; a short gap to switching.",
    options = c(opt_aft("Model"), opt_recensor(), opt_switch_arm(), opt_offset(),
                opt_boot(pkg_default = TRUE), opt_model_common())),
  tsegest = list(
    fn = "tsegest", label = "Two-stage (g-estimation)", title = "Two-stage estimation with g-estimation",
    format = "counting",
    roles = c("id", "tstart", "tstop", "event", "treat", "censor_time", "pd", "pd_time", "swtrt",
              "swtrt_time", "stratum", "base_cov", "conf_cov"),
    required = c("id", "tstart", "tstop", "event", "treat", "censor_time", "pd", "pd_time", "swtrt",
                 "swtrt_time", "conf_cov"),
    when = "Switching may occur any time after the secondary baseline, driven by covariates measured at visits.",
    assumption = "No unmeasured confounding of the switching decision at each visit, given the covariate history.",
    options = c(opt_switch_model(FALSE), opt_psi_search(TRUE), opt_recensor(), opt_switch_arm(),
                opt_offset(), opt_boot(pkg_default = TRUE), opt_model_common())),
  ipcw = list(
    fn = "ipcw", label = "IPCW", title = "Inverse probability of censoring weights",
    format = "counting",
    roles = c("id", "tstart", "tstop", "event", "treat", "swtrt", "swtrt_time", "stratum", "base_cov",
              "numerator", "denominator"),
    required = c("id", "tstart", "tstop", "event", "treat", "swtrt", "swtrt_time", "denominator"),
    when = "Drivers of switching measured over time; switchers are censored at the switch and the rest re-weighted.",
    assumption = "No unmeasured confounding of switching; positivity. Extreme weights signal trouble.",
    options = c(opt_switch_model(TRUE), opt_weights(), opt_switch_arm(),
                opt_boot(pkg_default = FALSE), opt_model_common())),
  msm = list(
    fn = "msm", label = "MSM", title = "Marginal structural model",
    format = "counting",
    roles = c("id", "tstart", "tstop", "event", "treat", "swtrt", "swtrt_time", "stratum", "base_cov",
              "numerator", "denominator"),
    required = c("id", "tstart", "tstop", "event", "treat", "swtrt", "swtrt_time", "denominator"),
    when = "As IPCW, but the switch is modeled as a time-varying treatment instead of a censoring event.",
    assumption = "No unmeasured confounding of switching; positivity; correct switching model.",
    options = c(opt_switch_model(FALSE), opt_weights(), opt_switch_arm(),
                list(opt("treat_alt_interaction", "Randomized x alternative treatment interaction", "logical",
                         TRUE, "Model", help = "Used when both arms can switch.")),
                opt_boot(pkg_default = FALSE), opt_model_common()))
)

method_choices <- function() {
  stats::setNames(names(METHODS), vapply(METHODS, `[[`, "", "label"))
}

method_options <- function(method) {
  opts <- METHODS[[method]]$options
  stats::setNames(opts, vapply(opts, `[[`, "", "name"))
}

option_defaults <- function(method) {
  lapply(method_options(method), `[[`, "default")
}

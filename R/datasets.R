# Example datasets. Each one is defined by the R code that builds it, so the
# code the app shows (and exports) is exactly the code the app ran.
#
# Presets map the example's columns to the trtswitch arguments and set the
# options of the runs whose results were verified outside the app (R/validation.R).

SIM_CODE <- 'sim <- trtswitch::tsegestsim(
  n = 500, allocation1 = 2, allocation2 = 1, pbprog = 0.5,
  trtlghr = -0.5, bprogsl = 0.3, shape1 = 1.8, scale1 = 360,
  shape2 = 1.7, scale2 = 688, pmix = 0.5, admin = 5000,
  pcatnotrtbprog = 0.5, pcattrtbprog = 0.25, pcatnotrt = 0.2,
  pcattrt = 0.1, catmult = 0.5, tdxo = 1, ppoor = 0.1, pgood = 0.04,
  ppoormet = 0.4, pgoodmet = 0.2, xomult = 1.4188308,
  milestone = 546, seed = 2000)
panel <- sim$paneldata
panel <- panel[order(panel$id, panel$tstop), ]
panel$visit7on <- ifelse(panel$progressed == 1, panel$tstop > panel$timePFSobs + 105, 0)'

EXAMPLES <- list(
  immdef = list(
    label = "immdef: simulated Concorde-type trial (one row per patient)",
    description = paste(
      "Simulated data shipped with trtswitch (from the rpsftm package): immediate versus deferred",
      "treatment, with crossover in the deferred arm. Endpoint: time to progression, in years.",
      "rx is derived as the share of follow-up on treatment."),
    format = "subject",
    code = 'data <- transform(trtswitch::immdef, rx = 1 - xoyrs / progyrs)',
    truth = NULL,
    presets = list(
      rpsftm = list(map = list(id = "id", time = "progyrs", event = "prog", treat = "imm", rx = "rx",
                               censor_time = "censyrs"),
                    experimental = "1", options = list()),
      ipe = list(map = list(id = "id", time = "progyrs", event = "prog", treat = "imm", rx = "rx",
                            censor_time = "censyrs"),
                 experimental = "1", options = list()))),

  sim_subject = list(
    label = "tsegestsim: simulated trial with known truth (one row per patient)",
    description = paste(
      "trtswitch::tsegestsim(), seed 2000: 500 patients (2:1), one-way switching after progression,",
      "time-dependent confounding. The true hazard ratio without switching is known",
      "(sim$sumstat$simtrue_cox_hr), so the adjusted estimates can be compared with it."),
    format = "subject",
    code = paste0(SIM_CODE, '
data <- do.call(rbind, lapply(split(panel, panel$id), function(d) d[nrow(d), ]))
data <- data.frame(
  id = data$id, trtrand = data$trtrand, bprog = data$bprog,
  time = data$timeOS, event = data$died, censor_time = data$censor_time,
  pd = data$progressed,
  pd_time = ifelse(data$progressed == 1, data$timePFSobs, NA),
  swtrt = data$xo,
  swtrt_time = ifelse(data$xo == 1, data$xotime, NA))
data$rx <- ifelse(data$trtrand == 1, 1,
           ifelse(data$swtrt == 1, pmax(0, data$time - data$swtrt_time) / data$time, 0))'),
    truth = 'sim$sumstat$simtrue_cox_hr',
    presets = list(
      rpsftm = list(map = list(id = "id", time = "time", event = "event", treat = "trtrand", rx = "rx",
                               censor_time = "censor_time", base_cov = "bprog"),
                    experimental = "1", options = list()),
      ipe = list(map = list(id = "id", time = "time", event = "event", treat = "trtrand", rx = "rx",
                            censor_time = "censor_time", base_cov = "bprog"),
                 experimental = "1", options = list()),
      tsesimp = list(map = list(id = "id", time = "time", event = "event", treat = "trtrand",
                                censor_time = "censor_time", pd = "pd", pd_time = "pd_time",
                                swtrt = "swtrt", swtrt_time = "swtrt_time",
                                base_cov = "bprog", base2_cov = "bprog"),
                     experimental = "1", options = list()))),

  sim_panel = list(
    label = "tsegestsim: simulated trial with known truth (counting process, one row per visit)",
    description = paste(
      "The same simulated trial in counting-process form (tstart, tstop), as needed by",
      "two-stage g-estimation, IPCW and MSM. cattdc is a time-dependent confounder."),
    format = "counting",
    code = paste0(SIM_CODE, '\ndata <- panel'),
    truth = 'sim$sumstat$simtrue_cox_hr',
    presets = list(
      tsegest = list(map = list(id = "id", tstart = "tstart", tstop = "tstop", event = "event",
                                treat = "trtrand", censor_time = "censor_time", pd = "progressed",
                                pd_time = "timePFSobs", swtrt = "xo", swtrt_time = "xotime",
                                base_cov = "bprog",
                                conf_cov = c("bprog*cattdc", "timePFSobs", "visit7on")),
                     experimental = "1", options = list(gridsearch = FALSE, offset = 0)),
      ipcw = list(map = list(id = "id", tstart = "tstart", tstop = "tstop", event = "event",
                             treat = "trtrand", swtrt = "xo", swtrt_time = "xotime", base_cov = "bprog",
                             numerator = "bprog", denominator = c("bprog", "cattdc")),
                  experimental = "1", options = list(logistic_switching_model = TRUE)),
      msm = list(map = list(id = "id", tstart = "tstart", tstop = "tstop", event = "event",
                            treat = "trtrand", swtrt = "xo", swtrt_time = "xotime", base_cov = "bprog",
                            numerator = "bprog", denominator = c("bprog", "cattdc")),
                 experimental = "1", options = list()))),

  shilong = list(
    label = "shilong: SHIVA01 trial (one row per patient, two-way switching)",
    description = paste(
      "Real data from the SHIVA01 trial (molecularly targeted agent, MTA, versus conventional",
      "therapy, CT), shipped with trtswitch. Switching occurred in both arms, and the trial was",
      "negative, so use it to study the intervals rather than the estimate. Days.",
      "Prepared as in the tsesimp() example: one row per patient, with ps, ttc and tran",
      "taken at the last visit on or before progression."),
    format = "subject",
    code = 'sh <- trtswitch::shilong
sh$dpd <- ifelse(sh$co & !sh$pd, sh$dco, sh$dpd)
sh$pd  <- ifelse(sh$co & !sh$pd, 1, sh$pd)
sh$dpd <- ifelse(sh$pd & sh$co & sh$dco < sh$dpd, sh$dco, sh$dpd)
sh <- sh[order(sh$bras.f, sh$id, sh$tstop), ]
last <- do.call(rbind, lapply(split(sh, sh$id), function(d) d[nrow(d), ]))
pre  <- sh[sh$pd == 0 | sh$tstart <= sh$dpd, ]
pre  <- do.call(rbind, lapply(split(pre, pre$id), function(d) d[nrow(d), ]))
data <- merge(last[, setdiff(names(last), c("ps", "ttc", "tran"))],
              pre[, c("id", "ps", "ttc", "tran")], by = "id")
data <- data[order(data$bras.f, data$id), ]',
    truth = NULL,
    presets = list(
      tsesimp = list(map = list(id = "id", time = "tstop", event = "event", treat = "bras.f",
                                censor_time = "dcut", pd = "pd", pd_time = "dpd", swtrt = "co",
                                swtrt_time = "dco",
                                base_cov = c("agerand", "sex.f", "tt_Lnum", "rmh_alea.c", "pathway.f"),
                                base2_cov = c("agerand", "sex.f", "tt_Lnum", "rmh_alea.c", "pathway.f",
                                              "ps", "ttc", "tran")),
                     experimental = "MTA", options = list(swtrt_control_only = FALSE, offset = 1))))
)

# ADaM-style data shipped with trtswitch (adsl: one row per patient, with
# dates; adtdc: ECOG and LDH over time), turned into counting-process data by
# preptdc(). XODT is recorded in both arms, so switching is adjusted in both.
ADAM_B <- c("SEX", "STRAT1V", "STRAT2V")
ADAM_MAP <- list(id = "SUBJID", tstart = "tstart", tstop = "tstop", event = "event", treat = "TRT01P",
                 swtrt = "swtrt", swtrt_time = "swtrt_time", base_cov = ADAM_B)
EXAMPLES$adam <- list(
  label = "ADaM: adsl + adtdc through preptdc (counting process, switching in both arms)",
  description = paste(
    "The ADaM-style data shipped with trtswitch: adsl (one row per patient, with randomization, progression,",
    "crossover, death and data cut-off dates) and adtdc (ECOG and LDH over time), turned into",
    "counting-process data by trtswitch::preptdc(). Days. Crossover dates are recorded in both arms",
    "(Active 121 of 205, Placebo 151 of 207), so switching is adjusted in both. Synthetic data: use it to",
    "learn the data steps rather than to read the estimates."),
  format = "counting",
  code = 'data <- as.data.frame(trtswitch::preptdc(trtswitch::adsl, trtswitch::adtdc))',
  truth = NULL,
  presets = list(
    tsegest = list(map = c(ADAM_MAP, list(censor_time = "censor_time", pd = "pd", pd_time = "pd_time",
                                          conf_cov = c("ECOG101", "LDH"))),
                   experimental = "Active", options = list(swtrt_control_only = FALSE)),
    ipcw = list(map = c(ADAM_MAP, list(numerator = ADAM_B, denominator = c(ADAM_B, "ECOG101", "LDH"))),
                experimental = "Active", options = list(swtrt_control_only = FALSE, logistic_switching_model = TRUE)),
    msm = list(map = c(ADAM_MAP, list(numerator = ADAM_B, denominator = c(ADAM_B, "ECOG101", "LDH"))),
               experimental = "Active", options = list(swtrt_control_only = FALSE))))

# ---- the examples of the trtswitch vignettes, with the vignettes' own settings ----
# Each reproduces one fit of an installed vignette (doc/<method>.R), so a reader
# can run it in the app and then change one setting at a time. Settings the
# vignettes leave at the package default are left at the package default here
# too (for example boot = FALSE), even where the app would otherwise differ.
SHILONG_B <- c("agerand", "sex.f", "tt_Lnum", "rmh_alea.c", "pathway.f")
TSSIM_CODE <- 'sim1 <- trtswitch::tssim(
  tdxo = 1, coxo = 1, allocation1 = 1, allocation2 = 1,
  p_X_1 = 0.3, p_X_0 = 0.3,
  rate_T = 0.002, beta1 = -0.5, beta2 = 0.3,
  gamma0 = 0.3, gamma1 = -0.9, gamma2 = 0.7, gamma3 = 1.1, gamma4 = -0.8,
  zeta0 = -3.5, zeta1 = 0.5, zeta2 = 0.2, zeta3 = -0.4,
  alpha0 = 0.5, alpha1 = 0.5, alpha2 = 0.4,
  theta1_1 = -0.4, theta1_0 = -0.4, theta2 = 0.2,
  rate_C = 0.0000855, accrualIntensity = 20/30,
  fixedFollowup = 0, plannedTime = 1350, days = 30,
  n = 500, NSim = 100, seed = 314159)
data <- sim1[[1]]'

VIGNETTE_EXAMPLES <- list(
  vig_rpsftm = list(
    vignette = "rpsftm", fit = "fit1",
    label = "Vignette rpsftm: Concorde trial example",
    description = "The analysis of the rpsftm vignette: immdef, log-rank g-estimation by root finding (gridsearch = FALSE), no bootstrap.",
    format = "subject", code = EXAMPLES$immdef$code, truth = NULL,
    presets = list(rpsftm = modifyList(EXAMPLES$immdef$presets$rpsftm,
                                       list(options = list(gridsearch = FALSE, boot = FALSE))))),
  vig_ipe = list(
    vignette = "ipe", fit = "fit1",
    label = "Vignette ipe: Concorde trial example",
    description = "The first analysis of the ipe vignette: immdef, Weibull AFT, no bootstrap.",
    format = "subject", code = EXAMPLES$immdef$code, truth = NULL,
    presets = list(ipe = modifyList(EXAMPLES$immdef$presets$ipe, list(options = list(boot = FALSE))))),
  vig_ipe_shilong = list(
    vignette = "ipe", fit = "fit2",
    label = "Vignette ipe: SHIVA01, a case where IPE does not converge",
    description = paste("The convergence illustration of the ipe vignette: SHIVA01 with switching in both arms.",
                        "psi oscillates instead of converging, so the estimate should not be used."),
    format = "subject",
    code = 'sh <- trtswitch::shilong
sh <- sh[order(sh$bras.f, sh$id, sh$tstop), ]
data <- do.call(rbind, lapply(split(sh, list(sh$bras.f, sh$id), drop = TRUE), function(d) d[nrow(d), ]))
data <- data[order(data$bras.f, data$id), setdiff(names(data), c("ps", "ttc", "tran"))]
data$rx <- ifelse(data$co, ifelse(data$bras.f == "MTA", data$dco / data$ady, 1 - data$dco / data$ady),
                  ifelse(data$bras.f == "MTA", 1, 0))',
    truth = NULL,
    presets = list(ipe = list(map = list(id = "id", time = "tstop", event = "event", treat = "bras.f", rx = "rx",
                                         censor_time = "dcut", base_cov = SHILONG_B),
                              experimental = "MTA", options = list(boot = FALSE)))),
  vig_tsesimp = list(
    vignette = "tsesimp", fit = "fit2",
    label = "Vignette tsesimp: SHIVA01 example, bootstrap",
    description = "The bootstrap analysis of the tsesimp vignette: SHIVA01, switching in both arms, 1000 replicates, seed 12345.",
    format = "subject", code = EXAMPLES$shilong$code, truth = NULL,
    presets = list(tsesimp = modifyList(EXAMPLES$shilong$presets$tsesimp,
                                        list(options = list(swtrt_control_only = FALSE, offset = 1,
                                                            n_boot = 1000, seed = 12345))))),
  vig_tsegest = list(
    vignette = "tsegest", fit = "fit1",
    label = "Vignette tsegest: simulated example",
    description = "The analysis of the tsegest vignette: tsegestsim (seed 2000), root finding, offset 0, no bootstrap.",
    format = "counting", code = EXAMPLES$sim_panel$code, truth = 'sim$sumstat$simtrue_cox_hr',
    presets = list(tsegest = modifyList(EXAMPLES$sim_panel$presets$tsegest,
                                        list(options = list(gridsearch = FALSE, offset = 0, boot = FALSE))))),
  vig_ipcw = list(
    vignette = "ipcw", fit = "fit1",
    label = "Vignette ipcw: pooled logistic switching model (simulated)",
    description = "The first analysis of the ipcw vignette: tssim (seed 314159), pooled logistic switching model, no bootstrap.",
    format = "counting", code = TSSIM_CODE, truth = NULL,
    presets = list(ipcw = list(map = list(id = "id", tstart = "tstart", tstop = "tstop", event = "event",
                                          treat = "trtrand", swtrt = "xo", swtrt_time = "xotime",
                                          base_cov = "bprog", numerator = "bprog", denominator = c("bprog", "L")),
                               experimental = "1",
                               options = list(logistic_switching_model = TRUE, ns_df = 3, boot = FALSE)))),
  vig_ipcw_shilong = list(
    vignette = "ipcw", fit = "fit2",
    label = "Vignette ipcw: time-dependent Cox switching model (SHIVA01)",
    description = "The second analysis of the ipcw vignette: SHIVA01 in counting-process form, switching in both arms, Cox switching model, no bootstrap.",
    format = "counting", code = "data <- trtswitch::shilong", truth = NULL,
    presets = list(ipcw = list(map = list(id = "id", tstart = "tstart", tstop = "tstop", event = "event",
                                          treat = "bras.f", swtrt = "co", swtrt_time = "dco",
                                          base_cov = SHILONG_B, numerator = SHILONG_B,
                                          denominator = c(SHILONG_B, "ps", "ttc", "tran")),
                               experimental = "MTA",
                               options = list(swtrt_control_only = FALSE, boot = FALSE)))),
  vig_msm = list(
    vignette = "msm", fit = "fit1",
    label = "Vignette msm: pooled logistic switching model (simulated)",
    description = "The analysis of the msm vignette: tssim (seed 314159), no bootstrap.",
    format = "counting", code = TSSIM_CODE, truth = NULL,
    presets = list(msm = list(map = list(id = "id", tstart = "tstart", tstop = "tstop", event = "event",
                                         treat = "trtrand", swtrt = "xo", swtrt_time = "xotime",
                                         base_cov = "bprog", numerator = "bprog", denominator = c("bprog", "L")),
                              experimental = "1", options = list(ns_df = 3, boot = FALSE))))
)
EXAMPLES <- c(EXAMPLES, VIGNETTE_EXAMPLES)

example_choices <- function() {
  lab <- vapply(EXAMPLES, `[[`, "", "label")
  vig <- vapply(EXAMPLES, function(e) !is.null(e$vignette), TRUE)
  list("Examples" = stats::setNames(names(EXAMPLES)[!vig], lab[!vig]),
       "Examples from the trtswitch vignettes" = stats::setNames(names(EXAMPLES)[vig], lab[vig]))
}

# the vignettes installed with trtswitch, in the order of the Analysis tab
VIGNETTES <- c(rpsftm = "Rank preserving structural failure time models",
               ipe = "Iterative parameter estimation",
               tsesimp = "Simple two-stage estimation",
               tsegest = "Two-stage estimation with g-estimation",
               ipcw = "Inverse probability of censoring weights",
               msm = "Marginal structural model")

vignette_examples <- function(v) names(Filter(function(e) identical(e$vignette, v), EXAMPLES))

# Evaluate an example's code in a fresh environment; return data and, when the
# example is simulated, the true hazard ratio.
load_example <- function(key) {
  ex <- EXAMPLES[[key]]
  env <- new.env(parent = globalenv())
  eval(parse(text = ex$code), envir = env)
  truth <- if (!is.null(ex$truth)) unname(eval(parse(text = ex$truth), envir = env)) else NULL
  list(data = as.data.frame(env$data), code = ex$code, truth = truth, truth_code = ex$truth,
       format = ex$format, label = ex$label)
}

# Read an uploaded file; return a plain data.frame (labelled SAS columns are
# converted to their underlying values).
read_upload <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  d <- switch(ext,
    csv = utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
    txt = utils::read.delim(path, stringsAsFactors = FALSE, check.names = FALSE),
    xlsx = , xls = as.data.frame(readxl::read_excel(path)),
    sas7bdat = as.data.frame(haven::read_sas(path)),
    xpt = as.data.frame(haven::read_xpt(path)),
    rds = as.data.frame(readRDS(path)),
    stop("Unsupported file type: .", ext, ". Use csv, txt, xlsx, sas7bdat, xpt or rds."))
  d[] <- lapply(d, function(x) if (inherits(x, "haven_labelled")) as.vector(haven::zap_labels(x)) else x)
  d
}

upload_code <- function(name, var = "data") {
  ext <- tolower(tools::file_ext(name))
  rhs <- switch(ext,
    csv = sprintf('read.csv("%s", stringsAsFactors = FALSE)', name),
    txt = sprintf('read.delim("%s", stringsAsFactors = FALSE)', name),
    xlsx = , xls = sprintf('as.data.frame(readxl::read_excel("%s"))', name),
    sas7bdat = sprintf('as.data.frame(haven::zap_labels(haven::read_sas("%s")))', name),
    xpt = sprintf('as.data.frame(haven::zap_labels(haven::read_xpt("%s")))', name),
    rds = sprintf('as.data.frame(readRDS("%s"))', name),
    sprintf('read.csv("%s")', name))
  paste(var, "<-", rhs)
}

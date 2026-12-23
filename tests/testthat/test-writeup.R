# The methods and results text is written from the run: every number in it
# must be the one the fit returned, and each setting must be described as
# trtswitch used it.

writeup_run <- function(example, method, overrides = list(boot = FALSE), also_norecensor = TRUE) {
  p <- run_preset(example, method, overrides)
  a0 <- if (also_norecensor) norecensor_args(method, p$args)
  list(method = method, fit = p$run$fit, fit0 = if (!is.null(a0)) run_method(method, p$prep$data, a0)$fit,
       args = p$args, data = p$prep$data, map = p$prep$map,
       itt = itt_reference(method, p$prep$data, p$prep$map), truth = p$ex$truth)
}

test_that("the text of every method carries the numbers of its fit", {
  cases <- list(c("sim_subject", "rpsftm"), c("immdef", "ipe"), c("sim_subject", "tsesimp"),
                c("sim_panel", "tsegest"), c("sim_panel", "ipcw"), c("sim_panel", "msm"))
  for (cs in cases) {
    r <- writeup_run(cs[1], cs[2]); m <- cs[2]; f <- r$fit
    w <- writeup(r)
    info <- paste(cs, collapse = "/")
    expect_match(w$methods, sprintf("(%s; %s)", WRITEUP_ABBR[[m]], WRITEUP_REF[[m]]), fixed = TRUE, info = info)
    expect_match(w$methods, sprintf("trtswitch package, version %s", utils::packageVersion("trtswitch")), fixed = TRUE, info = info)
    expect_match(w$results, sprintf("The ITT hazard ratio was %s.", wu_ci(r$itt$hr, r$itt$lower, r$itt$upper)), fixed = TRUE, info = info)
    expect_match(w$results, sprintf("After adjustment with %s, the hazard ratio was %s.", WRITEUP_ABBR[[m]],
                                    wu_ci(f$hr, f$hr_CI[1], f$hr_CI[2])), fixed = TRUE, info = info)
    es <- f$event_summary[f$event_summary$treated == 0, ]
    expect_match(w$results, sprintf("In the control arm, %d of %d patients", as.integer(es$switch_n), as.integer(es$n)), fixed = TRUE, info = info)
    if (m %in% c("rpsftm", "ipe", "tsesimp", "tsegest")) {
      expect_match(w$results, sprintf("= %s (95%% CI %s, %s)", wu_num(f$psi), wu_num(f$psi_CI[1]), wu_num(f$psi_CI[2])), fixed = TRUE, info = info)
      expect_match(w$results, sprintf("of %s", wu_num(exp(-f$psi), 2)), fixed = TRUE, info = info)
      expect_match(w$results, sprintf("Without re-censoring, the hazard ratio was %s.", wu_ci(r$fit0$hr, r$fit0$hr_CI[1], r$fit0$hr_CI[2])), fixed = TRUE, info = info)
      expect_match(w$methods, "re-censored at their administrative censoring time", fixed = TRUE, info = info)
    }
    if (!is.null(r$truth)) expect_match(w$results, sprintf("true hazard ratio in the simulated trial was %s", fmt(r$truth)), fixed = TRUE, info = info)
    # the interval as trtswitch computed it, without the bootstrap
    expect_match(w$methods, if (grepl("log-rank", f$hr_CI_type)) "preserve the p-value of the ITT log-rank test"
                            else "does not reflect the uncertainty", fixed = TRUE, info = info)
  }
})

test_that("events, weights and model terms are described from the fit", {
  r <- writeup_run("immdef", "ipe")
  es <- r$fit$event_summary[r$fit$event_summary$treated == 0, ]
  expect_match(writeup_results(r), sprintf("Re-censoring converted %d of %d control-arm events", as.integer(es$event_n - es$event_out_n), as.integer(es$event_n)), fixed = TRUE)
  expect_match(writeup_methods(r), "Weibull accelerated failure time model", fixed = TRUE)

  w <- writeup_run("sim_panel", "ipcw")
  es <- w$fit$event_summary[w$fit$event_summary$treated == 0, ]
  ws <- w$fit$weight_summary[w$fit$weight_summary$treated == 0, ]
  expect_match(writeup_results(w), sprintf("%d of %d control-arm events remained", as.integer(es$event_out_n), as.integer(es$event_n)), fixed = TRUE)
  expect_match(writeup_results(w), sprintf("median of %s and ranged from %s to %s", fmt(ws$Median), fmt(ws$Min), fmt(ws$Max)), fixed = TRUE)
  expect_match(writeup_methods(w), "the numerator model included bprog, and the denominator model bprog and cattdc", fixed = TRUE)

  g <- writeup_run("sim_panel", "tsegest")
  expect_match(writeup_methods(g), "on bprog, cattdc, the interaction of bprog and cattdc, timePFSobs and visit7on", fixed = TRUE)
  expect_identical(wu_vars(c("a:b", "c")), "the interaction of a and b and c")
})

test_that("the text follows the settings: bootstrap, re-censoring, the modifier, convergence", {
  b <- writeup_run("immdef", "rpsftm", list(n_boot = 100, seed = 11), also_norecensor = FALSE)
  expect_match(writeup_methods(b), "by bootstrapping the whole procedure (100 resamples, seed 11)", fixed = TRUE)
  expect_false(grepl("repeated without re-censoring", writeup_methods(b), fixed = TRUE))

  n <- writeup_run("immdef", "rpsftm", list(boot = FALSE, recensor = FALSE), also_norecensor = FALSE)
  expect_match(writeup_methods(n), "Counterfactual survival times were not re-censored.", fixed = TRUE)
  expect_false(grepl("Re-censoring converted", writeup_results(n), fixed = TRUE))

  k <- writeup_run("immdef", "rpsftm", list(boot = FALSE, treat_modifier = 0.5), also_norecensor = FALSE)
  expect_match(writeup_methods(k), "multiplied by 0.5 on the log time-ratio scale", fixed = TRUE)

  i <- writeup_run("vig_ipe_shilong", "ipe", list())
  cv <- ipe_convergence(i$fit)
  expect_match(writeup_results(i), sprintf("IPE did not converge: \u03c8 = %s", wu_num(cv$psi, 4)), fixed = TRUE)
  expect_match(writeup_results(i), "in the experimental arm, 25 of 100 patients", fixed = TRUE)   # both arms switched
})

test_that("the text goes into the report and into Word", {
  r <- writeup_run("sim_subject", "rpsftm")
  r$checks <- check_inputs(r$data, "rpsftm", r$map); r$script <- "# script"; r$seconds <- 1; r$data_label <- "x"
  html <- report_html(r)
  expect_match(html, "Methods and results text", fixed = TRUE)
  expect_match(html, writeup_methods(r), fixed = TRUE)
  skip_if_not_installed("officer")
  f <- tempfile(fileext = ".docx"); on.exit(unlink(f))
  write_writeup_docx(f, writeup(r))
  expect_gt(file.size(f), 5000)
  expect_match(writeup_plain(writeup(r)), "^Methods\n")
})

test_that("Methods at a glance lists the six methods, and Compare sums up a comparison", {
  html <- as.character(htmltools::renderTags(methods_glance_ui())$html)
  expect_identical(lengths(regmatches(html, gregexpr("<tr>", html, fixed = TRUE))), 7L)     # the header and six methods
  for (m in names(METHODS)) expect_match(html, paste0(METHODS[[m]]$fn, "()"), fixed = TRUE)
  rows <- data.frame(method = c("rpsftm", "ipcw", "msm"), hr = c(0.54, 0.56, NA))
  expect_identical(compare_summary_text(rows, 0.62, 0.56),
                   "Across the 2 methods, the adjusted hazard ratios ranged from 0.54 (RPSFTM) to 0.56 (IPCW), against an ITT hazard ratio of 0.62 and a true hazard ratio of 0.56.")
  expect_null(compare_summary_text(data.frame(method = "ipe", hr = NA)))
})

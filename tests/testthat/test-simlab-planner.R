test_that("one simulated trial at the defaults is the bundled tsegestsim example", {
  r <- run_sim_trial(list())
  for (m in c("rpsftm", "tsesimp", "tsegest", "ipcw")) {
    key <- if (METHODS[[m]]$format == "subject") "sim_subject" else "sim_panel"
    ref <- run_preset(key, m, list(boot = FALSE))$run$fit$hr
    expect_equal(r$rows$hr[r$rows$method == m], ref, tolerance = 1e-10)
  }
  expect_equal(r$truth_sample, load_example("sim_subject")$truth, tolerance = 1e-10)
  expect_equal(r$truth, 0.558, tolerance = 0.01)              # from 100,000 simulated patients
  expect_equal(r$switching$switched, 86L)
  expect_match(sim_trial_story(r), "86 of 167", fixed = TRUE)
  expect_s3_class(estimate_plot(sim_trial_plot_rows(r), r$truth), "ggplot")
  expect_match(r$code, "tsegestsim(", fixed = TRUE)
})

test_that("the lab controls map onto tsegestsim arguments", {
  a <- sim_args(list(switch_mult = 2, trtlghr = -0.2, tdxo = FALSE, catmult = 1, n = 300))
  expect_equal(a$ppoor, 0.2); expect_equal(a$ppoormet, 0.8); expect_equal(a$pgoodmet, 0.4)
  expect_equal(a$trtlghr, -0.2); expect_identical(a$tdxo, 0L); expect_identical(a$n, 300L)
  expect_equal(sim_args(list(switch_mult = 3))$ppoormet, 1)    # probabilities are capped at 1
})

test_that("repeated trials report bias and coverage against the truth", {
  r <- run_sim_repeat(list(), reps = 4, methods = c("rpsftm", "ipcw"))
  expect_setequal(r$summary$method, c("itt", "rpsftm", "ipcw"))
  expect_equal(nrow(r$estimates), 4 * 3)
  expect_true(all(r$summary$coverage >= 0 & r$summary$coverage <= 100))
  expect_true(r$summary$pct_bias[r$summary$method == "itt"] > 0)    # ITT is diluted toward 1
  tab <- sim_repeat_table(r)
  expect_identical(tab$Interval[tab$Method == "ITT, unadjusted"], "Cox model (targets the ITT effect)")
  expect_s3_class(sim_repeat_plot(r), "ggplot")
  expect_match(sim_repeat_story(r), "Across 4 simulated trials", fixed = TRUE)
})

test_that("the re-censoring study runs trtswitch's recensor_sim_rpsftm for each rule", {
  r <- run_recensor_rules(nsim = 50, boot = FALSE, seed = 1)
  expect_identical(r$table$key, RECENSOR_RULES$key)
  expect_true(all(abs(r$table$true_hr - 0.5) < 1e-4))
  # same trials for every rule: no re-censoring overstates the HR, and dropout times included understate it
  b <- stats::setNames(r$table$pct_bias, r$table$key)
  expect_gt(b[["none"]], b[["all_admin"]])
  expect_lt(b[["all_dropout"]], b[["all_admin"]])
  expect_true(all(is.na(r$table$cover_boot)))
  expect_false("Coverage: bootstrap" %in% names(recensor_table(r)))
  expect_match(recensor_story(r), "administrative times", fixed = TRUE)
})

test_that("the SAP planner rates the methods from the answers, and says why", {
  a <- plan_assess(list())                                           # the defaults
  expect_setequal(a$method, names(METHODS))
  expect_identical(a$status[a$method == "rpsftm"], "possible")       # common treatment effect doubtful
  ideal <- list(d_cte = "yes", d_nuc = "yes", c_tv_cov = "yes", b_share = "mid", b_gap = "soon")
  b <- plan_assess(ideal)
  expect_identical(b$status[b$method == "rpsftm"], "candidate")
  expect_identical(b$status[b$method == "tsesimp"], "candidate")
  s <- plan_suggest(b, ideal)
  expect_identical(s$main, c("rpsftm", "tsesimp"))
  expect_true(any(grepl("IPE", s$sensitivity)))
  # switching at any time rules out the two-stage methods, not IPCW
  c2 <- plan_assess(modifyList(ideal, list(b_when = "anytime")))
  expect_identical(c2$status[c2$method %in% c("tsesimp", "tsegest")], c("not", "not"))
  expect_identical(c2$status[c2$method == "ipcw"], "candidate")
  expect_identical(plan_suggest(c2, modifyList(ideal, list(b_when = "anytime")))$main, c("rpsftm", "ipcw"))
  # a delay before switching moves the choice to g-estimation
  d2 <- modifyList(ideal, list(b_gap = "delay"))
  expect_identical(plan_suggest(plan_assess(d2), d2)$main, c("rpsftm", "tsegest"))
  # no switch dates: nothing fits
  n <- plan_assess(list(c_dates = "no"))
  expect_true(all(n$status == "not"))
  expect_true(plan_suggest(n, list(c_dates = "no"))$fallback)
  # another therapy: RPSFTM only by assuming it acts like the experimental treatment
  o <- plan_assess(modifyList(ideal, list(a_to = "other")))
  expect_identical(o$status[o$method == "rpsftm"], "possible")
  expect_match(o$reason[o$method == "rpsftm"], "acts like the experimental treatment", fixed = TRUE)
})

test_that("the SAP drafts follow the reviewed wording and fill the study details", {
  tx <- plan_sap_text(c("rpsftm", "tsesimp", "ipcw"), list(a_stage = "data"), list(endpoint = "OS", n_boot = 2000, seed = "20261123"))
  expect_match(tx$rpsftm, "A supplementary analysis of OS will be conducted using a rank-preserving structural failure time model", fixed = TRUE)
  expect_match(tx$rpsftm, "switchers and non-switchers alike", fixed = TRUE)
  expect_match(tx$rpsftm, "2000 replicates, seed 20261123", fixed = TRUE)
  expect_match(tx$tsesimp, "bootstrapping both stages together", fixed = TRUE)
  expect_match(tx$tsesimp, "randomization is not preserved", fixed = TRUE)
  expect_match(tx$ipcw, "weight distribution will be reported", fixed = TRUE)
  expect_match(plan_sap_text("rpsftm", list(a_stage = "plan"))$rpsftm, "may be conducted", fixed = TRUE)
  f <- tempfile(fileext = ".docx")
  a <- plan_assess(list()); s <- plan_suggest(a, list())
  plan_docx(f, plan_defaults(), a, s, tx, list())
  expect_gt(file.size(f), 5000)
})

test_that("the planner tab updates and offers Word and text downloads", {
  rq <- reactiveVal(NULL)
  testServer(plannerServer, args = list(request = rq), {
    session$setInputs(b_when = "anytime", d_cte = "yes", d_nuc = "yes", c_tv_cov = "yes")
    expect_identical(assess()$status[assess()$method == "tsesimp"], "not")
    expect_match(output$methods$html, "Not suitable", fixed = TRUE)
    expect_match(output$suggest$html, "IPCW", fixed = TRUE)
    session$setInputs(try_ipcw = 1)
    expect_identical(rq()$method, "ipcw")
    expect_identical(rq()$example, "sim_panel")
  })
})

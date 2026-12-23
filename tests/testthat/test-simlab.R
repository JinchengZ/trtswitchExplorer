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

# The validation checks must pass for the installed trtswitch; the tour of
# Start here visits the tabs that exist.

test_that("the tour of Start here opens each tab in turn", {
  tabs <- c("intro", "data", "analysis", "compare", "simlab", "vignettes", "methods")
  expect_true(all(vapply(TOUR_STEPS, function(s) s$tab %in% tabs, TRUE)))
  testServer(introServer, {
    session$setInputs(tour = 1)
    expect_identical(session$returned()$tab, "intro")
    session$setInputs(tour_next = 1)
    expect_identical(session$returned()$tab, "data")
    session$setInputs(go_methods = 1)
    expect_identical(session$returned()$tab, "methods")
  })
})

test_that("the quick validation passes in this environment", {
  v <- run_validation("quick")
  s <- validation_summary(v)
  bad <- v$results[!v$results$pass, c("check", "quantity", "diff", "error")]
  expect_true(s$all_pass, info = paste(capture.output(print(bad)), collapse = "\n"))
  expect_gte(s$n_checks, 25)
  html <- validation_report_html(v)
  expect_match(html, sprintf("%d of %d checks passed", s$n_pass, s$n_checks), fixed = TRUE)
  expect_false("rpsftm" %in% loadedNamespaces())    # the rpsftm package ran in its own process
})

test_that("the outcome model of every method refits with survival, and PH is tested", {
  cases <- list(c("sim_subject", "rpsftm"), c("immdef", "ipe"), c("shilong", "tsesimp"), c("adam", "tsegest"), c("adam", "ipcw"), c("adam", "msm"))
  for (cs in cases) {
    f <- run_preset(cs[1], cs[2], list(n_boot = 100, seed = 2))$run$fit
    expect_equal(coxph_refit(cs[2], f), f$hr, tolerance = 1e-10, info = paste(cs, collapse = "/"))
    ph <- expect_silent(ph_check(cs[2], f))
    expect_true(ph$p_treated >= 0 && ph$p_treated <= 1)
    expect_s3_class(boot_plot(f), "ggplot")
    expect_identical(names(ph_status_row(ph)), c("Item", "Status", "Detail"))
  }
})

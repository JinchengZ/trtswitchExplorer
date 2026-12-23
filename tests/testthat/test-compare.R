test_that("comparing on the simulated trial runs all six methods and matches the single runs", {
  cmp <- run_compare("sim", boot = TRUE, n_boot = 100, seed = 314159)
  expect_setequal(cmp$rows$method, c("rpsftm", "ipe", "tsesimp", "tsegest", "ipcw", "msm"))
  expect_true(all(is.finite(cmp$rows$hr)))
  expect_true(all(cmp$rows$type == "bootstrap"))
  expect_equal(cmp$truth, 0.558, tolerance = 1e-3)
  expect_equal(cmp$itt$hr, 0.6243130, tolerance = 1e-6)
  for (m in c("rpsftm", "tsegest", "ipcw")) {
    key <- COMPARE_SETS$sim$methods[[m]]
    single <- run_preset(key, m, list(boot = TRUE, n_boot = 100, seed = 314159))$run$fit
    expect_equal(cmp$rows$hr[cmp$rows$method == m], single$hr, tolerance = 1e-10)
  }
  rows <- compare_plot_rows(cmp)
  expect_equal(nrow(rows), 7)
  expect_s3_class(estimate_plot(rows, cmp$truth), "ggplot")
})

test_that("the comparison script reproduces every hazard ratio", {
  cmp <- run_compare("sim", boot = TRUE, n_boot = 100, seed = 11)
  env <- new.env(parent = globalenv())
  eval(parse(text = paste(cmp$script, collapse = "\n")), envir = env)
  expect_equal(env$results$hr, cmp$rows$hr, tolerance = 1e-10)
  expect_equal(unname(exp(coef(env$itt))), cmp$itt$hr, tolerance = 1e-10)
})

test_that("the two-way and immdef comparisons run", {
  a <- run_compare("shilong", boot = TRUE, n_boot = 100)
  expect_identical(a$rows$method, c("tsesimp", "ipcw"))
  expect_true(all(is.finite(a$rows$hr)))
  b <- run_compare("immdef", boot = FALSE)
  expect_identical(b$rows$method, c("rpsftm", "ipe"))
  expect_true(all(grepl("^Check:", b$rows$flags)))     # no bootstrap is flagged
})

test_that("Compare tab runs from the UI", {
  testServer(compareServer, {
    session$setInputs(set = "immdef", boot = TRUE, n_boot = 100, seed = 3)
    session$setInputs(run = 1)
    r <- session$returned()
    expect_equal(nrow(r$rows), 2)
    expect_match(output$story$html, compare_summary_text(r$rows, r$itt$hr, r$truth), fixed = TRUE)
    expect_match(output$story$html, "against an ITT hazard ratio of", fixed = TRUE)
    expect_match(output$table, "RPSFTM", fixed = TRUE)
  })
})

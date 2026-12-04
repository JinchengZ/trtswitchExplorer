# The app must reproduce numbers already verified outside it:
#   * a six-method forest computed outside the app (n_boot 1000, seed 314159),
#     which was built with dplyr; the app rebuilds the data in base R
#   * the shilong two-stage example and the immdef RPSFTM analysis with the bootstrap.

forest <- VALIDATION_FOREST   # the same values as the Validation tab (R/validation.R)

for (i in seq_len(nrow(forest))) local({
  r <- forest[i, ]
  test_that(sprintf("%s preset reproduces the reference forest", r$method), {
    out <- run_preset(r$example, r$method, list(n_boot = 1000, seed = 314159))
    f <- out$run$fit
    expect_equal(f$hr, r$hr, tolerance = 1e-6)
    expect_equal(unname(f$hr_CI), c(r$lo, r$hi), tolerance = 1e-6)
    expect_identical(f$hr_CI_type, "bootstrap")
  })
})

test_that("the simulated example gives the reference true HR and ITT HR", {
  ex <- load_example("sim_subject")
  expect_equal(ex$truth, 0.558, tolerance = 1e-3)
  out <- run_preset("sim_subject", "rpsftm", list(boot = FALSE))
  itt <- itt_reference("rpsftm", out$prep$data, out$prep$map)
  expect_equal(itt$hr, 0.6243130, tolerance = 1e-6)
})

test_that("shilong two-stage matches the reference and recodes the treatment explicitly", {
  out <- run_preset("shilong", "tsesimp", list(boot = FALSE))
  f <- out$run$fit
  expect_equal(f$hr, 0.913, tolerance = 1e-3)
  expect_equal(unname(f$hr_CI), c(0.636, 1.310), tolerance = 2e-3)
  expect_equal(f$pvalue, 0.620, tolerance = 1e-3)
  expect_true(any(grepl('as.integer(as.character(data$bras.f) == "MTA")', out$script, fixed = TRUE)))
  itt <- itt_reference("tsesimp", out$prep$data, out$prep$map)
  expect_equal(itt$hr, 1.264796, tolerance = 1e-5)
  b <- run_preset("shilong", "tsesimp", list(n_boot = 1000, seed = 12345))$run$fit
  expect_equal(unname(b$hr_CI), c(0.557, 1.495), tolerance = 2e-3)
})

test_that("immdef RPSFTM matches the slide numbers (bootstrap 1000, seed 314159)", {
  f <- run_preset("immdef", "rpsftm", list(n_boot = 1000, seed = 314159))$run$fit
  expect_equal(f$hr, 0.759, tolerance = 1e-3)
  expect_equal(unname(f$hr_CI), c(0.563, 1.023), tolerance = 1e-3)
  expect_equal(f$pvalue, 0.0706, tolerance = 1e-3)
})

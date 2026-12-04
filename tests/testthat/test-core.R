test_that("the exported script reproduces the app's result in a clean session", {
  out <- run_preset("immdef", "rpsftm", list(n_boot = 200, seed = 7))
  env <- new.env(parent = globalenv())
  eval(parse(text = paste(setdiff(out$script, "sessionInfo()"), collapse = "\n")), envir = env)
  expect_equal(env$fit$hr, out$run$fit$hr)
  expect_equal(env$fit$hr_CI, out$run$fit$hr_CI)
})

test_that("the script for a counting-process method also runs and matches", {
  out <- run_preset("sim_panel", "ipcw", list(n_boot = 100, seed = 3))
  env <- new.env(parent = globalenv())
  eval(parse(text = paste(setdiff(out$script, "sessionInfo()"), collapse = "\n")), envir = env)
  expect_equal(env$fit$hr, out$run$fit$hr)
  expect_true(abs(env$itt$coefficients - log(itt_reference("ipcw", out$prep$data, out$prep$map)$hr)) < 1e-10)
})

test_that("app defaults: bootstrap on with a fixed seed, re-censoring on administrative times", {
  out <- run_preset("immdef", "rpsftm", list(n_boot = 100))
  expect_true(out$args$boot)
  expect_identical(out$args$seed, 314159L)
  expect_true(out$args$recensor)
  expect_true(out$args$admin_recensor_only)
  s <- paste(out$script, collapse = "\n")
  expect_match(s, "boot = TRUE", fixed = TRUE)
  expect_match(s, "seed = 314159", fixed = TRUE)
})

test_that("options that are switched off do not reach the call", {
  args <- build_args("rpsftm", list(id = "id", time = "t", event = "e", treat = "a", rx = "rx", censor_time = "c"),
                     modifyList(option_defaults("rpsftm"), list(recensor = FALSE, boot = FALSE)))
  expect_false(args$recensor)
  expect_null(args$admin_recensor_only)
  expect_null(args$n_boot)
  expect_null(args$aft_dist)        # only with psi_test = "lifereg"
})

test_that("a factor treatment is recoded with the chosen experimental level", {
  d <- data.frame(id = 1:4, arm = factor(c("B", "A", "B", "A")))
  p <- prepare_data(d, list(treat = "arm"), "B")
  expect_identical(p$map$treat, "treat01")
  expect_identical(p$data$treat01, c(1L, 0L, 1L, 0L))
  p01 <- prepare_data(data.frame(arm = c(0, 1)), list(treat = "arm"), "1")
  expect_identical(p01$map$treat, "arm")
  expect_length(p01$code, 0)
})

test_that("checks catch the common data errors", {
  d <- transform(trtswitch::immdef, rx = 1 - xoyrs / progyrs)
  map <- list(id = "id", time = "progyrs", event = "prog", treat = "imm", rx = "rx", censor_time = "censyrs")
  expect_length(check_inputs(d, "rpsftm", map)$errors, 0)
  expect_match(check_inputs(rbind(d, d[1, ]), "rpsftm", map)$errors, "one row per patient")
  expect_match(check_inputs(d, "rpsftm", modifyList(map, list(rx = "")))$errors, "Required")
  bad <- d; bad$rx[1] <- 1.5
  expect_true(any(grepl("rx should lie", check_inputs(bad, "rpsftm", map)$warnings)))
  late <- d; late$censyrs[1] <- late$progyrs[1] / 2
  expect_true(any(grepl("beyond the administrative censoring time", check_inputs(late, "rpsftm", map)$warnings)))
})

test_that("few non-switchers are flagged for two-stage", {
  ex <- load_example("sim_subject")
  d <- ex$data
  ctl_non <- which(d$trtrand == 0 & d$pd == 1 & d$swtrt == 0)
  d <- d[-ctl_non[-(1:5)], ]                       # keep only 5 progressed non-switchers
  map <- EXAMPLES$sim_subject$presets$tsesimp$map
  w <- check_inputs(d, "tsesimp", map)$warnings
  expect_true(any(grepl("Only 5 progressed control patients did not switch", w)))
})

test_that("summaries: minimum set and estimate table", {
  out <- run_preset("sim_subject", "tsesimp", list(n_boot = 100, seed = 1))
  ms <- minimum_set("tsesimp", out$run$fit, out$args, out$run$seconds)
  expect_equal(nrow(ms), 5)
  expect_match(ms[[2]][4], "of 100")
  itt <- itt_reference("tsesimp", out$prep$data, out$prep$map)
  et <- estimate_table("tsesimp", out$run$fit, itt, out$ex$truth)
  expect_true("True HR without switching (simulation)" %in% et$Analysis)
  expect_true(length(fit_plots(out$run$fit)) >= 2)
})

test_that("summary(fit) is short: compact call, and the Call block is not shown", {
  for (m in c("rpsftm", "tsesimp")) {
    out <- run_preset(if (m == "rpsftm") "immdef" else "sim_subject", m, list(boot = FALSE))
    cl <- paste(deparse(out$run$fit$call), collapse = " ")
    expect_true(startsWith(cl, paste0(m, "(data = data, ")))
    expect_lt(nchar(cl), 600)
    s <- summary_text(out$run$fit)
    expect_false(any(s == "Call:"))
    expect_lt(length(s), 150)
    expect_true(any(grepl("reporting checklist", s)))
  }
})

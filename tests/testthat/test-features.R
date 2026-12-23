test_that("IPE non-convergence is a Problem, and the summary says so", {
  bad <- run_preset("vig_ipe_shilong", "ipe")$run$fit
  cv <- ipe_convergence(bad)
  expect_false(cv$ok)
  expect_equal(cv$psi, 0.9531362, tolerance = 1e-6)
  expect_equal(cv$refit, 0.9497658, tolerance = 1e-6)
  st <- status_rows("ipe", bad, list(boot = FALSE))
  expect_identical(st$Status[st$Item == "IPE convergence"], "problem")
  expect_match(narrative("ipe", bad), "did not solve its fixed-point equation", fixed = TRUE)

  good <- run_preset("immdef", "ipe", list(boot = FALSE))$run$fit
  expect_true(ipe_convergence(good)$ok)
  st2 <- status_rows("ipe", good, list(boot = FALSE))
  expect_identical(st2$Status[st2$Item == "IPE convergence"], "ok")
  expect_false(grepl("fixed-point", narrative("ipe", good), fixed = TRUE))
})

test_that("treat_modifier gives control-arm switchers a smaller effect (trtswitch >= 0.2.9)", {
  h1 <- run_preset("immdef", "rpsftm", list(boot = FALSE))$run$fit
  h5 <- run_preset("immdef", "rpsftm", list(boot = FALSE, treat_modifier = 0.5))$run$fit
  expect_gt(h5$hr, h1$hr)                                   # a smaller effect in switchers moves the HR toward ITT
  j <- run_preset("immdef", "rpsftm", list(boot = FALSE, gridsearch = FALSE, treat_modifier = 0.5))$run$fit
  expect_equal(j$psi, -0.1704931, tolerance = 1e-6)          # the JSS manuscript's sensitivity analysis
  expect_equal(j$hr, 0.782, tolerance = 1e-3)
  v <- sensitivity_variants("rpsftm", run_preset("immdef", "rpsftm", list(boot = FALSE))$args)
  expect_true(all(c("Smaller effect in control-arm switchers (treat_modifier 0.8)",
                    "Smaller effect in control-arm switchers (treat_modifier 0.5)") %in% names(v)))
  expect_false(any(grepl("treat_modifier", names(sensitivity_variants("tsesimp", list())))))
})

test_that("sensitivity variants change one setting each and skip the setting as run", {
  p <- run_preset("immdef", "rpsftm", list(boot = FALSE))
  v <- sensitivity_variants("rpsftm", p$args)
  expect_false("g-estimation test: log-rank" %in% names(v))       # the setting as run
  expect_true(all(c("g-estimation test: Cox model (phreg)", "Without re-censoring") %in% names(v)))
  expect_false("AFT distribution: Weibull" %in% names(sensitivity_variants("ipe", list(recensor = TRUE))))  # package default
  expect_false("Switching model: time as a spline, 3 df" %in% names(sensitivity_variants("tsegest", list())))
  expect_false("Without re-censoring" %in% names(sensitivity_variants("ipe", list(recensor = FALSE))))

  s <- run_sensitivity("rpsftm", p$prep$data, p$args, boot = FALSE)
  expect_identical(s$rows$label[1], "Analysis as run")
  expect_equal(s$rows$hr[1], p$run$fit$hr, tolerance = 1e-10)
  expect_true(all(is.finite(s$rows$hr)))
  expect_equal(nrow(s$rows), 1 + length(v))
  # the calls reproduce the estimates
  env <- new.env(); env$data <- p$prep$data
  eval(parse(text = paste(s$calls, collapse = "\n")), envir = env)
  expect_equal(vapply(seq_len(nrow(s$rows)), function(i) env[[paste0("sens", i)]]$hr, 0), s$rows$hr, tolerance = 1e-10)
  expect_match(sensitivity_story(s), "ranges from", fixed = TRUE)
  expect_s3_class(estimate_plot(sensitivity_plot_rows(s, list(hr = 0.8, lower = 0.6, upper = 1.1))), "ggplot")

  w <- run_preset("sim_panel", "ipcw", list(boot = FALSE))
  sw <- run_sensitivity("ipcw", w$prep$data, w$args)
  expect_true(all(c("Unstabilized weights", "Weights truncated at the 95th percentile", "Switching model: Cox") %in% sw$rows$label))
  expect_false("Switching model: pooled logistic" %in% sw$rows$label)   # the preset uses it
  expect_true(all(is.finite(sw$rows$hr)))
})

test_that("the HTML report is self-contained and complete", {
  p <- run_preset("sim_subject", "rpsftm", list(n_boot = 100, seed = 7))
  r <- list(method = "rpsftm", fit = p$run$fit, args = p$args, data = p$prep$data, map = p$prep$map,
            itt = itt_reference("rpsftm", p$prep$data, p$prep$map), truth = p$ex$truth, script = p$script,
            checks = check_inputs(p$prep$data, "rpsftm", p$prep$map), seconds = p$run$seconds,
            data_label = p$ex$label)
  s <- run_sensitivity("rpsftm", p$prep$data, p$args)
  f <- tempfile(fileext = ".html")
  write_report(f, r, s)
  html <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_gt(length(gregexpr("data:image/png;base64", html, fixed = TRUE)[[1]]), 3)
  for (txt in c(ci_text(r$fit$hr, r$fit$hr_CI[1], r$fit$hr_CI[2]), "Minimum set to deliver", "Sensitivity analyses",
                "NICE TSD 24", "R script", "sessionInfo", "Session information", "true hazard ratio"))
    expect_match(html, txt, fixed = TRUE)
  expect_false(grepl("<script src=", html, fixed = TRUE))          # nothing loaded from outside
  expect_false(grepl("<link ", html, fixed = TRUE))
  expect_match(html, "--bs-primary", fixed = TRUE)                 # the app's Bootstrap CSS is inlined
})

test_that("settings round-trip through JSON and links open an example", {
  d <- c(load_example("immdef"), list(key = "immdef", name = "immdef"))
  map <- EXAMPLES$immdef$presets$rpsftm$map
  opts <- modifyList(option_defaults("rpsftm"), list(n_boot = 300, psi_test = "phreg"))
  s <- settings_list(d, "rpsftm", c(map, list(stratum = "", base_cov = character())), opts, "1", FALSE)
  f <- tempfile(fileext = ".json"); writeLines(settings_json(s), f)
  s2 <- read_settings(f)
  expect_identical(s2$data$example, "immdef")
  expect_identical(s2$method, "rpsftm")
  expect_identical(unlist(s2$map[names(map)]), unlist(map))
  pr <- settings_preset(s2)
  args <- build_args("rpsftm", pr$map, modifyList(option_defaults("rpsftm"), pr$options))
  expect_identical(args$n_boot, 300L)
  expect_identical(args$psi_test, "phreg")
  expect_false(pr$also_norecensor)

  bad <- tempfile(fileext = ".json"); writeLines('{"app": "other"}', bad)
  expect_error(read_settings(bad), "Not a settings file")

  q <- query_request(list(example = "sim_subject", method = "rpsftm", run = "1"))
  expect_identical(q[c("example", "method", "autorun", "go")],
                   list(example = "sim_subject", method = "rpsftm", autorun = TRUE, go = "analysis"))
  expect_identical(query_request(list(example = "sim_panel"))$method, "tsegest")      # first preset
  expect_identical(query_request(list(tab = "compare"))$tab, "compare")
  expect_identical(query_request(list(tab = "simlab"))$tab, "simlab")
  expect_identical(query_request(list(tab = "methods"))$tab, "methods")
  expect_identical(query_request(list(tab = "guide"))$tab, "methods")          # older links
  expect_identical(query_request(list(tab = "validation"))$tab, "methods")
  expect_null(query_request(list(tab = "planner")))
  expect_null(query_request(list(example = "nope")))
  expect_identical(share_link(list(url_protocol = "http:", url_hostname = "127.0.0.1", url_port = "8765", url_pathname = "/"),
                              "immdef", "ipe"), "http://127.0.0.1:8765/?example=immdef&method=ipe&run=1")
})

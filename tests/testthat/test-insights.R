test_that("the summary sentence tells the story of the run", {
  out <- run_preset("sim_subject", "tsesimp", list(n_boot = 100, seed = 1))
  fit0 <- run_method("tsesimp", out$prep$data, modifyList(out$args, list(recensor = FALSE, admin_recensor_only = NULL)))$fit
  itt <- itt_reference("tsesimp", out$prep$data, out$prep$map)
  s <- narrative("tsesimp", out$run$fit, fit0, itt, out$ex$truth, out$args)
  expect_match(s, "In the control arm, 165 of 167 patients progressed and 86 switched", fixed = TRUE)
  expect_match(s, sprintf("moved the hazard ratio from %s (ITT)", fmt(itt$hr)), fixed = TRUE)
  expect_match(s, "bootstrap of the whole procedure", fixed = TRUE)
  expect_match(s, "Without re-censoring, it is", fixed = TRUE)
  expect_match(s, "The true hazard ratio without switching is 0.56", fixed = TRUE)
  expect_match(s, "None of the 100 bootstrap replicates failed", fixed = TRUE)

  v <- run_preset("vig_rpsftm", "rpsftm")
  s2 <- narrative("rpsftm", v$run$fit, NULL, NULL, NULL, v$args)
  expect_match(s2, "ITT p-value preserved", fixed = TRUE)
  expect_match(s2, "not bootstrapped", fixed = TRUE)
  es <- v$run$fit$event_summary; ctl <- es[es$treated == 0, ]
  expect_match(s2, sprintf("Re-censoring turned %d of %d control events into censored observations",
                           as.integer(ctl$event_n - ctl$event_out_n), as.integer(ctl$event_n)), fixed = TRUE)
})

test_that("two-way switching is described for both arms", {
  v <- run_preset("vig_tsesimp", "tsesimp", list(n_boot = 100))
  s <- narrative("tsesimp", v$run$fit, NULL, NULL, NULL, v$args)
  expect_match(s, "In the experimental arm, 25 of 100 switched", fixed = TRUE)
})

test_that("traffic lights flag what needs a look", {
  st <- function(key, method, ov = list(), stats = list()) {
    o <- run_preset(key, method, ov)
    status_rows(method, o$run$fit, o$args, stats, o$run$seconds)
  }
  r1 <- st("immdef", "rpsftm", list(n_boot = 100))
  expect_identical(r1$Status[r1$Item == "Root of Z(psi)"], "ok")
  expect_identical(r1$Status[r1$Item == "Failed bootstrap replicates"], "ok")
  r2 <- st("vig_tsegest", "tsegest")
  expect_identical(r2$Status[r2$Item == "Root of Z(psi)"], "check")       # root finding, no grid
  expect_identical(r2$Status[r2$Item == "Bootstrap"], "check")
  r3 <- st("sim_panel", "ipcw", list(n_boot = 100))
  expect_true("Weights (control arm)" %in% r3$Item)
  r4 <- st("sim_subject", "tsesimp", list(n_boot = 100), stats = list(n_non = 3, n_sw = 86))
  expect_identical(r4$Status[r4$Item == "Progressed control patients who did not switch"], "problem")
  expect_true(all(r4$Status %in% names(STATUS_BADGE)))
})

test_that("the before/after plot builds for one analysis and marks the truth", {
  out <- run_preset("sim_subject", "rpsftm", list(n_boot = 100, seed = 2))
  itt <- itt_reference("rpsftm", out$prep$data, out$prep$map)
  rows <- result_rows("rpsftm", out$run$fit, NULL, itt)
  expect_equal(nrow(rows), 2)
  expect_match(rows$label[1], "ITT, unadjusted", fixed = TRUE)
  g <- estimate_plot(rows, out$ex$truth)
  expect_s3_class(g, "ggplot")
  expect_silent(b <- ggplot2::ggplot_build(g))
  expect_true(any(vapply(b$data, function(d) "xintercept" %in% names(d) && any(abs(d$xintercept - log10(out$ex$truth)) < 1e-9), TRUE)))
})

test_that("the Estimates tab shows the story, the plot and the badges", {
  ex <- load_example("immdef")
  ds <- reactiveVal(c(ex, list(key = "immdef", name = "immdef")))
  testServer(analysisServer, args = list(ds = ds), {
    session$setInputs(method = "rpsftm", map_id = "id", map_time = "progyrs", map_event = "prog",
                      map_treat = "imm", map_rx = "rx", map_censor_time = "censyrs", experimental = "1",
                      opt_boot = TRUE, opt_n_boot = 100, opt_seed = 3, also_norecensor = TRUE)
    session$setInputs(run = 1)
    expect_match(output$story$html, "Adjusting for switching with RPSFTM moved the hazard ratio", fixed = TRUE)
    expect_match(output$status$html, "badge bg-success", fixed = TRUE)
    expect_true(nchar(output$est_plot$src) > 1000)
  })
})

test_that("the KM overlay shows observed and adjusted curves where the method adjusts", {
  ov <- function(key, method, ov = list(boot = FALSE)) {
    o <- run_preset(key, method, ov)
    km_overlay_data(method, o$run$fit, o$prep$data, o$prep$map)
  }
  a <- ov("immdef", "rpsftm")
  expect_setequal(unique(paste(a$arm, a$version)),
                  c("Control Observed", "Control Adjusted (counterfactual)", "Experimental Observed"))
  b <- ov("sim_panel", "ipcw")
  expect_true("Adjusted (weighted)" %in% b$version[b$arm == "Control"])
  c2 <- ov("shilong", "tsesimp")
  expect_true(all(c("Control", "Experimental") %in% c2$arm[c2$version != "Observed"]))   # two-way: both arms adjusted
  expect_null(ov("sim_panel", "msm"))
  expect_silent(ggplot2::ggplot_build(km_overlay_plot(a)))
  expect_true(all(a$surv >= 0 & a$surv <= 1))
})

# The numbers in the exercise answers must stay true for the installed
# trtswitch; so must the validation checks.

answer <- function(id) EXERCISES[[match(id, vapply(EXERCISES, `[[`, "", "id"))]]$answer

test_that("every exercise opens something that exists", {
  for (e in EXERCISES) {
    o <- e$open
    if (!is.null(o$example)) {
      expect_true(o$example %in% names(EXAMPLES), info = e$id)
      expect_false(is.null(EXAMPLES[[o$example]]$presets[[o$method]]), info = e$id)
    } else expect_true(!is.null(o$tab) || !is.null(o$source), info = e$id)
  }
  expect_true(all(vapply(TOUR_STEPS, function(s) s$tab %in% c("intro", "data", "analysis", "compare", "simlab", "planner", "learn", "validation"), TRUE)))
})

test_that("exercise answers: ITT, the interval, re-censoring", {
  p <- run_preset("sim_subject", "rpsftm", list(boot = FALSE))
  es <- p$run$fit$event_summary
  expect_match(answer("itt"), sprintf("%d of the %d control patients", as.integer(es$switch_n[es$treated == 0]), as.integer(es$n[es$treated == 0])), fixed = TRUE)
  expect_match(answer("itt"), sprintf("ITT (%s)", fmt(itt_reference("rpsftm", p$prep$data, p$prep$map)$hr)), fixed = TRUE)
  expect_match(answer("itt"), sprintf("%s, close to the true %s", fmt(p$run$fit$hr), fmt(p$ex$truth)), fixed = TRUE)

  a <- run_preset("immdef", "rpsftm", list(boot = FALSE))$run$fit
  b <- run_preset("immdef", "rpsftm", list(n_boot = 1000, seed = 314159))$run$fit
  expect_match(answer("interval"), sprintf("stays %s", fmt(a$hr)), fixed = TRUE)
  expect_match(answer("interval"), sprintf("%s to %s; the bootstrap gives %s to %s", fmt(a$hr_CI[1]), fmt(a$hr_CI[2]), fmt(b$hr_CI[1]), fmt(b$hr_CI[2])), fixed = TRUE)

  c0 <- run_preset("immdef", "rpsftm", list(boot = FALSE, recensor = FALSE))$run$fit
  ec <- a$event_summary[a$event_summary$treated == 0, ]
  expect_match(answer("recensor"), sprintf("%d of the %d control events", as.integer(ec$event_n - ec$event_out_n), as.integer(ec$event_n)), fixed = TRUE)
  expect_match(answer("recensor"), sprintf("%s with re-censoring and %s without", fmt(a$hr), fmt(c0$hr)), fixed = TRUE)
})

test_that("exercise answers: two-stage, IPE, weights, ADaM", {
  t <- run_preset("sim_subject", "tsesimp", list(boot = FALSE))
  st <- check_inputs(t$prep$data, "tsesimp", t$prep$map)$stats
  expect_match(answer("twostage"), sprintf("the %d progressed control patients who switched with the %d who did not", st$n_sw, st$n_non), fixed = TRUE)
  expect_match(answer("twostage"), sprintf("a median of %d days after progression (at most %d)", as.integer(st$gap[["median"]]), as.integer(st$gap[["max"]])), fixed = TRUE)
  s <- run_preset("shilong", "tsesimp", list(boot = FALSE))
  expect_match(answer("twostage"), sprintf("only %d progressed patients", check_inputs(s$prep$data, "tsesimp", s$prep$map)$stats$n_non), fixed = TRUE)

  cv <- ipe_convergence(run_preset("vig_ipe_shilong", "ipe")$run$fit)
  expect_match(answer("ipe"), sprintf("psi is %s but the refit gives %s", fmt(cv$psi, 4), fmt(cv$refit, 4)), fixed = TRUE)

  w <- run_preset("sim_panel", "ipcw", list(boot = FALSE))
  sw <- run_sensitivity("ipcw", w$prep$data, w$args)$rows
  hr <- function(l) fmt(sw$hr[sw$label == l])
  expect_match(answer("weights"), sprintf("As run %s; unstabilized weights %s; a Cox switching model %s; weights truncated at the 99th percentile %s, and at the 95th %s",
                                          hr("Analysis as run"), hr("Unstabilized weights"), hr("Switching model: Cox"),
                                          hr("Weights truncated at the 99th percentile"), hr("Weights truncated at the 95th percentile")), fixed = TRUE)
  expect_match(answer("weights"), sprintf("up to %.1f", max(w$run$fit$weight_summary$Max)), fixed = TRUE)

  sc <- screen_data(load_example("adam")$data)
  expect_match(sc$answers$q1$text, "121 of 205", fixed = TRUE)
  expect_match(answer("adam"), "121 of 205 patients on Active and 151 of 207 on Placebo", fixed = TRUE)
  expect_match(answer("compare"), sprintf("between about %s and %s", fmt(min(VALIDATION_FOREST$hr)), fmt(max(VALIDATION_FOREST$hr))), fixed = TRUE)
})

test_that("the learn tab opens exercises and runs the tour", {
  testServer(learnServer, {
    session$flushReact()                       # the buttons exist (and are 0) before they are pressed
    session$setInputs(open_weights = 1)
    r <- session$returned$request()
    expect_identical(r$example, "sim_panel"); expect_identical(r$method, "ipcw")
    expect_false(r$settings$options$boot)
    session$setInputs(tour = 1)
    expect_identical(session$returned$request()$tab, "intro")
    session$setInputs(tour_next = 1)
    expect_identical(session$returned$request()$tab, "data")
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

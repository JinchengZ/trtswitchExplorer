# Background runs with mirai daemons: the same result as in-process, and a
# cancel that frees the daemon even inside trtswitch's compiled bootstrap.
# Skipped where mirai is not installed and under R CMD check (they start R
# processes and take about a minute).

skip_if_not_installed("mirai")
skip_if_not_installed("promises")
skip_if(nzchar(Sys.getenv("_R_CHECK_PACKAGE_NAME_")), "starts R processes; run from the source folder")

r_files <- list.files(file.path(app_dir, "R"), pattern = "[.]R$", full.names = TRUE)

# the pid file of the job a runner is running
st_pidfile <- function(rn) environment(rn$cancel)$st$current$pidfile

wait_for <- function(session, cond, timeout = 120) {
  t0 <- Sys.time()
  while (!isTRUE(cond()) && as.numeric(difftime(Sys.time(), t0, units = "secs")) < timeout) {
    later::run_now(0.1)
    session$flushReact()
  }
  ok <- isTRUE(cond())
  # let the ExtendedTask finish its own bookkeeping before the session ends
  t1 <- Sys.time()
  while (ok && as.numeric(difftime(Sys.time(), t1, units = "secs")) < 0.5) { later::run_now(0.05); session$flushReact() }
  ok
}

test_that("a job runs in a daemon and returns what the in-process run returns", {
  old <- options(trtswitch_app.async = TRUE); on.exit({ async_stop(); options(old) }, add = TRUE)
  expect_true(async_start(files = r_files, n = 1L))
  p <- run_preset("sim_subject", "rpsftm", list(n_boot = 100, seed = 3))
  m <- mirai::mirai(.expr = JOB_EXPR, fn = "job_analysis", args = list(method = "rpsftm", data = p$prep$data, args = p$args),
                    pidfile = tempfile(), files = APP_ASYNC$files, pkg = NULL)
  v <- m[]
  expect_false(mirai::is_error_value(v))
  expect_equal(v$main$fit$hr_CI, p$run$fit$hr_CI, tolerance = 1e-12)

  # through the runner the Analysis tab uses (ExtendedTask)
  srv <- function(id) moduleServer(id, function(input, output, session) {
    rn <- job_runner("test")
    out <- reactiveVal(NULL)
    observeEvent(input$go, rn$invoke("job_analysis", list(method = "rpsftm", data = p$prep$data, args = p$args),
                                     function(v) out(v)))
    list(out = out, rn = rn)
  })
  testServer(srv, {
    expect_true(session$returned$rn$async)
    session$setInputs(go = 1)
    expect_true(wait_for(session, function() !is.null(session$returned$out())))
    expect_equal(session$returned$out()$main$fit$hr, p$run$fit$hr, tolerance = 1e-12)
  })
})

test_that("cancel ends a busy daemon, and the next job runs at once", {
  old <- options(trtswitch_app.async = TRUE); on.exit({ async_stop(); options(old) }, add = TRUE)
  expect_true(async_start(files = r_files, n = 1L))
  long <- run_preset("sim_panel", "tsegest", list(boot = FALSE))
  long_args <- modifyList(long$args, list(boot = TRUE, n_boot = 1000L, seed = 1L))
  quick <- run_preset("immdef", "rpsftm", list(boot = FALSE))
  srv <- function(id) moduleServer(id, function(input, output, session) {
    rn <- job_runner("test")
    out <- reactiveVal(list())
    observeEvent(input$go_long, rn$invoke("job_analysis", list(method = "tsegest", data = long$prep$data, args = long_args),
                                          function(v) out(c(out(), list(long = v)))))
    observeEvent(input$go_quick, rn$invoke("job_analysis", list(method = "rpsftm", data = quick$prep$data, args = quick$args),
                                           function(v) out(c(out(), list(quick = v)))))
    list(out = out, rn = rn)
  })
  testServer(srv, {
    rn <- session$returned$rn
    session$setInputs(go_long = 1)
    # wait until the bootstrap runs on the daemon (its pid file appears)
    expect_true(wait_for(session, function() !is.null(st_pidfile(rn)) && file.exists(st_pidfile(rn)), timeout = 60))
    wait_for(session, function() FALSE, timeout = 1)
    expect_true(rn$running())
    expect_true(rn$cancel())
    expect_match(rn$note(), "Cancelled", fixed = TRUE)
    t0 <- Sys.time()
    session$setInputs(go_quick = 1)
    expect_true(wait_for(session, function() !is.null(session$returned$out()$quick), timeout = 60))
    expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 20)   # not the ~30 s the bootstrap needs
    expect_null(session$returned$out()$long)                   # the cancelled job reports nothing
    expect_equal(session$returned$out()$quick$main$fit$hr, quick$run$fit$hr, tolerance = 1e-12)
  })
})

# Drive the analysis module the way a user would: set the inputs, press Run.

test_that("analysis module runs a preset end to end", {
  ex <- load_example("immdef")
  ds <- reactiveVal(c(ex, list(key = "immdef", name = "immdef")))
  testServer(analysisServer, args = list(ds = ds), {
    session$setInputs(method = "rpsftm", map_id = "id", map_time = "progyrs", map_event = "prog",
                      map_treat = "imm", map_rx = "rx", map_censor_time = "censyrs",
                      map_stratum = NULL, map_base_cov = NULL, experimental = "1",
                      opt_boot = TRUE, opt_n_boot = 200, opt_seed = 11, also_norecensor = TRUE)
    session$setInputs(run = 1)
    r <- session$returned()
    expect_null(r$error)
    expect_s3_class(r$fit, "rpsftm")
    expect_s3_class(r$fit0, "rpsftm")
    expect_false(isTRUE(r$fit0$settings$recensor))
    expect_true(any(grepl("fit0 <- rpsftm", r$script, fixed = TRUE)))
    expect_equal(r$itt$hr, exp(coef(survival::coxph(survival::Surv(progyrs, prog) ~ imm, data = ex$data))[[1]]))
    expect_match(output$code, "seed = 11", fixed = TRUE)
    expect_match(output$summary, "Rank Preserving Structural Failure Time Model")
  })
})

test_that("analysis module stops with a message when a required variable is missing", {
  ex <- load_example("immdef")
  ds <- reactiveVal(c(ex, list(key = "immdef", name = "immdef")))
  testServer(analysisServer, args = list(ds = ds), {
    session$setInputs(method = "rpsftm", map_id = "id", map_time = "progyrs", map_event = "prog",
                      map_treat = "imm", map_rx = "", map_censor_time = "censyrs", experimental = "1")
    session$setInputs(run = 1)
    r <- session$returned()
    expect_null(r$fit)
    expect_true(length(r$checks$errors) > 0)
  })
})

test_that("a method without a preset for the current data offers one-click examples", {
  ex <- load_example("immdef")
  ds <- reactiveVal(c(ex, list(key = "immdef", name = "immdef")))
  req_rv <- reactiveVal(NULL)
  testServer(analysisServer, args = list(ds = ds, request = req_rv), {
    session$setInputs(method = "ipcw")
    card <- output$method_card$html
    for (k in c("sim_panel", "vig_ipcw", "vig_ipcw_shilong")) expect_match(card, paste0("load_", k), fixed = TRUE)
    expect_false(grepl("load_vig_msm", card, fixed = TRUE))
    session$setInputs(load_sim_panel = 1)
    expect_identical(req_rv()$example, "sim_panel")
    expect_identical(req_rv()$method, "ipcw")
  })
})

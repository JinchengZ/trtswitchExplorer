# The new tabs and their wiring, driven as a user would.

test_that("Start here sends the right requests", {
  testServer(introServer, {
    session$setInputs(try = 1)
    r <- session$returned()
    expect_identical(r[c("example", "method", "autorun", "go")],
                     list(example = "sim_subject", method = "rpsftm", autorun = TRUE, go = "analysis"))
    session$setInputs(own = 1)
    expect_identical(session$returned()$source, "upload")
    session$setInputs(method = "ipcw", method_go = 1)
    expect_identical(session$returned()[c("example", "method")], list(example = "sim_panel", method = "ipcw"))
    expect_match(output$needs$html, "one row per interval", fixed = TRUE)
    session$setInputs(compare = 1)
    expect_identical(session$returned()$tab, "compare")
  })
  expect_identical(first_example_for("rpsftm"), "immdef")
  expect_identical(first_example_for("tsesimp"), "sim_subject")
})

test_that("the app server forwards requests from Start here and from a link", {
  testServer(app_server, {
    session$setInputs(`intro-try` = 1)
    expect_identical(load_request()$example, "sim_subject")
    expect_true(isTRUE(load_request()$autorun))
    session$setInputs(`intro-own` = 1)
    expect_identical(load_request()$source, "upload")
  })
})

test_that("the Data tab builds ADaM data, applies data steps, and screens them", {
  rq <- reactiveVal(NULL)
  testServer(dataServer, args = list(request = rq), {
    session$setInputs(source = "adam", adam_src = "bundled", adam_nodup = TRUE, adam_build = 1)
    d <- session$returned()
    expect_identical(d$key, "adam")                          # the bundled default: presets apply
    expect_equal(nrow(d$data), nrow(load_example("adam")$data))
    expect_identical(d$screen$format, "counting")
    expect_match(output$screen$html, "What these data support|Counting process", perl = TRUE)

    # one row per patient, with ECOG and LDH at progression
    session$setInputs(cl_id = "SUBJID", cl_tstart = "tstart", cl_tstop = "tstop", cl_pdtime = "pd_time",
                      cl_atpd = c("ECOG101", "LDH"), cl_go = 1)
    d2 <- session$returned()
    expect_identical(d2$steps, "one row per patient")
    expect_null(d2$key)                                      # reshaped: no presets
    expect_equal(nrow(d2$data), length(unique(d$data$SUBJID)))
    expect_identical(d2$screen$format, "subject")
    expect_match(d2$code, "pre <- data[is.na(", fixed = TRUE)

    # then rx, from the switch time
    session$setInputs(rx_time = "time", rx_treat = "TRT01P", rx_exp = "Active", rx_sw = "swtrt",
                      rx_swt = "swtrt_time", rx_name = "rx", rx_go = 1)
    d3 <- session$returned()
    expect_identical(d3$steps, c("one row per patient", "rx from the switch time"))
    expect_true(all(d3$data$rx >= 0 & d3$data$rx <= 1))
    expect_identical(d3$screen$feasibility$status[d3$screen$feasibility$method == "rpsftm"], "ready")
    # the data code rebuilds the same data
    env <- new.env(parent = globalenv())
    eval(parse(text = d3$code), envir = env)
    expect_equal(env$data$rx, d3$data$rx)

    session$setInputs(undo = 1)
    expect_null(session$returned()$steps)
    session$setInputs(go_ipcw = 1)
    expect_identical(rq()$method, "ipcw")
    expect_identical(rq()$go, "analysis")
  })
})

test_that("a requested example runs by itself once it is loaded", {
  ex <- load_example("immdef")
  ds <- reactiveVal(c(ex, list(key = "immdef", name = "immdef")))
  rq <- reactiveVal(NULL)
  testServer(analysisServer, args = list(ds = ds, request = rq), {
    rq(list(example = "vig_rpsftm", method = "rpsftm", autorun = TRUE, nonce = 1))
    session$flushReact()
    expect_null(res())                                      # waits for the example
    ds(c(load_example("vig_rpsftm"), list(key = "vig_rpsftm", name = "vig_rpsftm")))
    session$flushReact()
    r <- res()
    expect_s3_class(r$fit, "rpsftm")
    expect_equal(r$fit$hr, run_preset("vig_rpsftm", "rpsftm")$run$fit$hr, tolerance = 1e-10)
    # already loaded: runs at once
    res(NULL)
    rq(list(example = "vig_rpsftm", method = "rpsftm", autorun = TRUE, nonce = 2))
    session$flushReact()
    expect_s3_class(res()$fit, "rpsftm")
  })
})

test_that("checks update while mapping, settings load, and sensitivity runs from the module", {
  ex <- load_example("immdef")
  ds <- reactiveVal(c(ex, list(key = "immdef", name = "immdef", screen = screen_data(ex$data, "immdef"))))
  rq <- reactiveVal(NULL)
  testServer(analysisServer, args = list(ds = ds, request = rq), {
    session$setInputs(method = "rpsftm", map_id = "id", map_time = "progyrs", map_event = "prog",
                      map_treat = "imm", map_rx = "", map_censor_time = "censyrs", experimental = "1")
    session$elapse(700)
    expect_match(output$live_checks$html, "Before you can run", fixed = TRUE)
    session$setInputs(map_rx = "rx")
    session$elapse(700)
    expect_match(output$live_checks$html, "Ready to run", fixed = TRUE)

    # settings file for an example: the request carries them, the preset becomes the settings
    s <- settings_list(ds(), "ipe", EXAMPLES$immdef$presets$ipe$map, modifyList(option_defaults("ipe"), list(aft_dist = "lognormal")),
                       "1", TRUE)
    f <- tempfile(fileext = ".json"); writeLines(settings_json(s), f)
    session$setInputs(load_settings = list(datapath = f, name = "s.json"))
    expect_identical(rq()$settings$options$aft_dist, "lognormal")
    session$setInputs(method = "ipe")
    expect_identical(preset_info()$source, "settings")
    expect_identical(preset()$options$aft_dist, "lognormal")
    expect_match(output$method_card$html, "settings file", fixed = TRUE)

    # run, then the sensitivity analyses
    session$setInputs(method = "rpsftm", map_rx = "rx", opt_boot = FALSE, also_norecensor = FALSE, run = 1)
    expect_s3_class(res()$fit, "rpsftm")
    session$setInputs(sens_boot = FALSE, sens_run = 1)
    expect_identical(sens()$rows$label[1], "Analysis as run")
    expect_match(output$sens_table, "Analysis as run", fixed = TRUE)
    expect_match(output$share_ui$html, "example=immdef", fixed = TRUE)
  })
})

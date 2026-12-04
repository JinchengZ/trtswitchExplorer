test_that("screening detects the format and uses the presets of an example", {
  sc <- screen_data(load_example("immdef")$data, "immdef")
  expect_identical(sc$format, "subject")
  f <- sc$feasibility
  expect_identical(f$status[f$method == "rpsftm"], "ready")
  expect_identical(f$status[f$method == "ipcw"], "no")            # needs counting-process data
  expect_identical(sc$answers$q3$status, "no")
  expect_match(sc$answers$q1$text, "imm = 0", fixed = TRUE)

  sp <- screen_data(load_example("sim_panel")$data, "sim_panel")
  expect_identical(sp$format, "counting")
  expect_true("cattdc" %in% sp$time_varying)
  expect_identical(sp$answers$q3$status, "yes")
  expect_identical(sp$feasibility$status[sp$feasibility$method == "rpsftm"], "no")  # reshape first
  expect_identical(sp$feasibility$status[sp$feasibility$method == "ipcw"], "ready")
})

test_that("without presets, the screening guesses from the column names and says what is missing", {
  d <- load_example("adam")$data
  sc <- screen_data(d)                            # as if uploaded: no example key
  expect_identical(sc$format, "counting")
  expect_identical(sc$guess$id, "SUBJID")
  expect_identical(sc$guess$treat, "TRT01P")
  expect_true(all(c("ECOG101", "LDH") %in% sc$time_varying))
  f <- sc$feasibility
  expect_identical(f$status[f$method == "ipcw"], "work")       # confounders to choose
  expect_match(f$reason[f$method == "ipcw"], "ECOG101", fixed = TRUE)
  expect_identical(f$status[f$method == "tsesimp"], "no")
  expect_match(sc$answers$q1$text, "TRT01P = Active: 121 of 205", fixed = TRUE)
  expect_match(sc$answers$q1$text, "TRT01P = Placebo: 151 of 207", fixed = TRUE)
  expect_identical(sc$answers$q2$status, "yes")

  im <- load_example("immdef")$data
  s2 <- screen_data(im[, setdiff(names(im), "censyrs")])
  expect_identical(s2$feasibility$status[s2$feasibility$method == "rpsftm"], "work")
  expect_match(s2$feasibility$reason[s2$feasibility$method == "rpsftm"], "censoring time", fixed = TRUE)

  ch <- method_choices_for(f)
  expect_identical(unname(ch), names(METHODS))
  expect_true(any(grepl("reshape data first", names(ch), fixed = TRUE)))
  html <- as.character(screening_ui(sc, NS("x")))
  expect_match(html, "x-go_ipcw", fixed = TRUE)
  expect_false(grepl("x-go_tsesimp", html, fixed = TRUE))       # no button for "reshape first"
})

test_that("the data steps reproduce the definitions used in the vignettes and examples", {
  im <- as.data.frame(trtswitch::immdef)
  r <- helper_rx(im, time = "progyrs", treat = "imm", experimental = "1", swtrt = "xo", swtrt_time = "xoyrs")
  expect_equal(r$data$rx, 1 - im$xoyrs / im$progyrs)
  env <- new.env(); env$data <- im
  eval(parse(text = r$code), envir = env)
  expect_identical(env$data$rx, r$data$rx)                        # the code does the same

  v <- load_example("vig_ipe_shilong")$data
  r2 <- helper_rx(v[, setdiff(names(v), "rx")], time = "ady", treat = "bras.f", experimental = "MTA",
                  swtrt = "co", swtrt_time = "dco")
  expect_equal(r2$data$rx, v$rx)                                  # two-way switching, as in the ipe vignette

  a <- as.data.frame(trtswitch::adsl)
  c1 <- helper_censor(a, randdt = "RANDDT", dcut = "DCUTDT", dcut_is_column = TRUE)
  pt <- load_example("adam")$data
  pt1 <- pt[!duplicated(pt$SUBJID), ]
  expect_equal(c1$data$censor_time[match(pt1$SUBJID, a$SUBJID)], pt1$censor_time)
  cut <- format(as.Date(a$DCUTDT[1]))
  c2 <- helper_censor(a, randdt = "RANDDT", dcut = cut, unit = "months")
  expect_equal(c2$data$censor_time, (as.numeric(as.Date(cut) - as.Date(a$RANDDT)) + 1) / 30.4375)
  expect_error(helper_censor(data.frame(r = 1:3), randdt = "r", dcut = "2020-01-01"), "not a date")

  sh <- as.data.frame(trtswitch::shilong)
  s1 <- helper_sb_at_switch(sh, pd = "pd", pd_time = "dpd", swtrt = "co", swtrt_time = "dco")
  s2 <- helper_collapse(s1$data, id = "id", tstart = "tstart", tstop = "tstop", at_pd = c("ps", "ttc", "tran"), pd_time = "dpd")
  ref <- load_example("shilong")$data
  s2d <- s2$data[match(ref$id, s2$data$id), ]
  for (v in c("tstop", "event", "pd", "dpd", "co", "dco", "ps", "ttc", "tran"))
    expect_equal(as.numeric(s2d[[v]]), as.numeric(ref[[v]]), info = v)
  expect_equal(s2d$time, s2d$tstop)

  p1 <- helper_preptdc(as.data.frame(trtswitch::adsl), as.data.frame(trtswitch::adtdc))
  expect_equal(p1$data, load_example("adam")$data, ignore_attr = TRUE)
  expect_match(p1$code[3], "preptdc(adsl, adtdc)", fixed = TRUE)
  # dates as text, as read from a csv: converted, with the same result
  a2 <- as.data.frame(trtswitch::adsl); t2 <- as.data.frame(trtswitch::adtdc)
  for (v in c("RANDDT", "TRTSDT", "PDDT", "XODT", "OSDT", "DCUTDT")) a2[[v]] <- format(as.Date(a2[[v]]))
  t2$ADT <- format(as.Date(t2$ADT))
  p2 <- helper_preptdc(a2, t2)
  expect_true(any(grepl("as.Date", p2$code, fixed = TRUE)))
  expect_equal(p2$data$tstop, p1$data$tstop)
  expect_equal(p2$data$censor_time, p1$data$censor_time)
  # some text, some date-times (as Excel can give): converted too
  a3 <- as.data.frame(trtswitch::adsl); a3$RANDDT <- format(as.Date(a3$RANDDT))
  p3 <- helper_preptdc(a3, as.data.frame(trtswitch::adtdc))
  expect_equal(p3$data$tstop, p1$data$tstop)
})

test_that("switchers without progression are flagged before a two-stage run", {
  d <- load_example("adam")$data
  d$treat01 <- as.integer(d$TRT01P == "Active")
  map <- EXAMPLES$adam$presets$tsegest$map
  map$treat <- "treat01"
  ch <- check_inputs(d, "tsegest", map)
  expect_true(any(grepl("no progression recorded", ch$warnings, fixed = TRUE)))
  expect_gt(ch$stats$n_sw_nopd, 0)
})

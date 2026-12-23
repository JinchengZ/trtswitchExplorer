test_that("expert arguments are the trtswitch arguments the options do not cover", {
  xa <- expert_args("rpsftm")
  expect_true("tol" %in% names(xa))
  expect_false("treat_modifier" %in% names(xa))
  expect_false(any(names(xa) %in% c("data", METHODS$rpsftm$roles, names(method_options("rpsftm")))))
  vals <- list(xarg_tol = 1e-8)
  expect_identical(expert_values("rpsftm", function(id) vals[[id]]), list(tol = 1e-8))
  expect_length(expert_values("rpsftm", function(id) NULL), 0)
})

test_that("the simple view keeps the options that change the result most", {
  key <- vapply(method_options("rpsftm"), option_is_key, TRUE)
  expect_true(all(key[c("recensor", "boot", "n_boot", "psi_test")]))
  expect_false(any(key[c("low_psi", "hi_psi", "ties", "alpha")]))
})

test_that("history entries describe a run and estimate the next duration", {
  p <- run_preset("immdef", "rpsftm", list(n_boot = 200, seed = 3))
  r <- list(method = "rpsftm", fit = p$run$fit, args = p$args, seconds = 2, data_label = "immdef", data_name = "immdef",
            settings = settings_list(list(key = "immdef", name = "immdef"), "rpsftm", EXAMPLES$immdef$presets$rpsftm$map,
                                     option_defaults("rpsftm"), "1", TRUE))
  e <- history_entry(r, 1L)
  expect_match(e$changes, "n_boot = 200", fixed = TRUE)
  tab <- history_table(list(e))
  expect_identical(tab$`HR (95% CI)`, ci_text(p$run$fit$hr, p$run$fit$hr_CI[1], p$run$fit$hr_CI[2]))
  expect_match(history_eta(list(e), "rpsftm", "immdef", TRUE, 1000), "About 10 s", fixed = TRUE)
  expect_null(history_eta(list(e), "ipe", "immdef", TRUE, 1000))
})

test_that("templates and data dictionaries cover every method", {
  for (m in names(METHODS)) {
    t <- template_data(m)
    expect_true(all(intersect(setdiff(METHODS[[m]]$required, MULTI_ROLES), names(t)) == setdiff(METHODS[[m]]$required, MULTI_ROLES)), info = m)
    dct <- template_dictionary(m)
    expect_setequal(dct$argument, METHODS[[m]]$roles)
    expect_true(all(dct$required[dct$argument %in% METHODS[[m]]$required] == "yes"))
  }
})

test_that("app settings come from options or environment variables", {
  old <- options(trtswitch_app.allow_upload = NULL); on.exit(options(old))
  withr::with_envvar(c(TRTSWITCH_APP_ALLOW_UPLOAD = "false"), expect_false(allow_upload()))
  withr::with_envvar(c(TRTSWITCH_APP_COURSE_MODE = "1"), expect_true(course_mode()))
  options(trtswitch_app.allow_upload = FALSE)
  expect_false(allow_upload())
  html <- as.character(htmltools::renderTags(dataUI("data"))$html)
  expect_false(grepl('value="upload"', html, fixed = TRUE))
  expect_match(html, "bundled data only", fixed = TRUE)
  # the public version renders no upload field and does not invite uploads
  expect_false(grepl('id="data-file"', html, fixed = TRUE))
  expect_false(grepl('id="data-adsl_file"', html, fixed = TRUE))
  intro <- as.character(htmltools::renderTags(introUI("intro"))$html)
  expect_match(intro, "does not accept uploaded data", fixed = TRUE)
  expect_false(grepl("Upload one row per patient", intro, fixed = TRUE))
  expect_false(grepl("upload the same file first", as.character(htmltools::renderTags(analysisUI("analysis"))$html), fixed = TRUE))
  # and the local version keeps them
  options(trtswitch_app.allow_upload = TRUE)
  local_html <- as.character(htmltools::renderTags(dataUI("data"))$html)
  expect_match(local_html, 'id="data-file"', fixed = TRUE)
  # beside each upload field: where the data go, and the alternative of running the app locally
  expect_identical(lengths(regmatches(local_html, gregexpr("Posit Connect Cloud server", local_html, fixed = TRUE))), 2L)
  expect_match(local_html, "run the app locally", fixed = TRUE)
  expect_match(as.character(htmltools::renderTags(introUI("intro"))$html), "Upload one row per patient", fixed = TRUE)
})

test_that("Methods and references links the online version and the issues, and names the team as the JSS article does", {
  html <- as.character(htmltools::renderTags(methodsUI())$html)
  expect_match(html, FEEDBACK_URL, fixed = TRUE)
  expect_match(html, 'id="val-run"', fixed = TRUE)                 # the validation checks are here now
  expect_match(html, APP_URL, fixed = TRUE)
  expect_match(html, "Treatment Switch Software Subteam, co-led by Kaifeng Lu and Ray Lin", fixed = TRUE)
})

test_that("the report carries the diagnostics, a data checksum and the citation", {
  p <- run_preset("sim_subject", "rpsftm", list(n_boot = 100, seed = 7))
  r <- list(method = "rpsftm", fit = p$run$fit, args = p$args, data = p$prep$data, map = p$prep$map,
            itt = itt_reference("rpsftm", p$prep$data, p$prep$map), truth = p$ex$truth, script = p$script,
            checks = check_inputs(p$prep$data, "rpsftm", p$prep$map), seconds = 1, data_label = "x",
            ph = ph_check("rpsftm", p$run$fit))
  html <- report_html(r)
  expect_match(html, "Bootstrap distribution of the hazard ratio", fixed = TRUE)
  expect_match(html, "Proportional hazards of the adjusted analysis", fixed = TRUE)
  expect_match(html, sprintf("MD5 checksum %s", data_fingerprint(p$prep$data)), fixed = TRUE)
  expect_match(html, "How to cite", fixed = TRUE)
  expect_match(html, "data:image/svg+xml", fixed = TRUE)           # the trtswitch logo
  expect_identical(data_fingerprint(p$prep$data), data_fingerprint(p$prep$data))
})

test_that("comparing on the user's data uses presets, or the mapping of the Analysis tab", {
  d <- c(load_example("immdef"), list(key = NULL, name = "my.csv", label = "my.csv"))
  d$screen <- screen_data(d$data)
  sp0 <- compare_specs(d, NULL)
  expect_length(sp0$specs, 0)                                       # nothing mapped yet
  shared <- list(data_name = "my.csv", map = EXAMPLES$immdef$presets$rpsftm$map, experimental = "1")
  sp <- compare_specs(d, shared)
  expect_setequal(names(sp$specs), c("rpsftm", "ipe"))
  expect_true(all(c("ipcw", "msm", "tsegest") %in% names(sp$skipped)))
  cmp <- run_compare_data(d$data, d$code, "my.csv", sp$specs, boot = FALSE)
  expect_equal(cmp$rows$hr[cmp$rows$method == "rpsftm"], run_preset("immdef", "rpsftm", list(boot = FALSE))$run$fit$hr, tolerance = 1e-10)
  env <- new.env(parent = globalenv())
  eval(parse(text = paste(cmp$script, collapse = "\n")), envir = env)
  expect_equal(env$results$hr, cmp$rows$hr, tolerance = 1e-10)
})

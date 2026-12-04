# Each vignette example in the app must reproduce the fit of the installed
# vignette, run from the vignette's own code (doc/<method>.R).

vig_cache <- new.env()
vignette_fits <- function(v) {
  if (is.null(vig_cache[[v]])) {
    env <- new.env(parent = globalenv())
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    suppressMessages(suppressWarnings(
      sys.source(file.path(system.file("doc", package = "trtswitch"), paste0(v, ".R")), envir = env)))
    vig_cache[[v]] <- env
  }
  vig_cache[[v]]
}

test_that("every vignette listed in the app is installed", {
  for (v in names(VIGNETTES))
    expect_true(file.exists(file.path(system.file("doc", package = "trtswitch"), paste0(v, ".html"))))
  expect_setequal(unique(vapply(Filter(function(e) !is.null(e$vignette), EXAMPLES), `[[`, "", "vignette")),
                  names(VIGNETTES))
})

for (key in names(Filter(function(e) !is.null(e$vignette), EXAMPLES))) local({
  k <- key
  ex <- EXAMPLES[[k]]
  method <- names(ex$presets)[1]
  test_that(sprintf("%s reproduces %s of the %s vignette", k, ex$fit, ex$vignette), {
    ref <- vignette_fits(ex$vignette)[[ex$fit]]
    app <- run_preset(k, method)$run$fit
    expect_equal(app$hr, ref$hr, tolerance = 1e-8)
    expect_equal(unname(app$hr_CI), unname(ref$hr_CI), tolerance = 1e-8)
    expect_equal(app$pvalue, ref$pvalue, tolerance = 1e-8)
    if (!is.null(ref$psi)) expect_equal(app$psi, ref$psi, tolerance = 1e-8)
    expect_identical(app$hr_CI_type, ref$hr_CI_type)
  })
})

test_that("the run buttons request the example and its method", {
  testServer(vignetteServer, {
    session$setInputs(which = "ipcw")
    session$setInputs(run_vig_ipcw_shilong = 1)
    r <- session$returned()
    expect_identical(r$example, "vig_ipcw_shilong")
    expect_identical(r$method, "ipcw")
    expect_match(output$frame$html, "trtswitch-doc/ipcw.html", fixed = TRUE)
  })
})

test_that("the example list groups the vignette examples", {
  ch <- example_choices()
  expect_named(ch, c("Examples", "Examples from the trtswitch vignettes"))
  expect_true("vig_tsesimp" %in% ch[[2]])
  expect_false("vig_tsesimp" %in% ch[[1]])
})

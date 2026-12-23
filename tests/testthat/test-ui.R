test_that("the full UI builds and renders to HTML", {
  rt <- htmltools::renderTags(app_ui())
  html <- rt$html
  for (tab in c("Start here", "1. Data", "2. Analysis", "3. Compare", "Learn", "Simulation lab", "Vignettes", "Methods and references",
                "Methods at a glance", "Compare results", "Diagnostics", "Report and code", "Methods and results text",
                "How the numbers are checked", "Feedback", "Run analysis",
                "trtswitch explorer", "Try it in one click", "Build from ADaM", "Prepare the data", "Sensitivity",
                "Save settings"))
    expect_match(html, tab, fixed = TRUE)
  # one place for each function: seven pages, five items on the navbar
  nav <- unique(regmatches(html, gregexpr('data-value="[a-z]+"', html))[[1]])
  expect_identical(sub('data-value="([a-z]+)"', "\\1", nav), c("intro", "data", "analysis", "compare", "simlab", "vignettes", "methods"))
  for (gone in c("SAP planner", "Exercises", "four groups of questions")) expect_false(grepl(gone, html, fixed = TRUE), info = gone)
  # long lines in summary(fit) and the script wrap instead of scrolling sideways
  expect_match(paste(rt$head, html), "white-space: pre-wrap", fixed = TRUE)
})

test_that("data module loads every example", {
  for (k in names(EXAMPLES)) {
    testServer(dataServer, {
      session$setInputs(source = "example", example = k)
      d <- session$returned()
      expect_gt(nrow(d$data), 0)
      expect_identical(d$key, k)
    })
  }
})

# every preset, through the module, with a small bootstrap
for (k in names(EXAMPLES)) for (m in names(EXAMPLES[[k]]$presets)) local({
  key <- k; meth <- m
  test_that(sprintf("module runs preset %s / %s", key, meth), {
    ex <- load_example(key)
    pr <- EXAMPLES[[key]]$presets[[meth]]
    ds <- reactiveVal(c(ex, list(key = key, name = key)))
    testServer(analysisServer, args = list(ds = ds), {
      inputs <- list(method = meth, experimental = pr$experimental, also_norecensor = TRUE)
      for (r in METHODS[[meth]]$roles) inputs[[paste0("map_", r)]] <- pr$map[[r]] %||% ""
      opts <- modifyList(option_defaults(meth), modifyList(pr$options, list(n_boot = 100, seed = 5)))
      for (o in names(opts)) inputs[[paste0("opt_", o)]] <- opts[[o]]
      do.call(session$setInputs, inputs)
      session$setInputs(run = 1)
      r <- session$returned()
      expect_null(r$error)
      expect_length(r$checks$errors, 0)
      expect_true(is.finite(r$fit$hr))
      # vignette examples keep the vignettes' own boot = FALSE
      if (!identical(pr$options$boot, FALSE)) expect_identical(r$fit$hr_CI_type, "bootstrap")
      expect_true(nchar(output$summary) > 100)
      # the methods and results text, written from this run
      expect_match(output$writeup_ui$html, sprintf("After adjustment with %s, the hazard ratio was %s", WRITEUP_ABBR[[meth]],
                                                   wu_ci(r$fit$hr, r$fit$hr_CI[1], r$fit$hr_CI[2])), fixed = TRUE)
    })
  })
})

# The app in a real browser (Chrome, or Edge on Windows): the one-click
# example, the methods and results text, Methods at a glance, the validation
# page, and the public version without uploads. Skipped on CRAN, under R CMD
# check, and where no browser is found.

skip_on_cran()
skip_if(nzchar(Sys.getenv("_R_CHECK_PACKAGE_NAME_")), "starts R processes and a browser")
skip_if_not(browser_available(), "no Chrome or Edge")

test_that("the one-click example runs in the browser and shows the reference result", {
  a <- start_app(env = c(TRTSWITCH_APP_DAEMONS = "1"))
  on.exit(a$proc$kill(), add = TRUE)
  expect_true(a$up)
  b <- browser_session(); on.exit(b$close(), add = TRUE)
  expect_true(open_page(b, paste0(a$url, "?example=sim_subject&method=rpsftm&run=1")))
  expect_true(wait_js(b, "document.querySelector('#analysis-boxes .bslib-value-box')", 240))
  boxes <- js(b, "document.querySelector('#analysis-boxes').innerText")
  r <- VALIDATION_FOREST[VALIDATION_FOREST$method == "rpsftm", ]
  expect_match(boxes, "RPSFTM hazard ratio", fixed = TRUE)
  expect_match(boxes, ci_text(r$hr, r$lo, r$hi), fixed = TRUE)       # n_boot 1000, seed 314159
  expect_match(boxes, "log-rank p < 0.001", fixed = TRUE)
  expect_true(wait_js(b, "document.querySelector('#analysis-status table')", 30))

  # the methods and results text, written from this run
  js(b, "document.querySelector('#analysis-tabs a[data-value=\"Report and code\"]').click()")
  expect_true(wait_js(b, "document.querySelector('#analysis-writeup_text') !== null", 30))
  expect_match(js(b, "document.querySelector('#analysis-writeup_text').innerText"),
               sprintf("After adjustment with RPSFTM, the hazard ratio was %s", wu_ci(r$hr, r$lo, r$hi)), fixed = TRUE)
  # Methods at a glance on Compare, and the checks in Learn > Methods and references
  js(b, "document.querySelector('.navbar a[data-value=\"compare\"]').click()")
  js(b, "document.querySelector('#cmp-ctabs a[data-value=\"Methods at a glance\"]').click()")
  expect_true(wait_js(b, "document.querySelectorAll('.glance-table tbody tr').length === 6", 30))
  js(b, "document.querySelector('a[data-value=\"methods\"]').click()")
  expect_true(wait_js(b, "document.querySelector('#val-run') !== null", 30))
})

test_that("the public version offers the bundled data only", {
  a <- start_app(env = c(TRTSWITCH_APP_ALLOW_UPLOAD = "false", TRTSWITCH_APP_COURSE_MODE = "true", TRTSWITCH_APP_ASYNC = "false"))
  on.exit(a$proc$kill(), add = TRUE)
  expect_true(a$up)
  b <- browser_session(); on.exit(b$close(), add = TRUE)
  expect_true(open_page(b, paste0(a$url, "?tab=data")))
  expect_true(wait_js(b, "document.querySelector('.navbar a[data-value=\"data\"]').classList.contains('active')", 30))
  expect_true(wait_js(b, "document.querySelector('input[name=\"data-source\"]')", 30))
  expect_false(js(b, "document.querySelector('input[name=\"data-source\"][value=\"upload\"]') !== null"))
  expect_match(js(b, "document.body.innerText"), "bundled data only", fixed = TRUE)
  expect_match(js(b, "document.querySelector('.navbar').innerText"), "Course mode", fixed = TRUE)
})

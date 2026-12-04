# End-to-end tests in a real browser, through chromote: the app runs in a
# background R process, the browser opens it, clicks and reads the page.
# Chrome is used where it is found; on Windows without Chrome, Edge.

browser_available <- function() {
  if (!requireNamespace("chromote", quietly = TRUE) || !requireNamespace("callr", quietly = TRUE)) return(FALSE)
  if (!nzchar(Sys.getenv("CHROMOTE_CHROME"))) {
    edge <- "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe"
    found <- tryCatch(nzchar(chromote::find_chrome()), error = function(e) FALSE)
    if (!isTRUE(found) && file.exists(edge)) Sys.setenv(CHROMOTE_CHROME = edge)
  }
  isTRUE(tryCatch(nzchar(chromote::find_chrome()), error = function(e) FALSE))
}

# start the app from a copy of app.R and R/ (the folder is also a package,
# which some tools would load instead); returns list(proc, url)
start_app <- function(port = httpuv::randomPort(), env = character()) {
  dir <- file.path(tempdir(), paste0("trtswitch-e2e-", port))
  unlink(dir, recursive = TRUE); dir.create(file.path(dir, "R"), recursive = TRUE)
  file.copy(file.path(app_dir, "app.R"), dir)
  file.copy(list.files(file.path(app_dir, "R"), full.names = TRUE), file.path(dir, "R"))
  proc <- callr::r_bg(function(dir, port) {
    options(shiny.port = port, shiny.launch.browser = FALSE)
    shiny::runApp(dir)
  }, args = list(dir = dir, port = port), env = c(callr::rcmd_safe_env(), env))
  url <- sprintf("http://127.0.0.1:%d/", port)
  t0 <- Sys.time()
  probe <- function(u) tryCatch({
    con <- url(u); on.exit(try(close(con), silent = TRUE))
    length(readLines(con, n = 1, warn = FALSE)) > 0
  }, error = function(e) FALSE, warning = function(w) FALSE)
  repeat {
    up <- probe(url)
    if (isTRUE(up) || !proc$is_alive() || difftime(Sys.time(), t0, units = "secs") > 90) break
    Sys.sleep(0.5)
  }
  list(proc = proc, url = url, up = isTRUE(up))
}

browser_session <- function() {
  chromote::set_chrome_args(c(chromote::default_chrome_args(), "--no-first-run", "--inprivate",
                              "--disable-features=msSmartScreenProtection,msEdgeSmartScreen,EdgeIdentity,msImplicitSignin"))
  b <- chromote::ChromoteSession$new(width = 1400, height = 1100)
  b
}

js <- function(b, expr) b$Runtime$evaluate(expr, returnByValue = TRUE, timeout_ = 60)$result$value

open_page <- function(b, url) {
  b$Page$navigate(url, timeout_ = 60)
  b$Page$loadEventFired(timeout_ = 60)
  wait_js(b, "typeof Shiny !== 'undefined' && Shiny.shinyapp && Shiny.shinyapp.isConnected()", 60)
}

wait_js <- function(b, expr, seconds = 120) {
  t0 <- Sys.time()
  repeat {
    ok <- isTRUE(tryCatch(js(b, sprintf("Boolean(%s)", expr)), error = function(e) FALSE))
    if (ok || difftime(Sys.time(), t0, units = "secs") > seconds) return(ok)
    Sys.sleep(0.5)
  }
}

screenshot <- function(b, file) {
  shot <- b$Page$captureScreenshot(format = "png", captureBeyondViewport = FALSE)
  writeBin(base64enc::base64decode(shot$data), file)
  invisible(file)
}

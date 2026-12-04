# Background runs. The trtswitch calls of a run go to mirai daemons, so the
# app stays responsive during a long bootstrap and a run can be cancelled.
# Without mirai, or with options(trtswitch_app.async = FALSE) (the tests), the
# same job functions run in the Shiny process, with a progress bar.
#
# Cancelling: stop_mirai() releases the app at once, but trtswitch's compiled
# bootstrap does not respond to an interrupt and would keep the daemon busy
# (about 30 s for a 1000-replicate tsegest bootstrap). So each job writes the
# process id of its daemon to a file and removes it when it ends; cancel()
# ends that process and launches a replacement. Each daemon runs one job at a
# time, so this affects only the cancelled job, also when several users share
# the daemons.

APP_ASYNC <- new.env()
APP_ASYNC$enabled <- FALSE
APP_ASYNC$files <- character()   # app source files, sourced on each daemon
APP_ASYNC$package <- NULL        # or the package name, when installed as a package

# what a daemon runs: load the app code once per daemon, then call the job
# function by name (a name, not a function object, so that nothing from the
# Shiny session is serialized)
JOB_EXPR <- quote((function() {
  writeLines(as.character(Sys.getpid()), pidfile)
  on.exit(unlink(pidfile))
  if (!exists(".trtswitch_app_loaded", envir = globalenv())) {
    suppressMessages(library(trtswitch))
    if (!is.null(pkg)) suppressMessages(library(pkg, character.only = TRUE))
    for (f in files) sys.source(f, envir = globalenv())
    assign(".trtswitch_app_loaded", TRUE, envir = globalenv())
  }
  fun <- if (!is.null(pkg)) get(fn, envir = asNamespace(pkg)) else get(fn, envir = globalenv())
  do.call(fun, args)
})())

LOAD_EXPR <- quote({
  suppressMessages(library(trtswitch))
  if (!is.null(pkg)) suppressMessages(library(pkg, character.only = TRUE))
  for (f in files) sys.source(f, envir = globalenv())
  assign(".trtswitch_app_loaded", TRUE, envir = globalenv())
})

async_available <- function() {
  isTRUE(app_setting("async", TRUE)) &&
    requireNamespace("mirai", quietly = TRUE) && requireNamespace("promises", quietly = TRUE)
}

# start the daemons (once per R process); `files` are the app's R files when
# the app runs from its folder, `package` its name when installed
async_start <- function(files = character(), package = NULL, n = as.integer(app_setting("daemons", 2L))) {
  if (!async_available()) { APP_ASYNC$enabled <- FALSE; return(invisible(FALSE)) }
  APP_ASYNC$files <- normalizePath(files, winslash = "/", mustWork = FALSE)
  APP_ASYNC$package <- package
  ok <- tryCatch({
    if (!mirai::daemons_set()) mirai::daemons(n)
    mirai::everywhere(.expr = LOAD_EXPR, files = APP_ASYNC$files, pkg = APP_ASYNC$package)
    TRUE
  }, error = function(e) { warning("Background runs are off: ", conditionMessage(e)); FALSE })
  APP_ASYNC$enabled <- ok
  invisible(ok)
}

async_stop <- function() {
  if (isTRUE(APP_ASYNC$enabled) && requireNamespace("mirai", quietly = TRUE)) try(mirai::daemons(0), silent = TRUE)
  APP_ASYNC$enabled <- FALSE
  invisible(TRUE)
}

job_error <- function(msg) structure(list(error = msg), class = "job_error")
is_job_error <- function(x) inherits(x, "job_error")

# A runner for one module of one session. invoke(fn, args, done) runs the job
# function `fn` (a name) with `args` and calls done(value) in the session;
# value is a job_error when the job failed. running() is reactive.
#
# Each job calls its own done() from its own promise, so a job that ends
# while the next one is already queued is never missed (the status of the
# ExtendedTask can go from "success" straight back to "running"). The
# ExtendedTask queues the jobs and keeps the Run button busy.
job_runner <- function(label = "Running") {
  async <- isTRUE(APP_ASYNC$enabled)
  st <- new.env()
  st$jobs <- list()            # pending jobs by id: done, fn, args, retried
  st$next_id <- 0L
  st$cancelled <- character()
  st$current <- NULL           # list(id, m, pidfile) of the running job
  running <- reactiveVal(FALSE)
  note <- reactiveVal(NULL)    # a message for the user, e.g. after cancelling

  finish <- function(id, v) {
    job <- st$jobs[[id]]
    st$jobs[[id]] <- NULL
    if (id %in% st$cancelled || is.null(job)) { running(length(st$jobs) > 0); return(invisible()) }
    # a daemon that was just replaced can reset the connection of the next
    # job: run that job once more
    if (is_job_error(v) && grepl("^19 \\|", v$error) && !isTRUE(job$retried)) {
      job$retried <- TRUE
      st$jobs[[id]] <- job
      task$invoke(job$fn, job$args, id)
      return(invisible())
    }
    running(length(st$jobs) > 0)
    isolate(job$done(v))          # done() may read reactive values
  }

  task <- NULL
  if (async) {
    task <- ExtendedTask$new(function(fn, args, id) {
      pidfile <- tempfile("trtswitch-app-", fileext = ".pid")
      m <- mirai::mirai(.expr = JOB_EXPR, fn = fn, args = args, pidfile = pidfile,
                        files = APP_ASYNC$files, pkg = APP_ASYNC$package)
      st$current <- list(id = id, m = m, pidfile = pidfile)
      # a failed or cancelled job resolves to a job_error value, so that the
      # task itself succeeds and Shiny does not report an error
      p <- promises::catch(promises::as.promise(m), function(e) job_error(conditionMessage(e)))
      promises::then(p, function(v) { finish(id, v); invisible(NULL) })
    })
  }

  invoke <- function(fn, args, done) {
    note(NULL)
    if (!async) {
      v <- withProgress(message = label, value = 0.3,
                        tryCatch(do.call(fn, args), error = function(e) job_error(conditionMessage(e))))
      done(v)
      return(invisible())
    }
    st$next_id <- st$next_id + 1L
    id <- as.character(st$next_id)
    st$jobs[[id]] <- list(done = done, fn = fn, args = args)
    running(TRUE)
    task$invoke(fn, args, id)
  }

  cancel <- function() {
    cur <- st$current
    if (!async || is.null(cur) || !mirai::unresolved(cur$m)) return(invisible(FALSE))
    st$cancelled <- c(st$cancelled, cur$id)
    mirai::stop_mirai(cur$m)
    # the job removes its pid file when it ends; if the file is still there,
    # the daemon is stuck in compiled code: end it and start a replacement
    pid <- suppressWarnings(tryCatch(as.integer(readLines(cur$pidfile, warn = FALSE))[1], error = function(e) NA))
    if (isTRUE(pid > 0) && pid != Sys.getpid()) {
      tools::pskill(pid)
      unlink(cur$pidfile)
      try({
        mirai::launch_local(1)
        mirai::everywhere(.expr = LOAD_EXPR, files = APP_ASYNC$files, pkg = APP_ASYNC$package)
      }, silent = TRUE)
    }
    note("Cancelled. Nothing from this run is shown.")
    invisible(TRUE)
  }

  list(invoke = invoke, cancel = cancel, running = running, note = note, task = task, async = async)
}

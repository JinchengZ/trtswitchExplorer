# Why trust these numbers: checks that can be run in the app, here and now,
# in the user's own R environment. The test suite uses the same reference
# values (tests/testthat/test-reference.R).
#
# Groups:
#   independent   trtswitch against another implementation: the rpsftm
#                 package, and the final Cox model refitted with survival
#   vignettes     the app reproduces the installed trtswitch vignettes
#   reference     numbers computed outside the app (data prepared with dplyr)
#   reproducible  the exported script reproduces the app in a clean session
#   data_steps    the data steps reproduce the definitions they replace

VALIDATION_FOREST <- data.frame(
  method = c("rpsftm", "ipe", "tsesimp", "tsegest", "ipcw", "msm"),
  example = c("sim_subject", "sim_subject", "sim_subject", "sim_panel", "sim_panel", "sim_panel"),
  hr = c(0.5437528, 0.5425329, 0.5720378, 0.5482363, 0.5595929, 0.5584159),
  lo = c(0.4345633, 0.4342779, 0.4602723, 0.4480622, 0.4362999, 0.4337651),
  hi = c(0.6803775, 0.6777734, 0.7109428, 0.6708066, 0.7177271, 0.7188875),
  stringsAsFactors = FALSE)

VALIDATION_GROUPS <- c(independent = "trtswitch against independent implementations",
                       vignettes = "The installed trtswitch vignettes, reproduced",
                       reference = "Reference values computed outside the app",
                       reproducible = "The exported R script reproduces the app",
                       data_steps = "The data steps reproduce their definitions")

# a preset run, as the app does it
validation_run <- function(example, method, overrides = list()) {
  ex <- load_example(example)
  pr <- EXAMPLES[[example]]$presets[[method]]
  map <- lapply(stats::setNames(METHODS[[method]]$roles, METHODS[[method]]$roles), function(r) pr$map[[r]] %||% "")
  prep <- prepare_data(ex$data, map, pr$experimental)
  args <- build_args(method, prep$map, modifyList(option_defaults(method), modifyList(pr$options, overrides)))
  list(ex = ex, prep = prep, args = args, fit = run_method(method, prep$data, args)$fit,
       script = make_script(method, args, prep$map, ex$code, prep$code, ex$truth_code))
}

check <- function(group, label, source, expected, run, tol) list(group = group, label = label, source = source,
                                                                 expected = expected, run = run, tol = tol)

# coxph_refit(): see diagnostics.R

vignette_env <- local({
  cache <- new.env()
  function(v) {
    if (is.null(cache[[v]])) {
      env <- new.env(parent = globalenv())
      grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
      suppressMessages(suppressWarnings(sys.source(file.path(system.file("doc", package = "trtswitch"), paste0(v, ".R")), envir = env)))
      cache[[v]] <- env
    }
    cache[[v]]
  }
})

# The rpsftm package registers summary(), print() and plot() methods for the
# class "rpsftm", which trtswitch uses too: loading it would change how every
# trtswitch RPSFTM fit prints in this R process. So it runs in its own process.
rpsftm_package_psi <- function(modifier = 1) {
  f <- tempfile(fileext = ".R"); out <- tempfile(fileext = ".rds")
  writeLines(c("suppressMessages(library(rpsftm))",
               "d <- transform(rpsftm::immdef, rx = 1 - xoyrs / progyrs)",
               sprintf("d$m <- ifelse(d$imm == 1, 1, %s)   # the modifier applies to the control arm", format(modifier)),
               "r <- rpsftm(survival::Surv(progyrs, prog) ~ rand(imm, rx), data = d, censor_time = censyrs, treat_modifier = m)",
               sprintf('saveRDS(r$psi, "%s")', normalizePath(out, winslash = "/", mustWork = FALSE))), f)
  log <- tempfile(fileext = ".log")
  on.exit(unlink(c(f, out, log)))
  status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(f)), stdout = log, stderr = log)
  if (!file.exists(out)) stop("The rpsftm package could not be run in a separate R process (status ", status, ").")
  readRDS(out)
}

validation_checks <- function(level = c("quick", "full")) {
  level <- match.arg(level)
  out <- list()
  add <- function(x) out[[length(out) + 1]] <<- x

  # independent implementations
  if (nzchar(system.file(package = "rpsftm"))) add(check("independent", "RPSFTM psi on immdef, against the rpsftm package",
    sprintf("rpsftm package %s (log-rank test, re-censoring on censyrs), run in a separate R process", utils::packageVersion("rpsftm")),
    expected = function() c(psi = rpsftm_package_psi()),
    run = function() c(psi = validation_run("immdef", "rpsftm", list(boot = FALSE, gridsearch = FALSE))$fit$psi), tol = 1e-3))
  if (nzchar(system.file(package = "rpsftm"))) add(check("independent", "RPSFTM psi with treat_modifier 0.5 for the control arm, against the rpsftm package",
    sprintf("rpsftm package %s, treat_modifier 0.5 in the control arm (trtswitch 0.2.9 and later), run in a separate R process", utils::packageVersion("rpsftm")),
    expected = function() c(psi = rpsftm_package_psi(0.5)),
    run = function() c(psi = validation_run("immdef", "rpsftm", list(boot = FALSE, gridsearch = FALSE, treat_modifier = 0.5))$fit$psi), tol = 1e-3))
  for (m in names(METHODS)) local({
    mm <- m; key <- if (METHODS[[mm]]$format == "subject") "sim_subject" else "sim_panel"
    add(check("independent", sprintf("%s: the final Cox model refitted with survival::coxph", METHODS[[mm]]$label),
      sprintf("survival %s, on fit$data_outcome (%s)", utils::packageVersion("survival"), key),
      expected = function() { f <- validation_run(key, mm, list(boot = FALSE))$fit; c(hr = coxph_refit(mm, f)) },
      run = function() c(hr = validation_run(key, mm, list(boot = FALSE))$fit$hr), tol = 1e-8))
  })

  # vignettes
  for (k in names(Filter(function(e) !is.null(e$vignette), EXAMPLES))) local({
    kk <- k; ex <- EXAMPLES[[kk]]; m <- names(ex$presets)[1]
    add(check("vignettes", sprintf("%s, %s", ex$label, ex$fit), sprintf("doc/%s.R of trtswitch %s", ex$vignette, utils::packageVersion("trtswitch")),
      expected = function() { f <- vignette_env(ex$vignette)[[ex$fit]]; c(hr = f$hr, lower = f$hr_CI[[1]], upper = f$hr_CI[[2]], p = f$pvalue) },
      run = function() { f <- validation_run(kk, m)$fit; c(hr = f$hr, lower = f$hr_CI[[1]], upper = f$hr_CI[[2]], p = f$pvalue) }, tol = 1e-8))
  })

  # reference values
  for (i in seq_len(nrow(VALIDATION_FOREST))) local({
    r <- VALIDATION_FOREST[i, ]
    if (level == "full") add(check("reference", sprintf("%s on the tsegestsim trial: HR and bootstrap interval", METHODS[[r$method]]$label),
      "Computed outside the app with independent (dplyr) data preparation; n_boot 1000, seed 314159",
      expected = function() c(hr = r$hr, lower = r$lo, upper = r$hi),
      run = function() { f <- validation_run(r$example, r$method, list(n_boot = 1000, seed = 314159))$fit
                         c(hr = f$hr, lower = f$hr_CI[[1]], upper = f$hr_CI[[2]]) }, tol = 1e-6))
    else add(check("reference", sprintf("%s on the tsegestsim trial: HR", METHODS[[r$method]]$label),
      "Computed outside the app with independent (dplyr) data preparation",
      expected = function() c(hr = r$hr), run = function() c(hr = validation_run(r$example, r$method, list(boot = FALSE))$fit$hr), tol = 1e-6))
  })
  add(check("reference", "tsegestsim trial: true HR and ITT HR", "sim$sumstat$simtrue_cox_hr; Cox model on the ITT population",
    expected = function() c(truth = 0.5576597, itt = 0.6243130),
    run = function() { p <- validation_run("sim_subject", "rpsftm", list(boot = FALSE))
                       c(truth = p$ex$truth, itt = itt_reference("rpsftm", p$prep$data, p$prep$map)$hr) }, tol = 1e-6))
  add(check("reference", "SHIVA01, simple two-stage: HR, interval and p-value", "The tsesimp example (two-way switching), without bootstrap",
    expected = function() c(hr = 0.913, lower = 0.636, upper = 1.310, p = 0.620),
    run = function() { f <- validation_run("shilong", "tsesimp", list(boot = FALSE))$fit
                       c(hr = f$hr, lower = f$hr_CI[[1]], upper = f$hr_CI[[2]], p = f$pvalue) }, tol = 2e-3))
  if (level == "full") add(check("reference", "immdef, RPSFTM: HR and bootstrap interval", "n_boot 1000, seed 314159",
    expected = function() c(hr = 0.759, lower = 0.563, upper = 1.023),
    run = function() { f <- validation_run("immdef", "rpsftm", list(n_boot = 1000, seed = 314159))$fit
                       c(hr = f$hr, lower = f$hr_CI[[1]], upper = f$hr_CI[[2]]) }, tol = 1e-3))

  # reproducibility of the exported script
  for (cs in list(c("sim_subject", "rpsftm"), c("sim_panel", "ipcw"))) local({
    key <- cs[1]; m <- cs[2]
    add(check("reproducible", sprintf("%s on %s: the exported script, run in a clean environment", METHODS[[m]]$label, key),
      "The R code tab of the app",
      expected = function() { p <- validation_run(key, m, list(boot = FALSE)); env <- new.env(parent = globalenv())
                              suppressMessages(eval(parse(text = paste(p$script, collapse = "\n")), envir = env)); c(hr = env$fit$hr) },
      run = function() c(hr = validation_run(key, m, list(boot = FALSE))$fit$hr), tol = 1e-10))
  })

  # data steps
  add(check("data_steps", "rx from the switch time (immdef)", "rx = 1 - xoyrs / progyrs, as in the rpsftm vignette",
    expected = function() c(max_abs_diff = 0),
    run = function() { im <- as.data.frame(trtswitch::immdef)
                       r <- helper_rx(im, time = "progyrs", treat = "imm", experimental = "1", swtrt = "xo", swtrt_time = "xoyrs")
                       c(max_abs_diff = max(abs(r$data$rx - (1 - im$xoyrs / im$progyrs)))) }, tol = 1e-12))
  add(check("data_steps", "Administrative censoring time from dates (adsl)", "censor_time as computed by trtswitch::preptdc()",
    expected = function() c(max_abs_diff = 0),
    run = function() { a <- as.data.frame(trtswitch::adsl)
                       c1 <- helper_censor(a, randdt = "RANDDT", dcut = "DCUTDT", dcut_is_column = TRUE)
                       pt <- load_example("adam")$data; pt1 <- pt[!duplicated(pt$SUBJID), ]
                       c(max_abs_diff = max(abs(c1$data$censor_time[match(pt1$SUBJID, a$SUBJID)] - pt1$censor_time))) }, tol = 1e-12))
  add(check("data_steps", "SHIVA01: secondary baseline at the switch, then one row per patient", "The data of the tsesimp example",
    expected = function() c(mismatches = 0),
    run = function() { sh <- as.data.frame(trtswitch::shilong)
                       s1 <- helper_sb_at_switch(sh, pd = "pd", pd_time = "dpd", swtrt = "co", swtrt_time = "dco")
                       s2 <- helper_collapse(s1$data, id = "id", tstart = "tstart", tstop = "tstop", at_pd = c("ps", "ttc", "tran"), pd_time = "dpd")
                       ref <- load_example("shilong")$data; s2d <- s2$data[match(ref$id, s2$data$id), ]
                       c(mismatches = sum(vapply(c("tstop", "event", "pd", "dpd", "co", "dco", "ps", "ttc", "tran"), function(v)
                         !isTRUE(all.equal(as.numeric(s2d[[v]]), as.numeric(ref[[v]]))), TRUE))) }, tol = 0))
  out
}

# job: run the checks; one row per quantity
run_validation <- function(level = "quick") {
  t0 <- Sys.time()
  rows <- lapply(validation_checks(level), function(ck) {
    s <- Sys.time()
    res <- tryCatch({
      e <- ck$expected(); o <- ck$run()
      data.frame(quantity = names(e), expected = unname(e), obtained = unname(o[names(e)]), error = "", stringsAsFactors = FALSE)
    }, error = function(err) data.frame(quantity = "", expected = NA_real_, obtained = NA_real_, error = conditionMessage(err),
                                        stringsAsFactors = FALSE))
    res$diff <- abs(res$obtained - res$expected)
    res$pass <- !nzchar(res$error) & is.finite(res$diff) & res$diff <= ck$tol + 1e-15
    cbind(data.frame(group = ck$group, check = ck$label, source = ck$source, tol = ck$tol, stringsAsFactors = FALSE), res,
          seconds = as.numeric(difftime(Sys.time(), s, units = "secs")))
  })
  list(results = do.call(rbind, rows), level = level, when = format(Sys.time(), "%Y-%m-%d %H:%M"),
       env = c(R = R.version.string, trtswitch = as.character(utils::packageVersion("trtswitch")),
               survival = as.character(utils::packageVersion("survival")),
               rpsftm = if (nzchar(system.file(package = "rpsftm"))) as.character(utils::packageVersion("rpsftm")) else "not installed",
               platform = R.version$platform),
       seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

validation_summary <- function(v) {
  r <- v$results
  by <- split(r, r$check)
  checks_pass <- vapply(by, function(x) all(x$pass), TRUE)
  list(n_checks = length(by), n_pass = sum(checks_pass), n_quantities = nrow(r), all_pass = all(checks_pass))
}

validation_table_ui <- function(v) {
  r <- v$results
  num <- function(x) ifelse(is.na(x), "", formatC(x, format = "g", digits = 8))
  tagList(lapply(names(VALIDATION_GROUPS), function(g) {
    rg <- r[r$group == g, ]
    if (!nrow(rg)) return(NULL)
    tagList(h6(class = "mt-3", VALIDATION_GROUPS[[g]]),
      tags$table(class = "table table-sm small align-middle",
        tags$thead(tags$tr(tags$th("Check"), tags$th("Quantity"), tags$th(class = "text-end", "Expected"), tags$th(class = "text-end", "Obtained"),
                           tags$th(class = "text-end", "Difference"), tags$th(class = "text-end", "Tolerance"), tags$th(""))),
        tags$tbody(lapply(seq_len(nrow(rg)), function(i) tags$tr(
          tags$td(if (i == 1 || rg$check[i] != rg$check[i - 1]) tagList(rg$check[i], div(class = "text-muted", rg$source[i]))),
          tags$td(rg$quantity[i]),
          tags$td(class = "text-end font-monospace", num(rg$expected[i])),
          tags$td(class = "text-end font-monospace", num(rg$obtained[i])),
          tags$td(class = "text-end font-monospace", if (nzchar(rg$error[i])) rg$error[i] else formatC(rg$diff[i], format = "e", digits = 1)),
          tags$td(class = "text-end font-monospace", formatC(rg$tol[i], format = "g")),
          tags$td(span(class = paste("badge", if (rg$pass[i]) "bg-success" else "bg-danger"), if (rg$pass[i]) "Pass" else "Fail")))))))
  }))
}

validation_report_html <- function(v) {
  s <- validation_summary(v)
  body <- div(class = "report",
    h1("trtswitch explorer: validation report"),
    div(class = "meta", sprintf("Run on %s: the %s checks, in %.0f s.", v$when, if (v$level == "full") "full" else "quick", v$seconds)),
    h2("Result"),
    div(class = paste("alert", if (s$all_pass) "alert-success" else "alert-danger"),
        sprintf("%d of %d checks passed (%d quantities compared).", s$n_pass, s$n_checks, s$n_quantities)),
    h2("Environment"),
    tags$table(class = "table table-sm small", tags$tbody(lapply(names(v$env), function(k) tags$tr(tags$th(k), tags$td(v$env[[k]]))))),
    h2("Checks"), validation_table_ui(v),
    p(class = "small text-muted", "Tolerance: the largest absolute difference accepted. 1e-8 and smaller: the same computation; 1e-6: values recorded to 7 digits; 1e-3: values recorded to 3 decimals, or two root-finding algorithms."))
  paste0('<!DOCTYPE html>\n<html lang="en">\n<head>\n<meta charset="utf-8">\n<title>trtswitch explorer validation report</title>\n',
         '<style>', report_bootstrap_css(), '</style>\n<style>', APP_CSS, REPORT_CSS, '</style>\n</head>\n<body>\n',
         as.character(body), '\n</body>\n</html>\n')
}

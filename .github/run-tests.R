# Runs the tests from the source folder, as the app runs (browser tests included), and reports
# each failure as a GitHub annotation, so that it shows on the summary page of the run.
esc_data <- function(x) {
  x <- gsub("%", "%25", x, fixed = TRUE)
  x <- gsub("\r", "%0D", x, fixed = TRUE)
  gsub("\n", "%0A", x, fixed = TRUE)
}
esc_prop <- function(x) gsub(",", "%2C", gsub(":", "%3A", esc_data(x), fixed = TRUE), fixed = TRUE)
annotate <- function(level, message, file = NULL, line = NULL, title = NULL) {
  props <- c(if (!is.null(file)) paste0("file=", esc_prop(file)),
             if (!is.null(line)) paste0("line=", line),
             if (!is.null(title)) paste0("title=", esc_prop(title)))
  cat(sprintf("::%s%s::%s\n", level, if (length(props)) paste0(" ", paste(props, collapse = ",")) else "",
              esc_data(substr(message, 1, 4000))))
}

pkgs <- c("trtswitch", "shiny", "bslib", "DT", "mirai", "chromote", "testthat", "rpsftm", "survival")
versions <- vapply(pkgs, function(p) if (nzchar(system.file(package = p))) as.character(utils::packageVersion(p)) else "absent", "")
annotate("notice", paste0(R.version.string, "; ", paste(pkgs, versions, collapse = ", ")), title = "Versions")

res <- tryCatch(testthat::test_dir("tests/testthat", stop_on_failure = FALSE),
                error = function(e) { annotate("error", conditionMessage(e), title = "test_dir stopped"); quit(status = 1) })
n_bad <- 0L
for (t in res) {
  for (e in t$results) {
    if (!inherits(e, c("expectation_failure", "expectation_error"))) next
    n_bad <- n_bad + 1L
    line <- if (!is.null(e$srcref)) as.integer(e$srcref[1]) else 1L
    annotate("error", conditionMessage(e), file = file.path("tests/testthat", t$file), line = line, title = t$test)
  }
}
if (n_bad > 0L) quit(status = 1)

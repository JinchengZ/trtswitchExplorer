#' Run the trtswitch explorer
#'
#' @param async Run long analyses in background R processes (needs mirai).
#' @param max_upload_mb Largest file that can be uploaded, in MB.
#' @param ... Passed to shiny::shinyApp(), for example options = list(port = 8765).
run_app <- function(async = TRUE, max_upload_mb = 100, ...) {
  options(shiny.maxRequestSize = max_upload_mb * 1024^2)
  if (isTRUE(async)) async_start(package = "trtswitchExplorer") else APP_ASYNC$enabled <- FALSE
  shinyApp(app_ui, app_server, onStart = function() onStop(async_stop), ...)
}

# column names used inside ggplot2::aes(), and in the formula of rpsftm::rpsftm()
utils::globalVariables(c("label", "lo", "hi", "hr", "role", "time", "surv", "arm", "version", "lab", "mean_hr", "log_hr",
                         "rand", "imm", "rx", "progyrs", "prog", "censyrs"))

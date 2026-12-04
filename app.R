# trtswitch explorer: a Shiny front end for the trtswitch R package.
# Run with shiny::runApp("path/to/trtswitch-app"); Shiny sources the files in
# R/ first. Installed as a package, use trtswitchExplorer::run_app().

library(shiny)
library(bslib)
library(trtswitch)

# settings: options(trtswitch_app.<name> = ) or environment variables TRTSWITCH_APP_<NAME>
# (allow_upload, course_mode, async, daemons, max_upload_mb); see DEPLOY.md
options(shiny.maxRequestSize = app_setting("max_upload_mb", 100) * 1024^2)

# long runs go to background R processes (mirai), when mirai is installed
if (isTRUE(app_setting("async", TRUE))) {
  async_start(files = list.files("R", pattern = "[.]R$", full.names = TRUE))
  shiny::onStop(async_stop)
}

shinyApp(app_ui, app_server)

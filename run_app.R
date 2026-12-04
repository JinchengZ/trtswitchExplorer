# Rscript run_app.R   (opens the app in the default browser)
app_dir <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) getwd())
shiny::runApp(app_dir, launch.browser = TRUE)

# Regenerate manifest.json (used by Posit Connect Cloud) whenever the app uses another package,
# DESCRIPTION raises a minimum version (for example trtswitch), or a file is added to R/.
# Run from the app folder with the required versions installed, then commit manifest.json.
# tests/testthat/test-deploy.R fails when the manifest is out of date.
options(repos = c(CRAN = "https://cloud.r-project.org"))
files <- c("app.R", list.files("R", pattern = "[.]R$", full.names = TRUE))
rsconnect::writeManifest(appDir = ".", appFiles = files, appPrimaryDoc = "app.R", appMode = "shiny")

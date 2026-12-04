# Regenerate manifest.json (used by Posit Connect Cloud) after changing the
# packages the app uses. Run from the app folder, then commit manifest.json.
files <- c("app.R", list.files("R", pattern = "[.]R$", full.names = TRUE))
rsconnect::writeManifest(appDir = ".", appFiles = files, appPrimaryDoc = "app.R", appMode = "shiny")

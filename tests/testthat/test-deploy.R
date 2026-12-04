# Posit Connect Cloud installs the package versions recorded in manifest.json and deploys the
# files it lists. A stale manifest would run the public app on an older trtswitch, or without a
# new file in R/. Regenerate it with dev/update_manifest.R.

test_that("manifest.json meets the minimum versions in DESCRIPTION and lists every app file", {
  mf <- file.path(app_dir, "manifest.json")
  desc <- file.path(app_dir, "DESCRIPTION")
  skip_if_not(file.exists(mf) && file.exists(desc), "manifest.json is not part of the package build")
  m <- jsonlite::fromJSON(mf, simplifyVector = FALSE)

  # Imports with a minimum version must be recorded; Suggests (tests, optional features) are
  # checked when the app uses them and they are recorded
  fields <- read.dcf(desc, fields = c("Imports", "Suggests"))[1, ]
  for (field in names(fields)) {
    if (is.na(fields[[field]])) next
    deps <- trimws(strsplit(fields[[field]], ",")[[1]])
    for (d in deps[grepl("\\(>=", deps)]) {
      pkg <- sub("\\s*\\(.*$", "", d)
      min_version <- trimws(sub("^.*\\(>=\\s*([^)]+)\\).*$", "\\1", d))
      recorded <- m$packages[[pkg]]$description$Version
      if (field == "Imports") expect_false(is.null(recorded), label = sprintf("%s missing from manifest.json", pkg))
      if (!is.null(recorded)) {
        expect_true(package_version(recorded) >= package_version(min_version),
                    label = sprintf("manifest.json has %s %s, DESCRIPTION needs >= %s", pkg, recorded, min_version))
      }
    }
  }
  expect_false(is.null(m$packages$trtswitch), label = "trtswitch missing from manifest.json")

  app_files <- c("app.R", file.path("R", list.files(file.path(app_dir, "R"), pattern = "[.]R$")))
  expect_setequal(names(m$files), app_files)
})

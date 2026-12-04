suppressMessages({
  library(shiny); library(bslib); library(trtswitch)
})
# the tests run every job in-process (no mirai daemons)
options(trtswitch_app.async = FALSE)
app_dir <- normalizePath(file.path(testthat::test_path(), "..", ".."))
# from the source folder, source the app's files; under R CMD check the
# installed package provides them
if (!exists("METHODS", mode = "list")) {
  for (f in list.files(file.path(app_dir, "R"), pattern = "[.]R$", full.names = TRUE)) source(f, local = FALSE)
}

# run a bundled example's preset through the same path the app uses
run_preset <- function(example, method, overrides = list(), also_norecensor = FALSE) {
  ex <- load_example(example)
  pr <- EXAMPLES[[example]]$presets[[method]]
  map <- lapply(stats::setNames(METHODS[[method]]$roles, METHODS[[method]]$roles), function(r) pr$map[[r]] %||% "")
  prep <- prepare_data(ex$data, map, pr$experimental)
  opts <- modifyList(option_defaults(method), modifyList(pr$options, overrides))
  args <- build_args(method, prep$map, opts)
  list(ex = ex, prep = prep, args = args, run = run_method(method, prep$data, args),
       script = make_script(method, args, prep$map, ex$code, prep$code, ex$truth_code))
}

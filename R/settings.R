# Save and share: the settings of an analysis as a JSON file (data source,
# method, variables, options), and a link that opens a bundled example with a
# method (?example=sim_subject&method=rpsftm&run=1).

SETTINGS_VERSION <- 1L

settings_list <- function(d, method, map, options, experimental, also_norecensor) {
  map <- Filter(nonempty, map)
  list(app = "trtswitch explorer", settings_version = SETTINGS_VERSION,
       trtswitch = as.character(utils::packageVersion("trtswitch")),
       saved = format(Sys.time(), "%Y-%m-%d %H:%M"),
       data = if (!is.null(d$key)) list(source = "example", example = d$key)
              else list(source = "file", name = d$name %||% ""),
       method = method, map = map, experimental = experimental %||% "",
       options = options, also_norecensor = isTRUE(also_norecensor))
}

settings_json <- function(s) jsonlite::toJSON(s, auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA)

# read and check a settings file; returns the settings, or stops with a message
read_settings <- function(path) {
  s <- tryCatch(jsonlite::fromJSON(path, simplifyVector = TRUE), error = function(e)
    stop("Not a settings file of this app (the JSON could not be read).", call. = FALSE))
  if (!identical(s$app, "trtswitch explorer")) stop("Not a settings file of this app.", call. = FALSE)
  if (!isTRUE(s$method %in% names(METHODS))) stop(sprintf("Unknown method: %s.", s$method %||% "none"), call. = FALSE)
  if (identical(s$data$source, "example") && !isTRUE(s$data$example %in% names(EXAMPLES)))
    stop(sprintf("The example %s is not in this version of the app.", s$data$example %||% ""), call. = FALSE)
  s$map <- lapply(s$map %||% list(), function(v) if (is.list(v)) unlist(v) else v)
  known <- names(method_options(s$method))
  s$options <- (s$options %||% list())[intersect(names(s$options %||% list()), known)]
  s
}

# the settings as a preset (the form the Analysis tab reads)
settings_preset <- function(s) {
  list(map = s$map, experimental = s$experimental %||% "", options = s$options %||% list(),
       also_norecensor = s$also_norecensor %||% TRUE)
}

# a request from the URL query of the app
query_request <- function(q) {
  if (length(q) == 0) return(NULL)
  # ?tab=guide and ?tab=validation are older links to what is now Methods and references
  tabs <- c(intro = "intro", data = "data", analysis = "analysis", compare = "compare", simlab = "simlab",
            vignettes = "vignettes", methods = "methods", guide = "methods", validation = "methods")
  ex <- q$example
  if (!is.null(ex) && ex %in% names(EXAMPLES)) {
    m <- q$method
    if (is.null(m) || !m %in% names(EXAMPLES[[ex]]$presets)) m <- names(EXAMPLES[[ex]]$presets)[1]
    return(list(example = ex, method = m, autorun = identical(q$run, "1"), go = "analysis"))
  }
  if (!is.null(q$tab) && q$tab %in% names(tabs)) return(list(tab = tabs[[q$tab]]))
  NULL
}

share_link <- function(cd, key, method) {
  if (is.null(key)) return(NULL)
  port <- if (nzchar(cd$url_port %||% "")) paste0(":", cd$url_port) else ""
  sprintf("%s//%s%s%s?example=%s&method=%s&run=1", cd$url_protocol %||% "http:", cd$url_hostname %||% "localhost",
          port, cd$url_pathname %||% "/", key, method)
}

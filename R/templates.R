# Data templates: for each method, a CSV with the columns trtswitch needs
# (named as its arguments, with rows from the simulated example), and a data
# dictionary.

ROLE_TYPES <- c(id = "identifier", stratum = "factor", time = "number > 0", tstart = "number >= 0", tstop = "number > tstart",
                event = "0/1", treat = "two values", rx = "number in [0, 1]", censor_time = "number > 0", pd = "0/1",
                pd_time = "number, or empty if no progression", swtrt = "0/1", swtrt_time = "number, or empty if no switch",
                base_cov = "number or factor", base2_cov = "number or factor", conf_cov = "number or factor",
                numerator = "number or factor", denominator = "number or factor")

template_data <- function(method, n = 12) {
  m <- METHODS[[method]]
  key <- if (m$format == "subject") "sim_subject" else "sim_panel"
  pr <- EXAMPLES[[key]]$presets[[method]]
  d <- load_example(key)$data
  if (m$format == "counting") d <- d[d$id %in% utils::head(unique(d$id), 3), ] else d <- utils::head(d, n)
  out <- data.frame(row.names = seq_len(nrow(d)))
  for (r in setdiff(m$roles, "stratum")) {
    v <- pr$map[[r]]
    if (!nonempty(v)) next
    if (r %in% MULTI_ROLES) {
      for (x in unique(unlist(lapply(v, function(t) all.vars(stats::as.formula(paste("~", t))))))) if (!x %in% names(out)) out[[x]] <- d[[x]]
    } else out[[r]] <- d[[v]]
  }
  out
}

template_dictionary <- function(method) {
  m <- METHODS[[method]]
  rows <- lapply(m$roles, function(r) data.frame(
    argument = r, required = if (r %in% m$required) "yes" else "no", type = ROLE_TYPES[[r]] %||% "",
    description = ROLE_LABELS[[r]], stringsAsFactors = FALSE))
  out <- do.call(rbind, rows)
  out$note <- ifelse(out$argument %in% MULTI_ROLES, "One column per covariate; list the names in the app", "")
  out
}

templateUI <- function(ns) {
  tagList(
    div(class = "small fw-semibold mt-2", "Not sure of the layout? Download a template"),
    selectInput(ns("tpl_method"), NULL, method_choices()),
    div(class = "d-flex gap-2 mb-2",
        downloadButton(ns("tpl_csv"), "Template (CSV)", class = "btn-sm btn-outline-secondary"),
        downloadButton(ns("tpl_dict"), "Data dictionary", class = "btn-sm btn-outline-secondary")))
}

register_template_downloads <- function(input, output) {
  output$tpl_csv <- downloadHandler(
    filename = function() sprintf("trtswitch_template_%s.csv", input$tpl_method),
    content = function(file) utils::write.csv(template_data(input$tpl_method), file, row.names = FALSE, na = ""))
  output$tpl_dict <- downloadHandler(
    filename = function() sprintf("trtswitch_data_dictionary_%s.csv", input$tpl_method),
    content = function(file) utils::write.csv(template_dictionary(input$tpl_method), file, row.names = FALSE))
}

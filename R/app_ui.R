# The app: theme, layout and the server that connects the tabs. app.R (run
# from the folder) and run_app() (installed as a package) both use these.

# System fonts only, so the app looks the same offline.
app_theme <- function() bs_theme(
  version = 5,
  primary = "#1f5fa8", secondary = "#52514e", success = "#1e7b4a", warning = "#c98500", danger = "#c0392b",
  "navbar-bg" = "#16365c",
  base_font = font_collection("Segoe UI", "system-ui", "-apple-system", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
  heading_font = font_collection("Segoe UI Semibold", "Segoe UI", "system-ui", "sans-serif"),
  code_font = font_collection("Cascadia Mono", "Consolas", "Menlo", "monospace"),
  "border-radius" = "0.6rem", "card-border-color" = "#e6e5e0")

APP_CSS <- "
body { background: #f4f6f9; }
.navbar { background: linear-gradient(90deg, #12304f 0%, #1f5fa8 100%) !important; box-shadow: 0 2px 6px rgba(0,0,0,.15); }
.navbar-brand { font-weight: 600; letter-spacing: .01em; }
.card { box-shadow: 0 1px 3px rgba(16,24,40,.06), 0 1px 2px rgba(16,24,40,.04); }
.card-header { background: #fff; font-weight: 600; }
.bslib-sidebar-layout > .sidebar { background: #fbfbfa; }
.story { border-left: 4px solid #1f5fa8; background: #fff; }
.value-box-title { font-size: .85rem; }
/* text outputs wrap at the panel width instead of scrolling sideways */
pre.shiny-text-output { white-space: pre-wrap; overflow-wrap: anywhere; overflow-x: hidden; font-size: 0.85rem; }
/* summary(fit), formatted */
.summary-title { font-size: 1.05rem; font-weight: 600; margin-bottom: .75rem; }
.summary-item { padding: .45rem .25rem; border-bottom: 1px solid #eeede9; line-height: 1.45; }
.summary-badge { min-width: 5.2rem; height: fit-content; margin-top: .1rem; }
.summary-section { margin: .6rem 0 .8rem 0; padding: .6rem .8rem; background: #fff; border: 1px solid #e6e5e0; border-radius: .6rem; }
.summary-section-title { font-weight: 600; font-size: .9rem; color: #12304f; margin-bottom: .35rem; }
.summary-table { width: auto; min-width: 40%; }
.summary-table th, .summary-table td { padding-left: .9rem; padding-right: .9rem; }
.summary-table th { font-weight: 600; font-size: .8rem; color: #52514e; white-space: nowrap; }
.summary-kv { display: grid; grid-template-columns: max-content auto; gap: .15rem 2rem; }
.summary-table td { font-size: .82rem; }
.summary-raw { white-space: pre-wrap; font-size: .8rem; }
.summary-item sub, .summary-item sup { font-size: .72em; }
/* Start here */
.hero { background: linear-gradient(120deg, #12304f 0%, #1f5fa8 70%, #2a78d6 100%); color: #fff;
        border-radius: .9rem; padding: 2rem 2.2rem; box-shadow: 0 6px 18px rgba(18,48,79,.18); }
.hero h1 { font-size: 1.9rem; font-weight: 600; margin-bottom: .5rem; }
.hero p { font-size: 1.05rem; opacity: .92; max-width: 54rem; margin-bottom: 0; }
.entry-card .card-body { display: flex; flex-direction: column; }
.entry-card { transition: transform .12s ease, box-shadow .12s ease; }
.entry-card:hover { transform: translateY(-2px); box-shadow: 0 6px 16px rgba(16,24,40,.10); }
.entry-icon { width: 2.6rem; height: 2.6rem; border-radius: .7rem; display: flex; align-items: center; justify-content: center;
              background: #e8f0fb; color: #1f5fa8; font-size: 1.3rem; margin-bottom: .6rem; }
.step { background: #fff; border: 1px solid #e6e5e0; border-radius: .6rem; padding: .8rem 1rem; height: 100%; }
.step-num { width: 1.6rem; height: 1.6rem; border-radius: 50%; background: #1f5fa8; color: #fff; display: inline-flex;
            align-items: center; justify-content: center; font-weight: 600; font-size: .85rem; margin-right: .45rem; }
/* checks while mapping */
.live-checks { font-size: .8rem; }
.live-checks ul { padding-left: 1.1rem; margin-bottom: 0; }
.help-icon { color: #6c757d; cursor: pointer; margin-left: .3rem; font-size: .85em; vertical-align: .05em; }
.help-icon:hover, .help-icon:focus { color: #1f5fa8; }
.navbar-brand img { vertical-align: -0.45em; }
.hero-logo { height: 110px; float: right; margin-left: 1.5rem; filter: drop-shadow(0 4px 10px rgba(0,0,0,.25)); }
.mini-link { display: flex; gap: .6rem; align-items: flex-start; padding: .7rem .9rem; background: #fff; border: 1px solid #e6e5e0; border-radius: .6rem; height: 100%; }
.mini-link .bi { color: #1f5fa8; font-size: 1.2rem; margin-top: .1rem; }
/* Methods at a glance; the methods and results text */
.glance-table th { font-size: .8rem; color: #52514e; white-space: nowrap; }
.glance-table td { vertical-align: top; min-width: 7rem; }
.glance-table td:nth-child(5), .glance-table td:nth-child(6) { min-width: 14rem; }
.writeup p { line-height: 1.55; }
"

LOGO_PATH <- "trtswitch-figures"   # resource path of trtswitch's man/figures (its logo)

logo_img <- function(height = 30, class = "me-2") {
  if (!nzchar(system.file("help", "figures", "logo.svg", package = "trtswitch"))) return(bsicons::bs_icon("shuffle", class = class))
  tags$img(src = sprintf("%s/logo.svg", LOGO_PATH), height = height, alt = "trtswitch logo", class = class)
}

app_ui <- function(request = NULL) {
  # the vignettes and the logo installed with trtswitch, served as they are
  addResourcePath(VIGNETTE_PATH, system.file("doc", package = "trtswitch"))
  figs <- system.file("help", "figures", package = "trtswitch")
  if (nzchar(figs)) addResourcePath(LOGO_PATH, figs)
  page_navbar(
    id = "nav",
    title = tagList(logo_img(30), "trtswitch explorer"),
    window_title = "trtswitch explorer",
    theme = app_theme(),
    header = tags$head(tags$style(HTML(APP_CSS)),
                       if (nzchar(figs)) tags$link(rel = "icon", type = "image/svg+xml", href = sprintf("%s/logo.svg", LOGO_PATH))),
    fillable = FALSE,
    nav_panel("Start here", value = "intro", icon = bsicons::bs_icon("house"), introUI("intro")),
    nav_panel("1. Data", value = "data", icon = bsicons::bs_icon("database"), dataUI("data")),
    nav_panel("2. Analysis", value = "analysis", icon = bsicons::bs_icon("sliders"), analysisUI("analysis")),
    nav_panel("3. Compare", value = "compare", icon = bsicons::bs_icon("bar-chart-steps"), compareUI("cmp")),
    nav_menu("Learn", icon = bsicons::bs_icon("mortarboard"),
      nav_panel("Simulation lab", value = "simlab", icon = bsicons::bs_icon("dice-5"), simlabUI("sim")),
      nav_panel("Vignettes", value = "vignettes", icon = bsicons::bs_icon("journal-text"), vignetteUI("vig")),
      nav_panel("Methods and references", value = "methods", icon = bsicons::bs_icon("compass"), methodsUI("val"))),
    nav_spacer(),
    nav_item(tags$a(class = "nav-link", href = FEEDBACK_URL, target = "_blank", title = "Report a problem or suggest an improvement (GitHub issues)",
                    bsicons::bs_icon("chat-left-text"), " Feedback")),
    nav_item(span(class = "small text-light opacity-75",
                  if (course_mode()) span(class = "badge text-bg-warning me-2", "Course mode"),
                  sprintf("trtswitch %s", utils::packageVersion("trtswitch"))))
  )
}

app_server <- function(input, output, session) {
  # One channel for "load this, open that": set by the Start here, Data,
  # Analysis and Vignettes tabs and by the URL; read by the Data tab (example,
  # source) and the Analysis tab (method, settings, autorun). `go` opens a tab;
  # `tab` only opens a tab.
  load_request <- reactiveVal(NULL)
  shared_map <- reactiveVal(NULL)       # the variables mapped on the Analysis tab, for Compare
  forward <- function(r) {
    if (is.null(r)) return()
    if (!is.null(r$tab)) nav_select("nav", r$tab) else load_request(r)
  }
  intro_request <- introServer("intro")
  observeEvent(intro_request(), forward(intro_request()))
  vig_request <- vignetteServer("vig")
  observeEvent(vig_request(), forward(utils::modifyList(vig_request(), list(go = "analysis"))))
  observeEvent(load_request(), {
    g <- load_request()$go
    if (!is.null(g)) nav_select("nav", g)
  })
  # a link such as ?example=sim_subject&method=rpsftm&run=1 opens that analysis
  observeEvent(session$clientData$url_search, {
    forward(query_request(parseQueryString(session$clientData$url_search)))
  }, once = TRUE)

  ds <- dataServer("data", load_request)
  analysisServer("analysis", ds, load_request, shared_map)
  compareServer("cmp", ds, shared_map)
  simlabServer("sim")
  validationServer("val")
}

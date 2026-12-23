# Learn > Methods and references: the decisions that change the result, the
# glossary, the validation checks, the references, how to cite and how to run
# the app on your own computer; and the Methods at a glance table of 3. Compare.

# the online version on Posit Connect Cloud
APP_URL <- "https://jinchengz-trtswitchexplorer.share.connect.posit.cloud/"

REFERENCES <- list(
  "Methods" = c(
    "Robins JM, Tsiatis AA. Correcting for non-compliance in randomized trials using rank preserving structural failure time models. Communications in Statistics - Theory and Methods. 1991;20(8):2609-2631.",
    "White IR, Babiker AG, Walker S, Darbyshire JH. Randomization-based methods for correcting for treatment changes: examples from the Concorde trial. Statistics in Medicine. 1999;18(19):2617-2634.",
    "Branson M, Whitehead J. Estimating a treatment effect in survival studies in which patients switch treatment. Statistics in Medicine. 2002;21(17):2449-2463.",
    "White IR. Letter to the Editor: Estimating treatment effects in randomized trials with treatment switching. Statistics in Medicine. 2006;25(9):1619-1622.",
    "Latimer NR, Abrams KR, Lambert PC, et al. Adjusting for treatment switching in randomised controlled trials - a simulation study and a simplified two-stage method. Statistical Methods in Medical Research. 2017;26(2):724-751.",
    "Latimer NR, White IR, Tilling K, Siebert U. Improved two-stage estimation to adjust for treatment switching in randomised trials: g-estimation to address time-dependent confounding. Statistical Methods in Medical Research. 2020;29(10):2900-2918.",
    "Robins JM, Finkelstein DM. Correcting for noncompliance and dependent censoring in an AIDS clinical trial with inverse probability of censoring weighted (IPCW) log-rank tests. Biometrics. 2000;56(3):779-788.",
    "Robins JM, Hernan MA, Brumback B. Marginal structural models and causal inference in epidemiology. Epidemiology. 2000;11(5):550-560.",
    "Hernan MA, Brumback B, Robins JM. Marginal structural models to estimate the causal effect of zidovudine on the survival of HIV-positive men. Epidemiology. 2000;11(5):561-570.",
    "Xu J, Liu G, Wang B. Bias and type I error control in correcting treatment effect for treatment switching using marginal structural models in Phase III oncology trials. Journal of Biopharmaceutical Statistics. 2022;32(6):897-914.",
    "Latimer NR, White IR, Abrams KR, Siebert U. Causal inference for long-term survival in randomised trials with treatment switching: should re-censoring be applied when estimating counterfactual survival times? Statistical Methods in Medical Research. 2019;28(8):2475-2493."),
  "Guidance" = c(
    "Latimer NR, Abrams KR. NICE DSU Technical Support Document 16: Adjusting survival time estimates in the presence of treatment switching. 2014.",
    "Bell Gorrod H, Latimer NR, Abrams KR. NICE DSU Technical Support Document 24: Adjusting survival time estimates in the presence of treatment switching: an update to TSD 16. 2024. Available from https://sheffield.ac.uk/nice-dsu.",
    "ICH E9(R1) addendum on estimands and sensitivity analysis in clinical trials. 2019.",
    "US FDA. Approaches to assessment of overall survival in oncology clinical trials. Draft guidance for industry. August 2025."))

# the issue page of the repository: bug reports and suggestions
FEEDBACK_URL <- "https://github.com/JinchengZ/trtswitchExplorer/issues/new/choose"

# ---- Methods at a glance (3. Compare) ----
GLANCE_APPROACH <- c(rpsftm = "Randomization-based: a structural model of time on treatment",
                     ipe = "Randomization-based: the structural model, fitted with an AFT model",
                     tsesimp = "Observational: switchers against non-switchers at a secondary baseline",
                     tsegest = "Observational: g-estimation after a secondary baseline",
                     ipcw = "Observational: switchers censored, the rest weighted",
                     msm = "Observational: the switch as a weighted time-varying treatment")
GLANCE_SENSITIVITY <- c(rpsftm = "Another g-estimation test; a smaller effect in control-arm switchers; without re-censoring",
                        ipe = "Other AFT distributions; a smaller effect in control-arm switchers; without re-censoring",
                        tsesimp = "Other AFT distributions; without re-censoring",
                        tsegest = "The spline for time and Firth's correction in the switching model; without re-censoring",
                        ipcw = "Unstabilized or truncated weights; a Cox switching model",
                        msm = "Unstabilized or truncated weights")

methods_glance_ui <- function() {
  tagList(
    p(class = "small text-muted", "How the six methods differ. The two randomization-based methods rest on a common treatment effect;",
      "the four observational methods rest on no unmeasured confounding of the switching decision."),
    div(class = "table-responsive",
      tags$table(class = "table table-sm small align-middle glance-table",
        tags$thead(tags$tr(tags$th("Method"), tags$th("Approach"), tags$th(class = "text-nowrap", "One row per"),
                           tags$th("Required arguments"), tags$th("Rests on"), tags$th("When it fits"),
                           tags$th("Sensitivity analyses the app runs"))),
        tags$tbody(lapply(names(METHODS), function(k) {
          m <- METHODS[[k]]
          tags$tr(tags$td(class = "text-nowrap", strong(m$label), br(), code(paste0(m$fn, "()"))),
                  tags$td(GLANCE_APPROACH[[k]]),
                  tags$td(if (m$format == "subject") "patient" else "interval"),
                  tags$td(lapply(m$required, function(r) tags$code(class = "me-1", r))),
                  tags$td(m$assumption), tags$td(m$when), tags$td(GLANCE_SENSITIVITY[[k]]))
        })))),
    p(class = "small mb-0", strong("Report two adjustments that rest on different assumptions, beside ITT. "),
      "Agreement is reassuring; disagreement shows which assumption to check. ITT remains the primary analysis."))
}

# ---- Learn > Methods and references ----
methodsUI <- function(validation_id = "val") {
  tagList(
    div(class = "mb-3",
      h4(class = "mb-1", "Methods and references"),
      p(class = "text-muted small mb-0", "The decisions that change the result, the terms, how the numbers are checked, and the references.",
        "How the six methods differ is on 3. Compare, under Methods at a glance.")),
    accordion(
      id = "methods_acc", open = "Key decisions", multiple = TRUE,
      accordion_panel("Key decisions", icon = bsicons::bs_icon("signpost-split"),
        layout_columns(col_widths = c(4, 4, 4), fill = FALSE,
          div(h6("Re-censoring", help_icon("recensoring")),
            tags$ul(class = "small",
              tags$li(strong("Whether: "), "report with and without re-censoring (NICE TSD 24). The app runs both by default."),
              tags$li(strong("To whom: "), "every patient in the switching arm, not only the switchers. D* = min(C, e^psi C) uses only C and psi, never the switch time."),
              tags$li(strong("On what: "), "administrative censoring times only, C = data cut-off minus randomization (+1), for every patient, including those with events."))),
          div(h6("The interval", help_icon("interval")),
            tags$ul(class = "small",
              tags$li("An interval that treats psi, the acceleration factor or the weights as known is too narrow."),
              tags$li("The ITT-anchored interval (ITT p-value preserved) is valid only when the ITT test, the g-estimation test and the final model are the same statistic; re-censoring breaks this."),
              tags$li("Bootstrap the whole procedure, with a fixed seed, and report failed replicates. Use the same strata as the ITT analysis in every step."))),
          div(h6("The secondary baseline (two-stage)", help_icon("secondary_baseline")),
            tags$ul(class = "small",
              tags$li("State which date: radiographic progression, the confirming assessment, or the switch decision."),
              tags$li("trtswitch uses the switch date for patients who switch with no progression recorded, or before it; take their covariates at that date too."),
              tags$li("Covariates at or before it; switching soon after it (trtswitch rescales from the secondary baseline, so the gap counts as treated); enough non-switchers.")))),
        p(class = "small mb-0", "Analyses for a deliverable should be run from the exported script, in a qualified environment, with the versions and the seed recorded.")),
      accordion_panel("Glossary", icon = bsicons::bs_icon("book"), glossary_ui()),
      accordion_panel("How the numbers are checked", icon = bsicons::bs_icon("shield-check"), validationUI(validation_id)),
      accordion_panel("References", icon = bsicons::bs_icon("journal-text"),
        lapply(names(REFERENCES), function(g) tagList(h6(g), tags$ol(class = "small", lapply(REFERENCES[[g]], tags$li))))),
      accordion_panel("About, citation and running the app on your computer", icon = bsicons::bs_icon("info-circle"),
        p(class = "small", "A front end for the ", a("trtswitch", href = "https://kaifenglu.github.io/trtswitch/", target = "_blank"),
          " R package (CRAN), developed and maintained by Kaifeng Lu within the ASA Biopharmaceutical Section (BIOP) Treatment Switch Software Subteam, co-led by Kaifeng Lu and Ray Lin."),
        p(class = "small mb-1", strong("Cite trtswitch: ")), p(class = "small", cite_text()),
        h6("Online version"),
        p(class = "small", a(APP_URL, href = APP_URL, target = "_blank"), ". Uploaded files stay in your session on the server and are deleted when it ends."),
        h6("Run the app on your computer"),
        p(class = "small mb-1", "Your data then stay on your computer. In R 4.6 or later:"),
        tags$pre(class = "small", 'install.packages("pak")\npak::pak("JinchengZ/trtswitchExplorer")\ntrtswitchExplorer::run_app()'),
        h6("Feedback"),
        p(class = "small", "Bug reports and suggestions are welcome as ", a("GitHub issues", href = FEEDBACK_URL, target = "_blank"), "."),
        p(class = "small text-muted mb-0", sprintf("trtswitch %s, %s. For exploration and teaching; every result can be reproduced from the exported script.",
                                                  utils::packageVersion("trtswitch"), R.version.string)))))
}

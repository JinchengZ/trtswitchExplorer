# Guide tab: how to choose and apply a method, references, how to cite, and
# how to run the app on your own computer.

# the public version on Posit Connect Cloud (bundled data only)
APP_URL <- "https://01a29ff4-3a53-7fbc-4155-1ec08bfd3fcb.share.connect.posit.cloud/"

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

guideUI <- function() {
  layout_columns(
    col_widths = c(6, 6),
    card(card_header("Choose a method: four groups of questions"),
      p(class = "small", "The SAP planner asks them one by one and says which methods fit. In short:"),
      tags$ol(class = "small",
        tags$li(strong("Estimand and role. "), "What do patients switch to, and in which arms? The adjusted analysis answers a hypothetical question and is supplementary to ITT."),
        tags$li(strong("Switching pattern. "), "Only after a defined event, usually progression, or at any time? Soon after it, or after a delay? What share switches?"),
        tags$li(strong("Data. "), "Switch dates; covariates at the event that allows switching; covariates measured repeatedly until the switch."),
        tags$li(strong("Assumptions. "), "A common treatment effect (RPSFTM, IPE); no unmeasured confounding of the switching decision (two-stage, IPCW, MSM).")),
      p(class = "small", "Report two adjustments that rest on different assumptions beside ITT: agreement is reassuring, and disagreement shows which assumption to check."),
      tags$table(class = "table table-sm small",
        tags$thead(tags$tr(tags$th("Method"), tags$th("Function"), tags$th("Data"), tags$th("Rests on"))),
        tags$tbody(lapply(names(METHODS), function(k) {
          m <- METHODS[[k]]
          tags$tr(tags$td(m$label), tags$td(code(paste0(m$fn, "()"))),
                  tags$td(if (m$format == "subject") "one row per patient" else "counting process"),
                  tags$td(m$assumption))
        })))),
    card(card_header("Apply it: the steps that change the result"),
      h6("Re-censoring: three decisions", help_icon("recensoring")),
      tags$ul(class = "small",
        tags$li(strong("Whether: "), "report with and without re-censoring (NICE TSD 24). The app runs both by default."),
        tags$li(strong("To whom: "), "every patient in the switching arm, not only the switchers. D* = min(C, e^psi C) uses only C and psi, never the switch time."),
        tags$li(strong("On what: "), "administrative censoring times only, C = data cut-off minus randomization (+1), for every patient, including those with events.")),
      h6("The interval", help_icon("interval")),
      tags$ul(class = "small",
        tags$li("An interval that treats psi, the acceleration factor or the weights as known is too narrow."),
        tags$li("The ITT-anchored interval (ITT p-value preserved) is valid only when the ITT test, the g-estimation test and the final model are the same statistic; re-censoring breaks this."),
        tags$li("Bootstrap the whole procedure, with a fixed seed, and report failed replicates. Use the same strata as the ITT analysis in every step.")),
      h6("Two-stage: the secondary baseline is a definition", help_icon("secondary_baseline")),
      tags$ul(class = "small",
        tags$li("State which date: radiographic progression, the confirming assessment, or the switch decision."),
        tags$li("Covariates at or before it; switching soon after it (trtswitch rescales from progression, so the gap counts as treated); enough non-switchers.")),
      h6("Deliver"),
      p(class = "small", "The R code tab gives a script that reproduces the run. Analyses for a deliverable should be run from a script, in a qualified environment, with the version and seed recorded.")),
    card(card_header("References"),
      lapply(names(REFERENCES), function(g) tagList(h6(g), tags$ol(class = "small", lapply(REFERENCES[[g]], tags$li))))),
    card(card_header("About and how to cite"),
      p(class = "small", "A front end for the ", a("trtswitch", href = "https://kaifenglu.github.io/trtswitch/", target = "_blank"),
        " R package (CRAN), developed and maintained by Kaifeng Lu within the ASA Biopharmaceutical Section (BIOP) Treatment Switch Software Subteam, co-led by Kaifeng Lu and Ray Lin."),
      p(class = "small mb-1", strong("Cite trtswitch: ")), p(class = "small", cite_text()),
      h6("Online version"),
      p(class = "small", "With the bundled data only: ", a(APP_URL, href = APP_URL, target = "_blank"), "."),
      h6("Run the app on your computer"),
      p(class = "small mb-1", "Your data then stay on your computer. In R 4.6 or later:"),
      tags$pre(class = "small", 'install.packages("pak")\npak::pak("JinchengZ/trtswitchExplorer")\ntrtswitchExplorer::run_app()'),
      p(class = "small text-muted mb-0", sprintf("trtswitch %s, %s. For exploration and teaching; every result can be reproduced from the exported script.",
                                                utils::packageVersion("trtswitch"), R.version.string)))
  )
}

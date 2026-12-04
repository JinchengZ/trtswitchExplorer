# Learn tab: exercises for a short course or for self-study, and a guided
# tour. Each exercise opens the app with the data and settings it needs; the
# numbers in the answers are checked by the tests (test-learn.R), so they stay
# true for the installed trtswitch.

# a request that opens an example with a method and settings
ex_open <- function(example, method, overrides = list(), also_norecensor = TRUE, autorun = TRUE) {
  pr <- EXAMPLES[[example]]$presets[[method]]
  list(example = example, method = method, autorun = autorun, go = "analysis",
       settings = list(method = method, map = pr$map, experimental = pr$experimental,
                       options = modifyList(pr$options, overrides), also_norecensor = also_norecensor))
}

EXERCISES <- list(
  list(id = "itt", title = "ITT is not the answer to the switching question", level = "Start",
    open = ex_open("sim_subject", "rpsftm"),
    todo = "The analysis runs by itself. Read the three boxes at the top of the Analysis tab, and the summary below them.",
    question = "Why is the ITT hazard ratio closer to 1 than the true hazard ratio?",
    answer = paste("86 of the 167 control patients switched to the experimental treatment and benefited from it, so the control arm survives longer than it would have without switching.",
                   "ITT (0.62) estimates the effect of the treatment policy, switching included: it stays the primary analysis, but it does not answer the hypothetical question.",
                   "RPSFTM estimates the effect had nobody switched: 0.54, close to the true 0.56.")),
  list(id = "interval", title = "Same estimate, different intervals", level = "Start",
    open = ex_open("immdef", "rpsftm", list(boot = FALSE)),
    todo = "Note the interval. Then, under Options, tick 'Bootstrap the whole procedure' (1,000 replicates, seed 314159) and run again.",
    question = "What changes, and which interval would you report?",
    answer = paste("The estimate stays 0.76. Without the bootstrap, trtswitch gives the interval that preserves the ITT p-value, 0.57 to 1.01; the bootstrap gives 0.56 to 1.02.",
                   "The ITT-anchored interval is valid only when the ITT test, the g-estimation test and the final model are the same statistic, and re-censoring breaks that.",
                   "Report the bootstrap. The Simulation lab (Re-censoring rules) shows how often each interval covers the truth.")),
  list(id = "recensor", title = "Re-censoring: whether, to whom, on what", level = "Core",
    open = ex_open("immdef", "rpsftm", list(boot = FALSE)),
    todo = "Compare the adjusted results with and without re-censoring on the Estimates tab, and read the row 'Control events lost to re-censoring'.",
    question = "How many control events does re-censoring remove, and why re-censor at all?",
    answer = paste("Re-censoring turns 27 of the 169 control events into censored observations; the hazard ratio is 0.76 with re-censoring and 0.77 without.",
                   "Without it, a switcher's shrunk counterfactual time is still followed to the end of the study, so censoring depends on prognosis.",
                   "Re-censoring every control patient at min(C, e^psi C), on administrative times C, removes that dependence. Report both.",
                   "In the Simulation lab, the other rules (switchers only, none, dropout times included) are all biased.")),
  list(id = "twostage", title = "Two-stage: the secondary baseline and the non-switchers", level = "Core",
    open = ex_open("sim_subject", "tsesimp", list(boot = FALSE)),
    todo = "Read the rows 'Progressed control patients who did not switch' and 'Time from progression to switch'.",
    question = "Why do these two numbers matter for the two-stage method?",
    answer = paste("Stage 1 compares the 86 progressed control patients who switched with the 79 who did not, adjusting for covariates at progression:",
                   "it needs enough non-switchers, and no unmeasured confounding at that time.",
                   "Switching came a median of 42 days after progression (at most 105); trtswitch rescales from progression, so the gap counts as treated.",
                   "In SHIVA01, only 17 progressed patients did not switch, and the interval is wide.")),
  list(id = "ipe", title = "When IPE does not converge", level = "Core",
    open = ex_open("vig_ipe_shilong", "ipe"),
    todo = "Read the summary and the row 'IPE convergence'.",
    question = "Is this estimate usable?",
    answer = paste("No. IPE iterates until psi equals minus the treatment coefficient of the AFT model refitted at psi.",
                   "Here psi is 0.9531 but the refit gives 0.9498: the iterations oscillate.",
                   "trtswitch does not flag it, so the app checks convergence itself and marks it as a Problem, as the ipe vignette warns.")),
  list(id = "weights", title = "IPCW: the weights drive the estimate", level = "Core",
    open = ex_open("sim_panel", "ipcw", list(boot = FALSE)),
    todo = "Open the Sensitivity tab and run the sensitivity analyses. Then look at the weight distribution on the Plots tab.",
    question = "Which setting moves the estimate most, and what does that tell you?",
    answer = paste("As run 0.56; unstabilized weights 0.52; a Cox switching model 0.61; weights truncated at the 99th percentile 0.62, and at the 95th 0.79.",
                   "The largest weights (up to 11.8) belong to the patients most like those who switched. Truncating them makes the weighted control arm stand less for the switchers,",
                   "and the estimate moves toward, and here past, ITT. Pre-specify the weight model and any truncation, and report the weight distribution.")),
  list(id = "compare", title = "Six methods, one trial", level = "Core",
    open = list(tab = "compare"),
    todo = "Choose the tsegestsim trial and press Compare.",
    question = "Do the methods agree here, and why might they not on real data?",
    answer = paste("On this simulated trial all six land between about 0.54 and 0.57, beside the true 0.56, because the simulation satisfies their assumptions.",
                   "On real data they rest on different assumptions: a common treatment effect for RPSFTM and IPE, no unmeasured confounding for the others.",
                   "Agreement is reassuring, and disagreement shows which assumption to check.")),
  list(id = "adam", title = "From ADaM to an analysis", level = "Practice",
    open = list(source = "adam", go = "data"),
    todo = "Build the counting-process data from the bundled adsl and adtdc. Read 'What these data support', then open IPCW.",
    question = "Why does the IPCW preset adjust for switching in both arms?",
    answer = paste("The crossover date is recorded in both arms: 121 of 205 patients on Active and 151 of 207 on Placebo switched.",
                   "So swtrt_control_only is FALSE, and both arms are weighted.")),
  list(id = "simulate", title = "When do the methods fail?", level = "Practice",
    open = list(tab = "simlab"),
    todo = "In Repeated trials, run 50 trials with the defaults. Then set the switching propensity to 3 and run again.",
    question = "What happens to ITT, and to the spread of the observational methods?",
    answer = paste("With more switching, ITT moves further toward 1.",
                   "The two-stage and weighting methods have fewer non-switchers to learn from, so their estimates spread more;",
                   "RPSFTM, which identifies the effect from randomization, copes with a high share of switching, provided its common treatment effect holds.")))

TOUR_STEPS <- list(
  list(tab = "intro", title = "Start here", text = "Four ways in: a one-click example, your own data, a method, or the comparison of the six methods."),
  list(tab = "data", title = "1. Data", text = "Choose an example, upload a file, or build counting-process data from ADaM. 'What these data support' says which methods fit, and 'Prepare the data' derives rx, the censoring time and one row per patient."),
  list(tab = "analysis", title = "2. Analysis", text = "Map the columns (checked as you map), set the options, and run. You get a plain-language summary, a before/after plot, OK/Check/Problem flags, the TSD 24 items, sensitivity analyses, a report and the R script."),
  list(tab = "compare", title = "3. Compare methods", text = "The applicable methods on one trial, side by side, on a bundled trial or on your data."),
  list(tab = "simlab", title = "Simulation lab", text = "Trials with a known answer: bias and coverage of each method, and trtswitch's own study of re-censoring rules."),
  list(tab = "planner", title = "SAP planner", text = "Before the data exist: which methods fit the trial, what the SAP should state, and draft wording."),
  list(tab = "learn", title = "Learn", text = "Exercises for a course or for self-study; each opens the app where it is needed."),
  list(tab = "validation", title = "Validation", text = "How the numbers are checked, and the checks themselves, run in your R session."))

learnUI <- function(id) {
  ns <- NS(id)
  lv <- c(Start = "text-bg-success", Core = "text-bg-primary", Practice = "text-bg-secondary")
  tagList(
    div(class = "d-flex flex-wrap justify-content-between align-items-center mb-3",
      div(h4(class = "mb-1", "Exercises"),
          p(class = "text-muted small mb-0", "Each exercise opens the app with the data and settings it needs. Try it, answer the question, then open the answer.")),
      actionButton(ns("tour"), "Take the 1-minute tour", icon = icon("route"), class = "btn-outline-primary")),
    do.call(layout_column_wrap, c(list(width = 1/3, fill = FALSE, heights_equal = "row"),
      lapply(seq_along(EXERCISES), function(i) {
        e <- EXERCISES[[i]]
        card(class = "h-100", fill = FALSE,
          card_header(span(class = paste("badge me-2", lv[[e$level]]), e$level), sprintf("%d. %s", i, e$title)),
          card_body(fillable = FALSE,
            p(class = "small", strong("Do: "), e$todo),
            p(class = "small", strong("Question: "), e$question),
            tags$details(class = "small mb-2", tags$summary("Show the answer"), p(class = "mt-2 mb-0", e$answer)),
            actionButton(ns(paste0("open_", e$id)), "Open in the app", icon = icon("arrow-right"), class = "btn-sm btn-primary")))
      }))),
    card(class = "mt-3", card_header("Glossary"), glossary_ui()))
}

learnServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    out <- reactiveVal(NULL)
    send <- function(r) out(c(r, list(nonce = stats::runif(1))))
    lapply(EXERCISES, function(e) observeEvent(input[[paste0("open_", e$id)]], send(e$open), ignoreInit = TRUE))

    step <- reactiveVal(0)
    show_step <- function(i) {
      s <- TOUR_STEPS[[i]]
      send(list(tab = s$tab))
      showModal(modalDialog(
        title = sprintf("%d of %d. %s", i, length(TOUR_STEPS), s$title), p(s$text), easyClose = TRUE,
        footer = tagList(
          if (i > 1) actionButton(ns("tour_back"), "Back"),
          if (i < length(TOUR_STEPS)) actionButton(ns("tour_next"), "Next", class = "btn-primary")
          else actionButton(ns("tour_end"), "Finish", class = "btn-primary"))))
    }
    start_tour <- function() { step(1); show_step(1) }
    observeEvent(input$tour, start_tour())
    observeEvent(input$tour_next, { step(step() + 1); show_step(step()) })
    observeEvent(input$tour_back, { step(step() - 1); show_step(step()) })
    observeEvent(input$tour_end, { removeModal(); step(0); send(list(tab = "intro")) })
    list(request = out, start_tour = start_tour)
  })
}

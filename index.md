# trtswitch explorer

[![R
tests](https://github.com/JinchengZ/trtswitchExplorer/actions/workflows/R-tests.yaml/badge.svg)](https://github.com/JinchengZ/trtswitchExplorer/actions/workflows/R-tests.yaml)
[![trtswitch on
CRAN](https://www.r-pkg.org/badges/version/trtswitch)](https://cran.r-project.org/package=trtswitch)

A Shiny front end for the
[trtswitch](https://kaifenglu.github.io/trtswitch/) R package: the six
treatment-switching methods (RPSFTM, IPE, simple two-stage, two-stage
with g-estimation, IPCW, MSM) on bundled examples, uploaded data or ADaM
data, with the decisions that change the result exposed as options, and
an exported R script that reproduces every number the app shows.

**Try it online:** [the app on Posit Connect
Cloud](https://jinchengz-trtswitchexplorer.share.connect.posit.cloud/),
with the bundled examples or your own data. Uploaded files go only to
your session on the Posit Connect Cloud server and are deleted when it
ends; to keep the data on your computer, run the app locally (below).

Status: version 0.3.0 (December 2026). For exploration and teaching.
Analyses for a deliverable should be run from the exported script in a
qualified environment.

## Run

R 4.6.1 or later, with trtswitch 0.2.9 or later. (The R 4.4 Windows
binary repository is stuck at trtswitch 0.2.5, whose `tsegest()` fails
with `object 'avars' not found`.)

``` r

install.packages("pak")
pak::pak("JinchengZ/trtswitchExplorer")
trtswitchExplorer::run_app()
```

or, from a copy of this repository,
`shiny::runApp("path/to/trtswitchExplorer")`.

or `Rscript run_app.R`. The folder is also an R package:
`R CMD INSTALL .`, then
[`trtswitchExplorer::run_app()`](https://jinchengz.github.io/trtswitchExplorer/reference/run_app.md).
Hosting options, settings and the privacy note are in `DEPLOY.md`.

## What the app does

The navbar follows the work: **Start here**, **1. Data**, **2.
Analysis**, **3. Compare**, and a **Learn** menu (Simulation lab,
Vignettes, Methods and references). **Feedback** opens the GitHub issues
of this repository.

0.  **Start here.** Four ways in: a one-click example (a simulated trial
    with a known answer; RPSFTM runs with the bootstrap and shows the
    result beside ITT and the truth), your own data, a method (what it
    needs, opened with an example), and the comparison of the six
    methods. How the app works in four steps, and a one-minute tour.
1.  **Data.** A bundled example, an uploaded file (csv, txt, xlsx,
    sas7bdat, xpt, rds), or ADaM: ADSL with the dates and a
    time-dependent covariate file, turned into counting-process data by
    [`trtswitch::preptdc()`](https://kaifenglu.github.io/trtswitch/reference/preptdc.html)
    (the adsl and adtdc shipped with trtswitch are bundled).
    - **What these data support**: the format detected, the screening
      questions answered where the data can answer them (switching by
      arm, a secondary baseline, covariates that change over time; the
      common treatment effect is left as a judgement), and each method
      marked Ready, Check variables or Reshape first, with the reason
      and an Analyze button.
    - **Prepare the data**: rx from the switch time (one-way and two-way
      switching); the administrative censoring time C from dates (data
      cut-off minus randomization + 1 day, in days, weeks, months or
      years); the secondary baseline at the switch for patients who
      switched without, or before, progression (the recode of the
      tsesimp vignette), then one row per patient from the intervals,
      with covariates at the secondary baseline. Each step is added to
      the data code of the script.
    - Examples: `immdef`; `tsegestsim` (seed 2000), one row per patient
      and counting-process, with the true hazard ratio (0.558);
      `shilong` (SHIVA01, two-way switching); `adam` (adsl + adtdc
      through preptdc, switching in both arms); and eight examples from
      the trtswitch vignettes.
2.  **Analysis.** Choose the method (the menu says which methods the
    data support), map the columns (checked as you map), set the
    options, and run. Runs go to background R processes, so the app
    stays responsive during a long bootstrap, and **Cancel** stops a run
    at once. Five tabs:
    - **Estimates**: a plain-language summary, a before/after plot (ITT,
      adjusted, without re-censoring, the truth), the estimates, and the
      minimum set to deliver marked OK, Check or Problem (including the
      **IPE convergence** check: the app refits the AFT model at the
      reported psi, since trtswitch reports `fail = FALSE` for the
      SHIVA01 example of the ipe vignette);
    - **Plots**: what the adjustment did to the curves, the bootstrap
      distribution, a proportional-hazards test of the adjusted
      analysis, and every plot of `plot(fit)`;
    - **Sensitivity**: the analysis as run, then with one setting
      changed at a time (the g-estimation test, the AFT distribution, a
      smaller effect in control-arm switchers, the switching model,
      stabilized or truncated weights, re-censoring), as a forest plot
      and a table;
    - **Diagnostics**: the checks before and after the run, and
      `summary(fit)` formatted (the NICE TSD 24 reporting items);
    - **Report and code**: a **methods and results text** written from
      the run (the method and its settings as trtswitch used them, the
      interval, the software versions; the ITT and adjusted hazard
      ratios, psi and the time ratio, the result without re-censoring,
      events lost to re-censoring, the weights), to copy or download as
      Word; one self-contained HTML report; the R script, which runs the
      same call with the same arguments; and the runs of the session,
      side by side or restored.
    - Settings: save the data source, method, variables and options as
      JSON, and load them again; a link
      (`?example=sim_subject&method=rpsftm&run=1`) opens an example with
      a method and runs it.
3.  **Compare.** **Compare results**: the applicable methods on one
    trial, side by side, each from its preset, with the same bootstrap
    settings: tsegestsim (all six, with the truth), SHIVA01, immdef, or
    **your data**, with the variables mapped on the Analysis tab, and
    one sentence that sums them up. **Methods at a glance**: how the six
    methods differ (approach, data, required arguments, what each rests
    on, when it fits, the sensitivity analyses the app runs).
4.  **Learn.**
    - **Simulation lab**: trials generated by trtswitch with a known
      answer: one trial with every method beside ITT and the truth;
      repeated trials with the bias, spread and coverage of each method;
      and trtswitch’s own study of re-censoring rules
      (`recensor_sim_rpsftm()`).
    - **Vignettes**: the trtswitch vignettes, with each example one
      click away.
    - **Methods and references**: the key decisions (re-censoring, the
      interval, the secondary baseline), a glossary, **how the numbers
      are checked** (the checks run in the user’s R session and
      downloadable as a dated report: RPSFTM against the rpsftm package,
      the final Cox model of every method refitted with survival, the
      vignette examples, reference values computed outside the app, the
      exported script in a clean session, and the data steps), the
      references, how to cite, and how to run the app on your computer.

Also on the Analysis tab: key or all options, every other trtswitch
argument for experts, and PNG/SVG/PDF and CSV/Word downloads; on the
Data tab, a CSV template and data dictionary for each method. A
deployment can switch uploads off, and a course mode caps the bootstrap.

## Design decisions

- **One source of truth.** `R/registry.R` defines, for each method, its
  variables, its options and the app defaults. The call the app runs and
  the script it exports are built from the same argument list
  (`build_args()`), and tests evaluate the exported scripts and compare.
- **Defaults that differ from the package.** `boot = TRUE` for every
  method (rpsftm, ipe, ipcw and msm default to `FALSE`) and a fixed seed
  (314159). Re-censoring on administrative times only.
- **Explicit treatment coding.** trtswitch reads a two-level factor in
  level order, which decides silently which arm is experimental. The app
  always passes a 0/1 column and writes the recode into the script.
- **Background runs that can be cancelled.** Jobs run in mirai daemons
  through Shiny’s ExtendedTask. trtswitch’s compiled bootstrap ignores
  an interrupt (a 1000-replicate tsegest bootstrap kept its process busy
  for about 30 s after `stop_mirai()`), so a job records the process id
  of its daemon, and Cancel ends that process and starts a replacement.
  Without mirai, or with `options(trtswitch_app.async = FALSE)`,
  everything runs in-process.
- **Data steps are code.** Every data step produces the R code that does
  the same; the code is part of the script, and the tests check that it
  rebuilds the same data.
- **`treat_modifier`.** Since trtswitch 0.2.9 it applies to the control
  arm only, so m \< 1 gives control-arm switchers a smaller treatment
  effect: the sensitivity analysis of the common treatment effect. The
  app offers it as an option and among the sensitivity analyses of
  RPSFTM and IPE.

## Structure

    app.R               runs the app from this folder (starts the background processes)
    R/app_ui.R          theme, layout, and the server that connects the tabs
    R/run_app.R         run_app(), when installed as a package
    R/registry.R        methods, variables, options, defaults
    R/datasets.R        bundled examples (defined by code) and file reading
    R/data_helpers.R    data steps: rx, C from dates, one row per patient, secondary baseline, preptdc
    R/screening.R       format detection, screening questions, method feasibility
    R/core.R            data preparation, checks, arguments, script, running, summaries
    R/async.R           background runs (mirai + ExtendedTask) and cancel
    R/analysis_extras.R app settings, key options, expert arguments, downloads, run history
    R/diagnostics.R     bootstrap distribution, proportional hazards, the survival::coxph refit
    R/sensitivity.R     one-click sensitivity analyses
    R/simlab.R          the simulation lab
    R/writeup.R         the methods and results text, and the Compare summary
    R/validation.R      the validation checks and report
    R/report.R          the self-contained HTML report
    R/settings.R        settings as JSON, links
    R/insights.R        summary sentence, before/after plot, traffic lights, IPE convergence, KM overlay
    R/summary_view.R    summary(fit) as structured HTML
    R/help_text.R       the explanations behind the (i) icons, and the glossary
    R/templates.R       data templates and dictionaries
    R/mod_*.R, guide.R  the tabs (guide.R: Methods and references, Methods at a glance)
    tests/testthat/     the tests, including browser tests (chromote)
    DEPLOY.md           the deployment plan, settings, privacy note
    dev/                the script that regenerates manifest.json
    .github/workflows/  tests and R CMD check on each push; the pkgdown site

## Tests

``` r

testthat::test_dir("tests/testthat")
```

- `test-reference.R`: the app reproduces numbers verified outside it, to
  1e-6: the six-method forest computed with independent (dplyr) data
  preparation (n_boot 1000, seed 314159), the shilong two-stage example,
  and the immdef RPSFTM result with the bootstrap.
- `test-vignettes.R`: every vignette example reproduces the vignette’s
  own fit, to 1e-8.
- `test-core.R`: the exported script reproduces the app’s result in a
  clean session; defaults; treatment recoding; checks.
- `test-screening.R`: format detection and feasibility; each data step
  reproduces the definition it replaces (rx of the rpsftm and ipe
  vignettes, C as computed by preptdc, the SHIVA01 example data, the
  adam example), and its code rebuilds the same data.
- `test-features.R`: IPE convergence, sensitivity variants (and their
  calls), the report, settings and links.
- `test-modules.R`, `test-server.R`, `test-ui.R`: the tabs driven as a
  user would: Start here, the ADaM builder and data steps, autorun,
  checks while mapping, settings, sensitivity, every preset.
- `test-async.R`: a job in a daemon returns what the in-process run
  returns, and Cancel frees a daemon stuck in a bootstrap (skipped under
  R CMD check, as it starts R processes).
- `test-writeup.R`: the methods and results text carries the numbers of
  each fit and follows the settings (bootstrap, re-censoring, the
  modifier, IPE convergence); Methods at a glance.
- `test-simlab.R`, `test-validation.R`, `test-extras.R`: the simulation
  lab (the default trial is the bundled example), the tour, the
  validation checks, the diagnostics, expert arguments, history,
  templates, settings, the public version.
- `test-e2e.R`: the app in a real browser (Chrome, or Edge on Windows):
  the one-click example shows the reference result and the methods and
  results text, Methods at a glance and the validation page render, and
  the public version has no upload. Run with `NOT_CRAN=true`.

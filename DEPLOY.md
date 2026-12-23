# Deploying trtswitch explorer

How the app is published, and the settings for running it elsewhere.

## The set-up

| Part | Where | Who sees it |
|----|----|----|
| Code | a public repository, `github.com/JinchengZ/trtswitchExplorer`, linked both ways with `github.com/kaifenglu/trtswitch` | everyone |
| Online demo | Posit Connect Cloud, deployed from the repository and republished on every push; bundled examples and uploads, with a note on where uploaded data go | everyone with the link |
| Install | `pak::pak("JinchengZ/trtswitchExplorer")`, or binaries from `jinchengz.r-universe.dev` (no build tools needed) | users, course participants |
| Documentation | a pkgdown site on GitHub Pages, `jinchengz.github.io/trtswitchExplorer` | everyone |
| Real trial data | the app run on the user’s own computer, or on an approved internal server | the study team |

The repository can move to an organization later (for example one for
the ASA Biopharmaceutical Section workstream); GitHub redirects a
transferred repository, so the links keep working.

## Steps

1.  **The repository** on GitHub: `JinchengZ/trtswitchExplorer`, public.
    Add a description (“A Shiny front end for the trtswitch R package”),
    the website (step 4), and topics: `r`, `shiny`,
    `treatment-switching`, `survival-analysis`, `causal-inference`,
    `clinical-trials`, `oncology`, `hta`, `trtswitch`.

2.  **Push the folder**:

    ``` sh
    cd C:/Users/zhoujx48/trtswitch-app
    git add .
    git commit -m "trtswitch explorer 0.2.0"
    git branch -M main
    git remote add origin https://github.com/JinchengZ/trtswitchExplorer.git
    git push -u origin main
    ```

3.  **GitHub Actions** then run by themselves: `R-tests.yaml` (the
    tests, including the browser tests, and R CMD check, on Ubuntu and
    Windows) and `pkgdown.yaml` (the site, to the `gh-pages` branch).
    Turn on GitHub Pages once: Settings, Pages, branch `gh-pages`.

4.  **Connect Cloud**: sign in at <https://connect.posit.cloud> with
    GitHub, Publish, Shiny, the repository and branch `main`, primary
    file `app.R`. Under Variables set `TRTSWITCH_APP_DAEMONS=1` (and
    `TRTSWITCH_APP_ALLOW_UPLOAD=false` for a version with the bundled
    data only). The free plan publishes public content from public
    repositories and republishes on every push. It installs the package
    versions recorded in `manifest.json`; regenerate it with
    `dev/update_manifest.R` when the app uses another package, needs a
    newer version of one, or gains a file in `R/`
    (`tests/testthat/test-deploy.R` fails when it is out of date). The
    address of the app is in `_pkgdown.yml`, the README and Methods and
    references (`APP_URL` in `R/guide.R`); also put it in the
    repository’s website field.

5.  **r-universe** (binaries for Windows, macOS and Linux): create the
    repository `JinchengZ/JinchengZ.r-universe.dev` with one file,
    `packages.json`:

    ``` json
    [{"package": "trtswitchExplorer", "url": "https://github.com/JinchengZ/trtswitchExplorer"}]
    ```

    and install the r-universe GitHub app for the account
    (<https://github.com/apps/r-universe/installations/new>). Then:
    `install.packages("trtswitchExplorer", repos = c("https://jinchengz.r-universe.dev", "https://cloud.r-project.org"))`.

6.  **Link with trtswitch**: a README section and a link in the
    navigation bar of the trtswitch site, proposed to its maintainer.

7.  **Later, if wanted**: a small `trtswitch::run_explorer()` that
    starts the app when it is installed (trtswitchExplorer in
    trtswitch’s Suggests), so users find it from the package.

## For a short course

- **Main route: local install**, one line, checked beforehand with Learn
  \> Methods and references \> How the numbers are checked (quick
  checks, 20 s). The data and the runs stay on the participant’s laptop.
- **Back-up: the online demo** in course mode
  (`TRTSWITCH_APP_COURSE_MODE=true`: at most 500 bootstrap replicates,
  200 by default). On a free plan, 30 or more participants running at
  the same time will queue; a paid plan or local installs avoid that.
- **Links for the slides**: `?example=sim_subject&method=rpsftm&run=1`
  opens an example and runs it; `?tab=compare`, `?tab=simlab`,
  `?tab=methods` open a tab.

## Settings

Options `trtswitch_app.<name>`, or environment variables
`TRTSWITCH_APP_<NAME>`:

| Name | Default | Meaning |
|----|----|----|
| `allow_upload` | `TRUE` | `FALSE`: bundled data only (public deployments) |
| `course_mode` | `FALSE` | `TRUE`: at most 500 bootstrap replicates, 200 by default; a badge in the navigation bar |
| `async` | `TRUE` | `FALSE`: every job in the app’s own R process |
| `daemons` | `2` | background R processes per app process; each runs one job at a time |
| `max_upload_mb` | `100` | largest upload, in MB |

Cancelling a run ends the background process that runs it and starts a
replacement: trtswitch’s compiled bootstrap does not respond to an
interrupt. Only the cancelled job is affected.

## Requirements

- R 4.6.1 or later, with trtswitch 0.2.9 or later. When the CRAN Windows
  binary lags behind a new release,
  `install.packages("trtswitch", repos = "https://cran.r-universe.dev")`
  gives the current one.
- trtswitch has compiled code; Linux servers install binaries from Posit
  Package Manager.
- mirai (2.0 or later) and promises for background runs; officer for
  Word downloads.
- The Vignettes tab loads MathJax from the internet.
- Shinylive (the app in the browser, without a server) is not possible
  for now: the WebAssembly build of trtswitch fails on r-universe, most
  likely because of its multithreading dependencies (RcppParallel,
  RcppThread).

## Data privacy, for a hosted app

- An uploaded file goes only to the R session that serves the app; Shiny
  keeps it in a temporary folder while the session is open and deletes
  the folder when the session ends.
- The app keeps the data in memory and sends it to its background
  processes in memory; it writes no copy to disk (downloads are written
  to a temporary file and streamed).
- Whether a server, its logs and its backups are approved for trial data
  is a separate decision. The online version accepts uploads; beside
  every upload field it says where the file goes and that users can run
  the app locally instead. `TRTSWITCH_APP_ALLOW_UPLOAD=false` removes
  the upload fields.

## Internal hosting (Posit Connect) and Docker

Posit Connect, from the app folder:

``` r

rsconnect::deployApp(appDir = ".", appFiles = c("app.R", list.files("R", full.names = TRUE)),
                     appName = "trtswitch-explorer")
```

Docker (`Dockerfile` in this folder; not yet built):

``` sh
docker build -t trtswitch-explorer .
docker run --rm -p 3838:3838 trtswitch-explorer
```

## As a package

The folder is also the R package `trtswitchExplorer` (R CMD check:
status OK). `app.R`, the notes, the workflows, `manifest.json` and
`dev/` are left out of the package build (`.Rbuildignore`).

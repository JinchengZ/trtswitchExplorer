# Run the trtswitch explorer

Starts the Shiny app: the six treatment-switching methods of the
trtswitch package on bundled examples or uploaded data, with checks,
summaries, sensitivity analyses, an HTML report and an exported R
script.

## Usage

``` r
run_app(async = TRUE, max_upload_mb = 100, ...)
```

## Arguments

- async:

  Run long analyses in background R processes (needs the mirai package).

- max_upload_mb:

  Largest file that can be uploaded, in MB.

- ...:

  Passed to
  [`shiny::shinyApp()`](https://rdrr.io/pkg/shiny/man/shinyApp.html),
  for example `options = list(port = 8765)`.

## Value

A Shiny app object; printing it runs the app.

## Examples

``` r
if (interactive()) run_app()
```

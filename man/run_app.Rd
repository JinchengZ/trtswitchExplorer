\name{run_app}
\alias{run_app}
\title{Run the trtswitch explorer}
\description{
Starts the Shiny app: the six treatment-switching methods of the trtswitch
package on bundled examples or uploaded data, with checks, summaries,
sensitivity analyses, an HTML report and an exported R script.
}
\usage{
run_app(async = TRUE, max_upload_mb = 100, ...)
}
\arguments{
\item{async}{Run long analyses in background R processes (needs the mirai package).}
\item{max_upload_mb}{Largest file that can be uploaded, in MB.}
\item{...}{Passed to \code{shiny::shinyApp()}, for example \code{options = list(port = 8765)}.}
}
\value{A Shiny app object; printing it runs the app.}
\examples{
if (interactive()) run_app()
}

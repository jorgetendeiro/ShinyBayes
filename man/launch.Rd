\name{launch}
\alias{launch}
\title{Open the ShinyBayes launcher}
\usage{
launch()
}
\value{
The address of the page, invisibly.
}
\description{
Opens a page in the web browser from which one of the apps can be chosen. Each app opens in a new browser tab. Closing a tab stops that app from running in R. The R console stays free in the meantime, so it can be used while one or more apps are running. If the launcher is already running, it is opened again rather than started twice.
}
\examples{
if (interactive()) launch()
}

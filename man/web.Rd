\name{web}
\alias{web}
\alias{web_app}
\alias{web_launcher}
\alias{web_setup}
\title{Run the apps on a web server}
\usage{
web_app(name = names(app_registry), home = NULL)

web_launcher(links = default_links())

web_setup(dir, prefix = "IntroBayes", overwrite = FALSE)
}
\arguments{
\item{name}{The app, one of \code{"bayesian-inference"}, \code{"beta-prior"}, \code{"metropolis-islands"}, \code{"metropolis-general"} and \code{"two-coins"}.}

\item{home}{Address of the launcher, for the "ShinyBayes" link at the top-left of the app. Relative addresses such as \code{"../IntroBayes/"} work wherever the server is mounted. \code{NULL} leaves the link out.}

\item{links}{Addresses of the apps, as a named character vector: names are the app names above, values are addresses (relative ones work best).}

\item{dir}{Folder served by the server, for example \code{"/srv/shiny-server"}.}

\item{prefix}{The app folders are called \code{prefix} followed by 01 to 05, and the launcher folder is called \code{prefix}.}

\item{overwrite}{If \code{FALSE}, nothing is written when a folder already has an \code{app.R} or \code{app.r}. If \code{TRUE}, such files are first renamed to \code{app.r.bak}.}
}
\value{
\code{web_app()} and \code{web_launcher()} return a Shiny app, for the server to run. \code{web_setup()} returns the folders it wrote, invisibly.
}
\description{
For a Shiny Server (or similar) that serves the apps to visitors. Users who run the apps on their own computer do not need this: they use \code{launch()} or the Addins menu.

Each app and the launcher live in a folder of their own on the server, with an \code{app.R} file that holds a single line. \code{web_setup()} writes these folders; \code{web_app()} and \code{web_launcher()} are what those files call.
}
\examples{
# In /srv/shiny-server/IntroBayes01/app.R:
#   ShinyBayes::web_app("bayesian-inference", home = "../IntroBayes/")
# In /srv/shiny-server/IntroBayes/app.R:
#   ShinyBayes::web_launcher()
}

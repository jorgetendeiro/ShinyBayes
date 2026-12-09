#' Run the apps on a web server
#'
#' For a Shiny Server (or similar) that serves the apps to visitors. Users who
#' run the apps on their own computer do not need any of this: they use
#' [launch()] or the Addins menu.
#'
#' Each app and the launcher live in a folder of their own on the server, with an
#' `app.R` file that holds a single line. `web_setup()` writes these folders;
#' `web_app()` and `web_launcher()` are what those files call.
#'
#' @param name The app, one of `"bayesian-inference"`, `"beta-prior"`,
#'   `"metropolis-islands"`, `"metropolis-general"` and `"two-coins"`.
#' @param home Address of the launcher, for the "ShinyBayes" link at the 
#' top-left of the app. Relative addresses such as `"../IntroBayes/"` work 
#' wherever the  server is mounted. `NULL` leaves the link out.
#' @param links Addresses of the apps, as a named character vector: names are the
#'   app names above, values are addresses (relative ones work best).
#' @param dir Folder served by the server, for example `"/srv/shiny-server"`.
#' @param prefix The app folders are called `prefix` followed by 01 to 05, and the
#'   launcher folder is called `prefix`.
#' @param overwrite If `FALSE`, nothing is written when a folder already has an
#'   `app.R` or `app.r`. If `TRUE`, such files are first renamed to `app.r.bak`.
#'
#' @return `web_app()` and `web_launcher()` return a Shiny app, for the server to
#'   run. `web_setup()` returns the folders it wrote, invisibly.
#' @examples
#' # In /srv/shiny-server/IntroBayes01/app.R:
#' #   ShinyBayes::web_app("bayesian-inference", home = "../IntroBayes/")
#' # In /srv/shiny-server/IntroBayes/app.R:
#' #   ShinyBayes::web_launcher()
#' @name web
NULL

#' @rdname web
#' @export
web_app <- function(name = names(app_registry), home = NULL) {
  name <- match.arg(name)
  # "" means: no link. The setting lasts as long as this R process, which on a
  # server serves this one app.
  options(shinybayes.home = if (is.null(home)) "" else home)
  shiny::shinyAppDir(system.file("apps", name, package = "ShinyBayes", mustWork = TRUE))
}

#' @rdname web
#' @export
web_launcher <- function(links = default_links()) {
  unknown <- setdiff(names(app_registry), names(links))
  if (length(unknown) > 0) {
    stop("No address given for: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  shiny::shinyApp(launcher_ui(as.list(links)), function(input, output, session) {})
}

default_links <- function(prefix = "IntroBayes") {
  stats::setNames(sprintf("../%s%02d/", prefix, seq_along(app_registry)), names(app_registry))
}

#' @rdname web
#' @export
web_setup <- function(dir, prefix = "IntroBayes", overwrite = FALSE) {
  apps <- stats::setNames(sprintf("%s%02d", prefix, seq_along(app_registry)), names(app_registry))
  home <- paste0("../", prefix, "/")

  files <- c(
    stats::setNames(
      sprintf('ShinyBayes::web_app("%s", home = "%s")\n', names(apps), home),
      file.path(dir, apps, "app.R")
    ),
    stats::setNames(
      paste0("ShinyBayes::web_launcher(c(\n",
             paste0('  "', names(apps), '" = "../', apps, '/"', collapse = ",\n"), "\n))\n"),
      file.path(dir, prefix, "app.R")
    )
  )

  # Do not write anything if there would be a clash, unless asked to
  existing <- unlist(lapply(dirname(names(files)), function(d) {
    list.files(d, pattern = "^app\\.[rR]$", full.names = TRUE)
  }))
  if (length(existing) > 0 && !overwrite) {
    stop("Already there (use overwrite = TRUE to keep copies as app.r.bak):\n  ",
         paste(existing, collapse = "\n  "), call. = FALSE)
  }

  for (file in names(files)) {
    dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
    for (old in list.files(dirname(file), pattern = "^app\\.[rR]$", full.names = TRUE)) {
      file.rename(old, file.path(dirname(old), "app.r.bak"))
    }
    writeLines(sub("\n$", "", files[[file]]), file)
  }

  invisible(dirname(names(files)))
}

# Run one app and block until it stops.
run_app <- function(name, port) {
  dir <- system.file("apps", name, package = "ShinyBayes", mustWork = TRUE)

  watcher <- stop_when_closed()
  on.exit(watcher$cancel(), add = TRUE)
  watcher$expect_visitor()
  old <- options(shinybayes.on_session = function(session) {
    watcher$watch(session)
    open_launcher_on_request(session)
  })
  on.exit(options(old), add = TRUE)

  shiny::runApp(dir, port = port, launch.browser = FALSE)
}

# Stops the running app when its last browser tab is closed, which ends the
# background process. Call watch() once per session. The short delay keeps the app
# alive when the page is only reloaded. expect_visitor() stops an app that no
# browser ever opens. Call cancel() once the app has stopped, so that a pending
# timer cannot stop the next app.
stop_when_closed <- function(delay = 3, patience = 300) {
  open <- 0
  visited <- FALSE
  cancelled <- FALSE

  stop_if <- function(condition, after) {
    later::later(function() {
      if (!cancelled && condition() && shiny::isRunning()) shiny::stopApp()
    }, after)
  }

  watch <- function(session) {
    open <<- open + 1
    visited <<- TRUE
    session$onSessionEnded(function() {
      open <<- open - 1
      stop_if(function() open == 0, delay)
    })
  }

  list(
    watch = watch,
    expect_visitor = function() stop_if(function() !visited, patience),
    cancel = function() cancelled <<- TRUE
  )
}

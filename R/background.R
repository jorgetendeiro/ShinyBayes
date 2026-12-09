# Start the launcher or an app and open it in the web browser.
start_background <- function(name) {
  url <- if (name == "launcher") launcher_url() else spawn(name)
  utils::browseURL(url)
  message("ShinyBayes is running at ", url, "\nClose the browser tab to stop it.")
  invisible(url)
}

# Start a separate R process, so that the console stays free, and return its
# address once it is ready. That process ends by itself when the browser tab is
# closed.
spawn <- function(name, port = httpuv::randomPort()) {
  log <- tempfile("shinybayes-", fileext = ".log")
  script <- system.file("background.R", package = "ShinyBayes", mustWork = TRUE)

  system2(
    file.path(R.home("bin"), "Rscript"),
    args = c(shQuote(script), port, name,
             shQuote(paste(.libPaths(), collapse = .Platform$path.sep))),
    stdout = FALSE, stderr = log, wait = FALSE
  )
  wait_for_port(port, log)

  paste0("http://127.0.0.1:", port)
}

wait_for_port <- function(port, log, timeout = 60) {
  deadline <- Sys.time() + timeout
  while (!port_in_use(port)) {
    if (Sys.time() > deadline) {
      details <- if (file.exists(log)) readLines(log, warn = FALSE)
      stop(paste(c("The app did not start.", utils::tail(details, 10)),
                 collapse = "\n"), call. = FALSE)
    }
    Sys.sleep(0.2)
  }
}

# What the background process does. It blocks until the app is stopped.
serve <- function(name, port) {
  if (name == "launcher") {
    watcher <- stop_when_closed()
    watcher$expect_visitor()
    save_port(port)
    shiny::runApp(launcher_app(watcher$watch), port = port,
                  launch.browser = FALSE)
  } else {
    run_app(name, port)
  }
  invisible()
}

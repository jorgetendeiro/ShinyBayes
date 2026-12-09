# There is at most one launcher at a time. It records its port in a small file, so
# that the apps, the Addins menu and launch() can all find it again.
port_file <- function() {
  file.path(tools::R_user_dir("ShinyBayes", "cache"), "launcher-port")
}

saved_port <- function() {
  if (!file.exists(port_file())) return(NULL)
  port <- suppressWarnings(as.integer(readLines(port_file(), n = 1, warn = FALSE)))
  if (length(port) == 1 && !is.na(port)) port
}

save_port <- function(port) {
  # If this fails, the only loss is that the launcher is not found again
  try({
    dir.create(dirname(port_file()), showWarnings = FALSE, recursive = TRUE)
    writeLines(as.character(port), port_file())
  }, silent = TRUE)
}

# The address of the running launcher, starting one if there is none. A new one
# takes the previous port when that is free, so that the address stays the same.
launcher_url <- function() {
  port <- saved_port()
  if (!is.null(port)) {
    if (!port_in_use(port)) return(spawn("launcher", port))
    if (is_launcher(port)) return(paste0("http://127.0.0.1:", port))
  }
  spawn("launcher")
}

port_in_use <- function(port) {
  con <- tryCatch(
    suppressWarnings(socketConnection("127.0.0.1", port, timeout = 1)),
    error = function(e) NULL
  )
  if (is.null(con)) return(FALSE)
  close(con)
  TRUE
}

# Is it our launcher that answers on this port, and not some other program?
is_launcher <- function(port) {
  # Never look for this computer through a proxy server
  old <- Sys.getenv("no_proxy", unset = NA)
  Sys.setenv(no_proxy = "127.0.0.1")
  on.exit(if (is.na(old)) Sys.unsetenv("no_proxy") else Sys.setenv(no_proxy = old))
  timeout <- options(timeout = 10)
  on.exit(options(timeout), add = TRUE)

  page <- tryCatch(
    suppressWarnings(readLines(paste0("http://127.0.0.1:", port), warn = FALSE)),
    error = function(e) character()
  )
  any(grepl("shinybayes-launcher", page, fixed = TRUE))
}

# Answer a click on "ShinyBayes" at the top of an app
open_launcher_on_request <- function(session) {
  shiny::observeEvent(session$input$shinybayes_home, {
    result <- tryCatch(list(url = launcher_url()),
                       error = function(e) list(error = conditionMessage(e)))
    session$sendCustomMessage("shinybayes-home",
                              c(list(id = session$input$shinybayes_home), result))
  })
}

#' Open the ShinyBayes launcher
#'
#' Opens a page in the web browser from which one of the apps can be chosen. 
#' Each app opens in a new browser tab. Closing a tab stops that app from 
#' running in R. The R console stays free in the meantime, so it can be used 
#' while one or more apps are running. If the launcher is already running, it 
#' is opened again rather than started twice.
#'
#' @return The address of the page, invisibly.
#' @export
#' @examples
#' if (interactive()) launch()
launch <- function() start_background("launcher")

launcher_app <- function(on_session) {
  server <- function(input, output, session) {
    on_session(session)
    shiny::observeEvent(input$open, {
      app <- input$open$app
      shiny::req(app %in% names(app_registry))
      result <- tryCatch(list(url = spawn(app)),
                         error = function(e) list(error = conditionMessage(e)))
      session$sendCustomMessage("shinybayes-open",
                                c(list(id = input$open$id), result))
    })
  }

  shiny::shinyApp(launcher_ui(), server)
}

# `links`: NULL on a computer, where the launcher starts the apps itself. On a
# server it holds the address of each app, and the cards become ordinary links.
launcher_ui <- function(links = NULL) {
  file <- function(name) {
    system.file("launcher", name, package = "ShinyBayes", mustWork = TRUE)
  }
  theme <- function(name) {
    system.file("theme", name, package = "ShinyBayes", mustWork = TRUE)
  }
  tags <- htmltools::tags

  card <- function(id, number) {
    app <- app_registry[[id]]
    # On a computer a button (the launcher starts the app); on a server a link
    element <- if (is.null(links)) {
      function(...) tags$button(type = "button", ...)
    } else {
      function(...) tags$a(href = links[[id]], target = "_blank", rel = "noopener", ...)
    }
    element(
      class = "card", `data-app` = id,
      tags$span(class = "art", htmltools::HTML(icons[[id]])),
      tags$span(class = "tag", sprintf("%02d \u00b7 %s", number, app$tag)),
      tags$span(class = "name", app$title),
      tags$span(class = "text", app$description),
      tags$span(class = "go", "Open app \u2192")
    )
  }

  htmltools::tagList(
    tags$head(
      tags$title("ShinyBayes"),
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$meta(name = "shinybayes-launcher", content = "true"),
      htmltools::includeCSS(theme("theme.css")),
      htmltools::includeCSS(file("launcher.css")),
      htmltools::includeScript(theme("theme.js"))
    ),
    htmltools::includeHTML(theme("toggle.html")),
    tags$div(class = "blob blob-1"),
    tags$div(class = "blob blob-2"),
    tags$div(class = "blob blob-3"),
    tags$main(
      tags$header(
        tags$h1(htmltools::HTML("Shiny<span>Bayes</span>")),
        tags$p("Choose an app. It runs on your own computer.")
      ),
      tags$div(class = "grid",
               unname(Map(card, names(app_registry), seq_along(app_registry)))),
      htmltools::includeHTML(theme("footer.html"))
    ),
    if (is.null(links)) tagList(
      tags$div(class = "notice", role = "alert"),
      htmltools::includeScript(file("launcher.js"))
    )
  )
}

# Building blocks shared by the apps. An app loads them with
# source("../../theme/helpers.R", local = TRUE)

app_head <- function() {
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    includeCSS("../../theme/theme.css"),
    includeCSS("../../theme/app.css"),
    includeScript("../../theme/theme.js"),
    includeScript("../../theme/home.js")
  )
}

# "ShinyBayes" at the top of an app. On a computer, a click is answered by the
# package (see home.js). On a server, the address of the launcher is set by
# web_app(); without one there is no link.
brand_link <- function() {
  home <- getOption("shinybayes.home", "#")
  label <- HTML("Shiny<span>Bayes</span>")
  if (identical(home, "")) {
    tags$div(class = "brand", label)
  } else if (identical(home, "#")) {
    tags$a(class = "brand", href = "#", title = "Open the ShinyBayes launcher", label)
  } else {
    tags$a(class = "brand", href = home, target = "_blank", rel = "noopener",
           title = "Open the ShinyBayes launcher", label)
  }
}

app_header <- function(title, subtitle) {
  tags$header(
    class = "app-header",
    brand_link(),
    tags$h1(title),
    tags$p(subtitle),
    includeHTML("../../theme/toggle.html")
  )
}

app_footer <- function() includeHTML("../../theme/footer.html")

# A group of controls in the sidebar
control_group <- function(title, ...) {
  tags$section(class = "control-group", tags$h4(title), ...)
}

# A glass card with a title, an optional colour key and extra header content
panel <- function(title, ..., dot = NULL, extra = NULL) {
  tags$section(
    class = "panel",
    tags$div(
      class = "panel-head",
      if (!is.null(dot)) tags$span(class = "dot", style = paste("background:", dot)),
      tags$h3(title),
      extra
    ),
    ...
  )
}

# Positions of the points to draw. Curves are computed on a fine grid, but fewer
# points are enough to draw them and keep the page responsive. The first and last
# positions are always kept.
thin <- function(n, points = 500) {
  unique(round(seq(1, n, length.out = min(n, points))))
}

# Common plot layout. The theme colours of text, axes and background are set in
# app.css, so that plots follow the light / dark switch without being redrawn.
style_plot <- function(p, ...) {
  p <- layout(
    p,
    margin = list(l = 55, r = 15, t = 30, b = 45),
    hovermode = FALSE,
    xaxis = list(title = "\u03b8", showgrid = FALSE, zeroline = FALSE),
    yaxis = list(title = "Density", showgrid = TRUE, zeroline = FALSE),
    ...
  )
  config(p, displaylogo = FALSE,
         modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d"))
}

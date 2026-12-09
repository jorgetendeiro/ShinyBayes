library(shiny)
library(plotly)

# 95% HDI of a beta(a, b) distribution, as a list of intervals. It is computed
# from the quantile function, because the density is infinite at 0 or 1 when a or
# b is below 1.
hdi <- function(a, b, cred_mass = 0.95) {
  rest <- 1 - cred_mass
  # Width of the interval that holds probability `mass`, starting at quantile p
  width <- function(p, mass) qbeta(p + mass, a, b) - qbeta(p, a, b)

  intervals <- if (a == 1 && b == 1) {
    # Uniform: every interval of this width qualifies; take the central one
    list(c(rest / 2, 1 - rest / 2))
  } else if (a < 1 && b < 1) {
    # U-shaped: leave out the widest interval that holds 5%, around the dip
    p <- optimize(width, c(0, cred_mass), mass = rest, maximum = TRUE,
                  tol = 1e-10)$maximum
    list(c(0, qbeta(p, a, b)), c(qbeta(p + rest, a, b), 1))
  } else if (a <= 1 && b >= 1) {
    list(c(0, qbeta(cred_mass, a, b)))  # decreasing
  } else if (b <= 1 && a >= 1) {
    list(c(qbeta(rest, a, b), 1))       # increasing
  } else {
    # One peak: the shortest interval
    p <- optimize(width, c(0, rest), mass = cred_mass, tol = 1e-10)$minimum
    list(qbeta(c(p, p + cred_mass), a, b))
  }

  lapply(intervals, round, 3)
}

# Mode of a beta(a, b) distribution; NA if there is no single mode
beta_mode <- function(a, b) {
  if (a > 1 && b > 1) {
    (a - 1) / (a + b - 2)
  } else if ((a == 1 && b == 1) || (a < 1 && b < 1)) {
    NA_real_
  } else if (a < b) {
    0
  } else {
    1
  }
}

format_hdi <- function(intervals) {
  paste(vapply(intervals, function(i) paste0("[", i[1], ", ", i[2], "]"), ""),
        collapse = " \u222a ")
}

source("../../theme/helpers.R", local = TRUE)

col_prior <- "#4c7ef3"  # same blue as the prior in the other apps
col_point <- "#e07b12"  # mean or mode

# UI
ui <- withMathJax(
  fluidPage(
    title = "Beta prior",
    app_head(),
    app_header(HTML("Specify a beta\\((a, b)\\) prior"),
               "Build a beta prior from its shape, mean, or mode."),

    sidebarLayout(
      sidebarPanel(
        control_group(
          "Parameterization",
          radioButtons("config_selection", "Choose:",
                       choices = list(
                         "Parameters \\( a \\) and \\( b \\) directly" = "shape_parameters",
                         "Mean \\(\\mu\\) and concentration \\(\\kappa\\)" = "mean_concentration",
                         "Mode \\(\\omega\\) and concentration \\(\\kappa\\)" = "mode_concentration"
                       ))
        ),

        conditionalPanel(
          condition = "input.config_selection == 'shape_parameters'",
          control_group(
            "Values",
            numericInput("alpha", "Shape parameter \\( a \\):", value = "5", ),
            numericInput("beta", "Shape parameter \\( b \\):", value = "5")
          ),
          control_group(
            "Show in plot",
            checkboxInput("show_mode", "Mode", value = FALSE),
            checkboxInput("show_hdi_shape", "95% HDI", value = FALSE)
          )
        ),

        conditionalPanel(
          condition = "input.config_selection == 'mean_concentration'",
          control_group(
            "Values",
            numericInput("mu", "Mean \\( \\mu \\):", min = 0.01, max = 0.99, value = 0.5, step = 0.01),
            numericInput("kappa", "Concentration \\( \\kappa \\):", min = 2, max = 200, value = 10, step = 1)
          ),
          control_group(
            "Show in plot",
            checkboxInput("show_mean", "Mean", value = FALSE),
            checkboxInput("show_hdi_mean", "95% HDI", value = FALSE)
          )
        ),

        conditionalPanel(
          condition = "input.config_selection == 'mode_concentration'",
          control_group(
            "Values",
            numericInput("omega", "Mode \\( \\omega \\):", min = 0.01, max = 0.99, value = 0.5, step = 0.01),
            numericInput("kappa_mode", "Concentration \\( \\kappa \\):", min = 2, max = 200, value = 10, step = 1)
          ),
          control_group(
            "Show in plot",
            checkboxInput("show_mode2", "Mode", value = FALSE),
            checkboxInput("show_hdi_mode", "95% HDI", value = FALSE)
          )
        )
      ),

      mainPanel(
        panel("Beta distribution", dot = col_prior,
              extra = uiOutput("plotBadges"),
              plotlyOutput("priorPlot", height = "300px")),
        panel("Current beta parameters", uiOutput("parameterTable")),
        panel("Summary of prior expectations", uiOutput("summaryText"))
      )
    ),
    app_footer()
  )
)

# Server
server <- function(input, output, session) {
  # Set by ShinyBayes: stops the app when its browser tab is closed
  if (is.function(on_session <- getOption("shinybayes.on_session"))) on_session(session)
  
  # Reactive for a and b values. Incomplete or impossible input stops here with a
  # message, for instance while a number is being retyped.
  a_b_values <- reactive({
    given <- function(x) length(x) == 1 && is.finite(x)

    if (input$config_selection == "shape_parameters") {
      a <- suppressWarnings(as.numeric(input$alpha))
      b <- suppressWarnings(as.numeric(input$beta))
      validate(need(given(a) && given(b) && a > 0 && b > 0,
                    "Enter values larger than 0 for a and b."))
    } else if (input$config_selection == "mean_concentration") {
      validate(need(given(input$mu) && input$mu > 0 && input$mu < 1,
                    "Enter a mean between 0 and 1."),
               need(given(input$kappa) && input$kappa > 0,
                    "Enter a concentration larger than 0."))
      a <- input$mu * input$kappa
      b <- (1 - input$mu) * input$kappa
    } else {
      validate(need(given(input$omega) && input$omega >= 0 && input$omega <= 1,
                    "Enter a mode from 0 to 1."),
               need(given(input$kappa_mode) && input$kappa_mode >= 2,
                    "Enter a concentration of at least 2."))
      a <- input$omega * (input$kappa_mode - 2) + 1
      b <- (1 - input$omega) * (input$kappa_mode - 2) + 1
    }

    list(a = a, b = b, omega = beta_mode(a, b))
  })

  # The same values for the other outputs, which stay empty on invalid input, so
  # that the message appears only once (in the plot)
  valid_values <- function() {
    vals <- tryCatch(a_b_values(), error = function(e) NULL)
    req(vals)
  }

  # Keep the fields for a and b up to date with the other parameterizations. Not
  # while they are being typed in, so that they are never overwritten.
  observe({
    req(input$config_selection != "shape_parameters")
    vals <- a_b_values()
    updateNumericInput(session, "alpha", value = round(vals$a, 4))
    updateNumericInput(session, "beta", value = round(vals$b, 4))
  })

  # The mean or mode to mark, if requested: its symbol and value
  marked_point <- reactive({
    vals <- valid_values()
    if (input$config_selection == "shape_parameters" && input$show_mode) {
      list(symbol = "\u03c9", x = vals$omega)
    } else if (input$config_selection == "mean_concentration" && input$show_mean) {
      list(symbol = "\u03bc", x = input$mu)
    } else if (input$config_selection == "mode_concentration" && input$show_mode2) {
      list(symbol = "\u03c9", x = vals$omega)
    }
  })

  hdi_shown <- reactive({
    (input$config_selection == "shape_parameters" && input$show_hdi_shape) ||
      (input$config_selection == "mean_concentration" && input$show_hdi_mean) ||
      (input$config_selection == "mode_concentration" && input$show_hdi_mode)
  })

  output$plotBadges <- renderUI({
    vals <- valid_values()
    point <- marked_point()
    badges <- list()
    if (!is.null(point)) {
      text <- if (is.na(point$x)) "No single mode" else paste(point$symbol, "=", round(point$x, 2))
      badges <- list(tags$span(class = "badge-hdi", text))
    }
    if (hdi_shown()) {
      badges <- c(badges, list(tags$span(
        class = "badge-hdi",
        paste("95% HDI:", format_hdi(hdi(vals$a, vals$b))))))
    }
    tagList(badges)
  })

  output$priorPlot <- renderPlotly({
    vals <- a_b_values()
    theta <- seq(0, 1, length.out = 2000)
    prior <- dbeta(theta, vals$a, vals$b)
    max_density <- max(prior[is.finite(prior)])
    draw <- thin(length(theta))
    draw <- draw[is.finite(prior[draw])]
    plot <- plot_ly(x = theta[draw], y = prior[draw], type = 'scatter', mode = 'lines',
                    line = list(color = col_prior, width = 3, simplify = FALSE),
                    showlegend = FALSE)

    # Mark the mean or mode
    point <- marked_point()
    if (!is.null(point) && !is.na(point$x)) {
      plot <- plot %>%
        add_segments(x = point$x, xend = point$x, y = 0, yend = max_density,
                     line = list(color = col_point, dash = 'dash', width = 2))
    }

    # Shade the HDI
    if (hdi_shown()) {
      for (interval in hdi(vals$a, vals$b)) {
        inside <- which(theta >= interval[1] & theta <= interval[2] & is.finite(prior))
        if (length(inside) == 0) next
        inside <- sort(unique(c(range(inside), intersect(draw, inside))))
        plot <- plot %>%
          add_trace(
            x = theta[inside], y = prior[inside],
            type = 'scatter', mode = 'lines',
            fill = 'tozeroy', fillcolor = 'rgba(76, 126, 243, 0.22)',
            line = list(color = col_prior, width = 3, simplify = FALSE),
            showlegend = FALSE
          ) %>%
          add_segments(x = interval[1], xend = interval[1], y = 0, yend = max_density,
                       line = list(color = col_prior, dash = 'dot', width = 2)) %>%
          add_segments(x = interval[2], xend = interval[2], y = 0, yend = max_density,
                       line = list(color = col_prior, dash = 'dot', width = 2))
      }
    }

    plot %>%
      style_plot(showlegend = FALSE) %>%
      layout(xaxis = list(range = c(-0.005, 1.005)),
             yaxis = list(rangemode = "tozero"))
  })

  output$parameterTable <- renderUI({
    vals <- valid_values()
    
    # Choose descriptions based on the selected tab
    if (input$config_selection == "shape_parameters") {
      description_a <- "\\( a \\)"
      description_b <- "\\( b \\)"
    } else if (input$config_selection == "mean_concentration") {
      description_a <- "\\( a = \\mu \\kappa \\)"
      description_b <- "\\( b = (1 - \\mu) \\kappa \\)"
    } else {
      description_a <- "\\( a = \\omega(\\kappa - 2) + 1 \\)"
      description_b <- "\\( b = (1 - \\omega)(\\kappa - 2) + 1 \\)"
    }
    
    # Display rounded values for a and b
    a_val <- paste0("\\(", round(vals$a, 2), "\\)")
    b_val <- paste0("\\(", round(vals$b, 2), "\\)")
    
    stat <- function(description, value) {
      tags$div(class = "stat",
               tags$div(class = "stat-formula", withMathJax(description)),
               tags$div(class = "stat-value", withMathJax(value)))
    }

    tags$div(class = "stats",
             stat(description_a, a_val),
             stat(description_b, b_val))
  })

  # Summary Text Output
  output$summaryText <- renderUI({
    vals <- valid_values()
    intervals <- hdi(vals$a, vals$b)
    digits <- if (vals$a == 1 && vals$b == 1) 3 else 2  # shows 0.025 and 0.975
    number <- function(x) paste0("\\(", formatC(x, digits = digits, format = "f"), "\\)")

    location <- if (vals$a == 1 && vals$b == 1) {
      "All values of the true proportion \\( \\theta \\) are equally plausible (there is no single mode)."
    } else if (vals$a < 1 && vals$b < 1) {
      "We expect that the true proportion \\( \\theta \\) is close to \\(0\\) or to \\(1\\)."
    } else {
      point <- if (input$config_selection == "mean_concentration") {
        paste0("\\( \\mu = ", formatC(input$mu, digits = 2, format = "f"), "\\)")
      } else {
        paste0("\\( \\omega = ", formatC(vals$omega, digits = 2, format = "f"), "\\)")
      }
      paste0("We expect that the true proportion \\( \\theta \\) is around ", point, ".")
    }

    ranges <- paste(
      vapply(intervals, function(i) paste("between", number(i[1]), "and", number(i[2])), ""),
      collapse = ", or "
    )
    note <- if (vals$a == 1 && vals$b == 1) " Any other interval of the same width would do as well." else ""

    tagList(
      tags$p(HTML(paste0("The beta\\((", formatC(vals$a, 2, format = "f"), "\\), \\(",
                         formatC(vals$b, 2, format = "f"), ")\\) distribution expresses our belief that, a priori:"))),
      tags$ul(
        tags$li(HTML(location)),
        tags$li(HTML(paste0("The true value lies ", ranges, ", with probability \\(95\\%\\).", note)))
      ),
      # Typeset the formulas in this new text
      withMathJax()
    )
  })
}

# Run the application 
shinyApp(ui = ui, server = server)

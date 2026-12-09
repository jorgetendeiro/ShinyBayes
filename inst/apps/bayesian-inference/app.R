library(shiny)
library(plotly)

source("../../theme/helpers.R", local = TRUE)

# Colours of the three distributions (readable on light and dark)
col_prior      <- "#4c7ef3"
col_likelihood <- "#12a58a"
col_posterior  <- "#ec5063"

# UI
ui <- withMathJax(
  fluidPage(
    title = "Bayesian inference",
    app_head(),
    app_header("Bayesian inference",
               "See how the prior and the data combine into the posterior."),

    sidebarLayout(
      sidebarPanel(
        control_group(
          "Data",
          sliderInput("N", "\\( N= \\) sample size:", min = 1, max = 200, value = 20, ticks = FALSE),
          uiOutput("x_ui")
        ),

        control_group(
          "Prior",
          selectInput("prior", "Choose prior distribution:",
                      choices = c("Beta" = "beta", "Triangle" = "triangle", "Bimodal (two weighted betas)" = "bimodal"),
                      selected = "beta"),

          conditionalPanel(
            condition = "input.prior == 'beta'",
            sliderInput("alpha_prior", "Shape parameter \\( a \\):", min = 1, max = 100, value = 1, step = 1, ticks = FALSE),
            sliderInput("beta_prior", "Shape parameter \\( b \\):", min = 1, max = 100, value = 1, step = 1, ticks = FALSE)
          ),

          conditionalPanel(
            condition = "input.prior == 'triangle'",
            sliderInput("theta0", "Shape parameter (vertex):", min = 0.01, max = 0.99, value = 0.5, step = 0.01, ticks = FALSE)
          ),

          conditionalPanel(
            condition = "input.prior == 'bimodal'",
            sliderInput("alpha1", HTML("Beta 1 &mdash; shape parameter \\( a \\):"), min = 1, max = 100, value = 5, step = 1, ticks = FALSE),
            sliderInput("beta1", HTML("Beta 1 &mdash; shape parameter \\( b \\):"), min = 1, max = 100, value = 30, step = 1, ticks = FALSE),
            sliderInput("alpha2", HTML("Beta 2 &mdash; shape parameter \\( a \\):"), min = 1, max = 100, value = 30, step = 1, ticks = FALSE),
            sliderInput("beta2", HTML("Beta 2 &mdash; shape parameter \\( b \\):"), min = 1, max = 100, value = 5, step = 1, ticks = FALSE),
            sliderInput("weight1", "Weight of first beta:", min = 0, max = 1, value = 0.5, step = 0.01, ticks = FALSE)
          )
        ),

        control_group(
          "95% highest density interval",
          checkboxInput("show_hdi", "Show 95% HDI", value = FALSE)
        ),

        control_group(
          "Plot arrangement",
          tags$div(class = "segmented",
                   radioButtons("plot_type", label = NULL, inline = TRUE,
                                choices = c("Separate", "Combine"),
                                selected = "Separate"))
        ),

        control_group(
          "Effect of sample size on posterior",
          checkboxInput("sample_size_effect",
                        HTML("Keep the ratio \\( \\frac{x}{N} \\) fixed"),
                        value = FALSE)
        )
      ),

      mainPanel(
        conditionalPanel(
          condition = "input.plot_type == 'Separate'",
          panel("Prior distribution", dot = col_prior,
                plotlyOutput("priorPlot", height = "230px")),
          panel("Likelihood (scaled to area 1)", dot = col_likelihood,
                plotlyOutput("likelihoodPlot", height = "230px")),
          panel("Posterior distribution", dot = col_posterior,
                extra = uiOutput("hdiBadge"),
                plotlyOutput("posteriorPlot", height = "230px"))
        ),
        conditionalPanel(
          condition = "input.plot_type == 'Combine'",
          panel("Prior, likelihood, and posterior",
                extra = uiOutput("hdiBadgeCombined"),
                plotlyOutput("combinedPlot", height = "460px"))
        ),
        panel(HTML("Posterior distribution &mdash; Summary"),
              uiOutput("summaryTable"))
      )
    ),
    app_footer()
  )
)

# Server
server <- function(input, output, session) {
  # Set by ShinyBayes: stops the app when its browser tab is closed
  if (is.function(on_session <- getOption("shinybayes.on_session"))) on_session(session)
  
  ratio <- NULL  # x / N, stored per session while the ratio is kept fixed
  
  # Store the ratio initially when "Keep the ratio x/N fixed" is checked
  observeEvent(input$sample_size_effect, {
    if (input$sample_size_effect) {
      ratio <<- ifelse(is.null(input$x), 0, input$x / input$N)
    }
  })
  
  # Observe changes in N to ensure x <= N and update x to maintain x/N ratio when required
  observeEvent(input$N, {
    req(input$x)  # Ensure x is initialized
    
    if (input$sample_size_effect && !is.null(ratio)) {
      # Calculate new x based on the current x/N ratio
      new_x <- round(input$N * ratio)
      new_x <- min(new_x, input$N)  # Ensure x does not exceed N
      updateSliderInput(session, "x", value = new_x)
    } else if (input$x > input$N) {
      # If x/N ratio is not fixed, simply limit x to be <= N
      updateSliderInput(session, "x", value = input$N)
    }
  })
  
  # Observe changes in x to update N to maintain x/N ratio when required
  observeEvent(input$x, {
    if (input$sample_size_effect && !is.null(ratio) && ratio > 0) {
      # Calculate new N based on the current x / N ratio
      new_N <- max(1, round(input$x / ratio))
      updateSliderInput(session, "N", value = new_N)
    }
  })
  
  # Dynamic UI for x, ensuring its max value is constrained by N
  output$x_ui <- renderUI({
    tagList(
      sliderInput("x", HTML("\\( x= \\) number of successes:"), 
                  min = 0, max = input$N, value = ifelse(is.null(input$x), input$N / 2, min(input$x, input$N)), step = 1, ticks = FALSE),
      # Force MathJax to render LaTeX
      tags$script("MathJax.Hub.Queue(['Typeset', MathJax.Hub]);")
    )
  })
  
  triangle_density <- function(theta, theta0) {
    ifelse(theta <= theta0, 2 / theta0 * theta, 2 * (1 - theta) / (1 - theta0))
  }

  bimodal_density <- function(theta, alpha1, beta1, alpha2, beta2, weight1) {
    weight1 * dbeta(theta, alpha1, beta1) + (1 - weight1) * dbeta(theta, alpha2, beta2)
  }

  # Helper function to calculate 95% HDI for a posterior distribution
  hdi <- function(theta, posterior, cred_mass = 0.95) {
    # Sort theta by descending posterior density
    sorted_indices <- order(-posterior)
    sorted_theta <- theta[sorted_indices]
    sorted_posterior <- posterior[sorted_indices]

    # Calculate cumulative probability
    cumulative <- cumsum(sorted_posterior) * (theta[2] - theta[1])

    # Find the cutoff where the cumulative probability reaches the credible mass
    cutoff <- which(cumulative >= cred_mass)[1]

    # Get the indices for the HDI interval(s)
    hdi_theta <- sorted_theta[1:cutoff]

    # Sort HDI values back in order to find contiguous regions
    hdi_theta <- sort(hdi_theta)

    # Identify contiguous intervals
    gap_indices <- which(diff(hdi_theta) > (theta[2] - theta[1]) * 1.5)  # Adjust threshold if needed
    intervals <- list()

    if (length(gap_indices) > 0) {
      # Split into disjoint intervals based on gaps
      start_indices <- c(1, gap_indices + 1)
      end_indices <- c(gap_indices, length(hdi_theta))
      for (i in seq_along(start_indices)) {
        intervals[[i]] <- c(round(min(hdi_theta[start_indices[i]:end_indices[i]]), 3),
                            round(max(hdi_theta[start_indices[i]:end_indices[i]]), 3))
      }
    } else {
      # Single interval case
      intervals[[1]] <- c(round(min(hdi_theta), 3), round(max(hdi_theta), 3))
    }

    return(intervals)
  }

  posterior_summary <- reactive({
    theta <- seq(0, 1, length.out = 1000)
    x_val <- ifelse(is.null(input$x), 0, input$x)

    # Compute the posterior distribution based on the selected prior
    if (input$prior == "beta") {
      alpha_post <- input$alpha_prior + x_val
      beta_post <- input$beta_prior + input$N - x_val
      posterior <- dbeta(theta, alpha_post, beta_post)
      mean_post <- alpha_post / (alpha_post + beta_post)
      sd_post <- sqrt((alpha_post * beta_post) / ((alpha_post + beta_post)^2 * (alpha_post + beta_post + 1)))
    } else if (input$prior == "triangle") {
      prior <- triangle_density(theta, input$theta0)
      likelihood <- dbinom(x_val, input$N, theta)
      posterior <- prior * likelihood / sum((theta[2] - theta[1]) * prior * likelihood)
      mean_post <- sum(theta * posterior) / sum(posterior)
      sd_post <- sqrt(sum((theta - mean_post)^2 * posterior) / sum(posterior))
    } else if (input$prior == "bimodal") {
      prior <- bimodal_density(theta, input$alpha1, input$beta1, input$alpha2, input$beta2, input$weight1)
      likelihood <- dbinom(x_val, input$N, theta)
      posterior <- prior * likelihood / sum((theta[2] - theta[1]) * prior * likelihood)
      mean_post <- sum(theta * posterior) / sum(posterior)
      sd_post <- sqrt(sum((theta - mean_post)^2 * posterior) / sum(posterior))
    }

    # Calculate the 95% HDI
    hdi_intervals <- hdi(theta, posterior)
    hdi_text <- paste(sapply(hdi_intervals, function(interval) paste("[", interval[1], ", ", interval[2], "]", sep = "")), collapse = ", ")

    list(mean = mean_post, sd = sd_post, hdi = hdi_text)
  })

  output$summaryTable <- renderUI({
    stats <- posterior_summary()
    stat <- function(label, value) {
      tags$div(class = "stat",
               tags$div(class = "stat-label", label),
               tags$div(class = "stat-value", value))
    }
    tags$div(
      class = "stats",
      stat("Mean", round(stats$mean, 3)),
      stat("Standard deviation", round(stats$sd, 3)),
      stat("95% HDI", stats$hdi)
    )
  })

  hdi_badge <- function() {
    renderUI({
      req(input$show_hdi)
      tags$span(class = "badge-hdi", paste("95% HDI:", posterior_summary()$hdi))
    })
  }
  output$hdiBadge <- hdi_badge()
  output$hdiBadgeCombined <- hdi_badge()

  output$priorPlot <- renderPlotly({
    theta <- seq(0, 1, length.out = 1000)
    draw <- thin(length(theta))
    if (input$prior == "beta") {
      prior <- dbeta(theta, input$alpha_prior, input$beta_prior)
    } else if (input$prior == "triangle") {
      prior <- triangle_density(theta, input$theta0)
    } else if (input$prior == "bimodal") {
      prior <- bimodal_density(theta, input$alpha1, input$beta1, input$alpha2, input$beta2, input$weight1)
    }

    plot_ly(x = theta[draw], y = prior[draw], type = 'scatter', mode = 'lines',
            line = list(color = col_prior, width = 3, simplify = FALSE), name = "Prior") %>%
      style_plot()
  })

  output$likelihoodPlot <- renderPlotly({
    req(input$N, input$x)  # Ensure `N` and `x` are initialized
    
    # Only proceed with the plot if x <= N
    if (input$x <= input$N) {
      theta <- seq(0, 1, length.out = 1000)
      draw <- thin(length(theta))
      likelihood <- dbinom(input$x, input$N, theta) / sum((theta[2] - theta[1]) * dbinom(input$x, input$N, theta))
      
      plot_ly(x = theta[draw], y = likelihood[draw], type = 'scatter', mode = 'lines',
              line = list(color = col_likelihood, width = 3, simplify = FALSE), name = "Likelihood") %>%
        style_plot()
    } else {
      # Return an empty plot or a placeholder message if x > N
      plot_ly() %>% layout(title = "Adjust sliders: x cannot exceed N")
    }
  })
  

  output$posteriorPlot <- renderPlotly({
    theta <- seq(0, 1, length.out = 1000)
    draw <- thin(length(theta))
    x_val <- ifelse(is.null(input$x), 0, input$x)
    
    # Only proceed with the posterior calculation if x <= N
    if (x_val <= input$N) {
      if (input$prior == "beta") {
        alpha_post <- input$alpha_prior + x_val
        beta_post <- input$beta_prior + input$N - x_val
        posterior <- dbeta(theta, alpha_post, beta_post)
      } else if (input$prior == "triangle") {
        prior <- triangle_density(theta, input$theta0)
        likelihood <- dbinom(x_val, input$N, theta)
        posterior <- prior * likelihood / sum((theta[2] - theta[1]) * prior * likelihood)
      } else if (input$prior == "bimodal") {
        prior <- bimodal_density(theta, input$alpha1, input$beta1, input$alpha2, input$beta2, input$weight1)
        likelihood <- dbinom(x_val, input$N, theta)
        posterior <- prior * likelihood / sum((theta[2] - theta[1]) * prior * likelihood)
      }
      
      # Initialize the base plot for the posterior
      p <- plot_ly(x = theta[draw], y = posterior[draw], type = 'scatter', mode = 'lines',
                   line = list(color = col_posterior, width = 3, simplify = FALSE), name = "Posterior",
                   showlegend = FALSE) %>%
        style_plot()
      
      # Calculate HDI if checkbox is checked
      if (input$show_hdi) {
        hdi_intervals <- hdi(theta, posterior)
        # Add shaded regions for each HDI interval
        for (interval in hdi_intervals) {
          interval <- unlist(interval)
          hdi_indices <- which(theta >= interval[1] & theta <= interval[2])
          hdi_indices <- sort(unique(c(range(hdi_indices), intersect(draw, hdi_indices))))
          hdi_theta <- theta[hdi_indices]
          hdi_posterior <- posterior[hdi_indices]
          
          p <- p %>%
            add_trace(
              x = c(hdi_theta, rev(hdi_theta)),
              y = c(hdi_posterior, rep(0, length(hdi_posterior))),
              fill = "toself",
              fillcolor = 'rgba(236, 80, 99, 0.25)',  # Light red shading
              line = list(width = 0),
              showlegend = FALSE,
              hoverinfo = 'skip',
              type = 'scatter',
              mode = 'lines'
            )
        }
      }
    } else {
      # Return an empty plot or placeholder message if x > N
      p <- plot_ly() %>% layout(title = "Adjust sliders: x cannot exceed N")
    }
    
    p
  })

  output$combinedPlot <- renderPlotly({
    theta <- seq(0, 1, length.out = 1000)
    draw <- thin(length(theta))
    x_val <- ifelse(is.null(input$x), 0, input$x)
    
    # Only proceed if x <= N
    if (x_val <= input$N) {
      if (input$prior == "beta") {
        prior <- dbeta(theta, input$alpha_prior, input$beta_prior)
        likelihood <- dbinom(x_val, input$N, theta) / sum((theta[2] - theta[1]) * dbinom(x_val, input$N, theta))
        alpha_post <- input$alpha_prior + x_val
        beta_post <- input$beta_prior + input$N - x_val
        posterior <- dbeta(theta, alpha_post, beta_post)
      } else if (input$prior == "triangle") {
        prior <- triangle_density(theta, input$theta0)
        likelihood <- dbinom(x_val, input$N, theta) / sum((theta[2] - theta[1]) * dbinom(x_val, input$N, theta))
        posterior <- prior * likelihood / sum((theta[2] - theta[1]) * prior * likelihood)
      } else if (input$prior == "bimodal") {
        prior <- bimodal_density(theta, input$alpha1, input$beta1, input$alpha2, input$beta2, input$weight1)
        likelihood <- dbinom(x_val, input$N, theta) / sum((theta[2] - theta[1]) * dbinom(x_val, input$N, theta))
        posterior <- prior * likelihood / sum((theta[2] - theta[1]) * prior * likelihood)
      }
      
      # Initialize the base plot for the combined view
      p <- plot_ly() %>%
        add_lines(x = theta[draw], y = prior[draw], name = "Prior", line = list(color = col_prior, width = 3, simplify = FALSE)) %>%
        add_lines(x = theta[draw], y = likelihood[draw], name = "Likelihood", line = list(color = col_likelihood, width = 3, simplify = FALSE)) %>%
        add_lines(x = theta[draw], y = posterior[draw], name = "Posterior", line = list(color = col_posterior, width = 3, simplify = FALSE)) %>%
        style_plot(legend = list(orientation = "h", x = 0, y = 1.1,
                                 bgcolor = "rgba(0,0,0,0)"))
      
      # Calculate and add shaded HDI regions if checkbox is checked
      if (input$show_hdi) {
        hdi_intervals <- hdi(theta, posterior)
        # Add shaded regions for each HDI interval
        for (interval in hdi_intervals) {
          interval <- unlist(interval)
          hdi_indices <- which(theta >= interval[1] & theta <= interval[2])
          hdi_indices <- sort(unique(c(range(hdi_indices), intersect(draw, hdi_indices))))
          hdi_theta <- theta[hdi_indices]
          hdi_posterior <- posterior[hdi_indices]
          
          p <- p %>%
            add_trace(
              x = c(hdi_theta, rev(hdi_theta)),
              y = c(hdi_posterior, rep(0, length(hdi_posterior))),
              fill = "toself",
              fillcolor = 'rgba(236, 80, 99, 0.25)',  # Light red shading
              line = list(width = 0),
              showlegend = FALSE,
              hoverinfo = 'skip',
              type = 'scatter',
              mode = 'lines'
            )
        }
      }
    } else {
      # Return an empty plot or placeholder message if x > N
      p <- plot_ly() %>% layout(title = "Adjust sliders: x cannot exceed N")
    }
    
    p
  })
  
}

# Run the application 
shinyApp(ui = ui, server = server)

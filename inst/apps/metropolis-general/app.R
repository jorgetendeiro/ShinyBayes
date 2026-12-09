library(shiny)
library(plotly)

source("../../theme/helpers.R", local = TRUE)

# Colours (readable on light and dark)
col_posterior <- "#ec5063"  # same red as the posterior in the other apps
col_samples   <- "#e07b12"

ui <- withMathJax(
  fluidPage(
    title = "Metropolis: sampling a posterior",
    app_head(),
    app_header(HTML("Metropolis algorithm &mdash; General"),
               "Explore how the proposal SD and chain length affect the samples."),

    sidebarLayout(
      sidebarPanel(
        control_group(
          "Data",
          sliderInput("N", "\\( N= \\) sample size:", min = 1, max = 200, value = 20, ticks = FALSE),
          uiOutput("x_ui")
        ),

        control_group(
          "Prior",
          sliderInput("alpha_prior", "Shape parameter \\( a \\):", min = 1, max = 100, value = 5, step = 1, ticks = FALSE),
          sliderInput("beta_prior", "Shape parameter \\( b \\):", min = 1, max = 100, value = 5, step = 1, ticks = FALSE)
        ),

        control_group(
          "Number of steps",
          selectInput("metropolis_steps", label = NULL,
                      choices = setNames(c(seq(100, 900, 100), seq(1000, 50000, 1000), 100000),
                                         c(seq(100, 900, 100), seq(1000, 50000, 1000), "100000")),
                      selected = 1000)
        ),

        control_group(
          HTML("Proposal distribution &mdash; SD"),
          selectInput("proposal_sd", label = NULL,
                      choices = c(seq(0.01, 0.09, 0.01), seq(0.1, 0.9, 0.1), seq(1, 10, 0.5)),
                      selected = 0.5)
        ),

        control_group(
          "Sampler",
          # Run button — sampler only runs when clicked
          actionButton("run", "Run sampler", class = "btn-primary btn-block")
        )
      ),

      mainPanel(
        panel("Posterior and Metropolis samples", dot = col_posterior,
              extra = uiOutput("posteriorBadge"),
              plotlyOutput("combinedPlot", height = "380px"),
              sliderInput("bin_slider", "Histogram bins:", width = "100%",
                          ticks = FALSE, min = 10, max = 100, value = 30, step = 1)),
        panel("Trace plot (last 100 steps)", dot = col_samples,
              extra = uiOutput("traceBadges"),
              plotlyOutput("tracePlot", height = "300px"))
      )
    ),
    app_footer()
  )
)

server <- function(input, output, session) {
  # Set by ShinyBayes: stops the app when its browser tab is closed
  if (is.function(on_session <- getOption("shinybayes.on_session"))) on_session(session)
  
  # Ensure metropolis_steps initializes correctly
  observe({
    updateSelectInput(session, "metropolis_steps", selected = 1000)
  })
  
  # Dynamic UI for x slider, ensuring its max value is constrained by N
  output$x_ui <- renderUI({
    tagList(
      sliderInput("x", 
                  label = HTML("\\( z= \\) number of successes:"), 
                  min = 0, 
                  max = input$N, 
                  value = ifelse(is.null(input$x), input$N / 2, min(input$x, input$N)), 
                  step = 1, 
                  ticks = FALSE), 
      # Force MathJax to render LaTeX
      tags$script("MathJax.Hub.Queue(['Typeset', MathJax.Hub]);")
    )
  })
  
  # Observe changes in x_ui to re-trigger MathJax rendering
  observe({
    input$N  # React to changes in `N` which updates `x_ui`
    session$sendCustomMessage(type = 'mathjax-queue', message = list())
  })
  
  # Sampler only runs when "Run sampler" is clicked.
  # isolate() prevents any slider from triggering a rerun automatically.
  metropolis_samples <- eventReactive(input$run, {
    steps <- isolate(as.numeric(input$metropolis_steps))  # Convert steps to numeric
    req(!is.na(steps) && steps > 0)  # Ensure valid numeric value for steps
    
    proposal_sd  <- isolate(as.numeric(input$proposal_sd))
    alpha_post   <- isolate(input$alpha_prior) + isolate(input$x)
    beta_post    <- isolate(input$beta_prior)  + isolate(input$N) - isolate(input$x)
    
    samples        <- numeric(steps)
    current_value  <- 0.5  # Starting value in the range [0, 1]
    accepted_moves <- 0    # Counter for accepted moves
    
    for (i in 1:steps) {
      proposal <- current_value + rnorm(1, mean = 0, sd = proposal_sd)
      
      # Calculate acceptance probability using the posterior distribution. The
      # density is 0 outside [0, 1], so such proposals are always rejected.
      posterior_current  <- dbeta(current_value, alpha_post, beta_post)
      posterior_proposal <- dbeta(proposal,       alpha_post, beta_post)
      acceptance_prob    <- min(1, posterior_proposal / posterior_current)
      
      # Accept or reject the proposal
      if (runif(1) < acceptance_prob) {
        current_value  <- proposal
        accepted_moves <- accepted_moves + 1
      }
      
      samples[i] <- current_value
    }
    
    # Effective sample size; undefined if the chain never moved
    ess <- if (length(unique(samples)) > 1) unname(coda::effectiveSize(samples)) else NA
    
    list(samples         = samples,
         acceptance_rate = accepted_moves / steps,
         ess             = ess,
         alpha_post      = alpha_post,
         beta_post       = beta_post,
         steps           = steps)
  })
  
  # bin_slider uses debounce so dragging doesn't trigger the plot renderer
  bin_slider_d <- debounce(reactive(input$bin_slider), 400)
  
  # Shown in the plot cards until the sampler has run
  run_first <- function() {
    validate(need(input$run > 0, "Press \"Run sampler\" to start."))
  }

  output$posteriorBadge <- renderUI({
    req(input$run > 0)
    data <- metropolis_samples()
    tags$span(class = "badge-hdi",
              paste0("Posterior: Beta(", data$alpha_post, ", ", data$beta_post, ")"))
  })

  output$combinedPlot <- renderPlotly({
    run_first()
    data <- metropolis_samples()
    req(data)

    theta     <- seq(0, 1, length.out = 1000)
    posterior <- dbeta(theta, data$alpha_post, data$beta_post)
    draw      <- thin(length(theta))

    # Count the samples per bin here, so that only the bars are sent to the
    # browser instead of every sample
    limits <- range(data$samples)
    if (diff(limits) == 0) limits <- limits + c(-0.01, 0.01)
    breaks <- seq(limits[1], limits[2], length.out = bin_slider_d() + 1)
    bars   <- hist(data$samples, breaks = breaks, plot = FALSE)

    plot_ly() %>%
      add_bars(x = bars$mids, y = bars$density, width = diff(bars$breaks),
               marker = list(color = col_samples), opacity = 0.45,
               name = "Metropolis samples") %>%
      add_lines(x = theta[draw], y = posterior[draw], name = "Posterior",
                line = list(color = col_posterior, width = 3, simplify = FALSE)) %>%
      style_plot(showlegend = FALSE, bargap = 0) %>%
      layout(xaxis = list(range = c(-0.005, 1.005)),
             yaxis = list(visible = FALSE),
             margin = list(l = 15))
  })

  output$traceBadges <- renderUI({
    req(input$run > 0)
    data <- metropolis_samples()
    tagList(
      tags$span(class = "badge-hdi",
                sprintf("Acceptance rate: %.2f%%", data$acceptance_rate * 100)),
      tags$span(class = "badge-hdi",
                if (is.finite(data$ess)) {
                  sprintf("Effective sample size: %.1f", data$ess)
                } else {
                  "Effective sample size: not available (the chain never moved)"
                })
    )
  })

  # Trace plot showing the trajectory of the last 100 steps
  output$tracePlot <- renderPlotly({
    run_first()
    data <- metropolis_samples()
    req(data)

    trace_samples <- tail(data$samples, 100)
    step_indices  <- (data$steps - 99):data$steps

    plot_ly() %>%
      add_lines(x = step_indices, y = trace_samples,
                line = list(color = col_samples, width = 2, simplify = FALSE)) %>%
      style_plot(showlegend = FALSE) %>%
      layout(xaxis = list(title = "Step index", tickformat = "d"),
             yaxis = list(title = "\u03b8", range = c(0, 1), tickvals = seq(0, 1, 0.2)))
  })
}

# Run the application 
shinyApp(ui = ui, server = server)

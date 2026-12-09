library(shiny)
library(plotly)

source("../../theme/helpers.R", local = TRUE)

# Effective sample size; undefined if the chain never moved
effective_size <- function(x) {
  if (length(unique(x)) > 1) unname(coda::effectiveSize(x)) else NA
}

# Colours (readable on light and dark)
col_theta1 <- "#4c7ef3"
col_theta2 <- "#e07b12"
col_walk   <- "#12a58a"
# Density, from none (transparent) to high
density_colours <- list(c(0, "rgba(150, 190, 170, 0)"), c(0.1, "rgba(150, 190, 170, 0.6)"),
                        c(0.5, "#f5dfb2"), c(1, "#f58679"))

# Count the samples in a grid over the unit square, so that only the counts are
# sent to the browser instead of every sample. The bins are those that plotly's
# "histogram2dcontour" would choose by itself, so the picture is the same.
count_2d <- function(samples) {
  # The corners of the square, so that the grid always covers it
  samples <- rbind(samples, c(0, 0), c(1, 0), c(1, 1), c(0, 1))

  axis_bins <- function(v) {
    # Width 2 SD / n^(1/4), rounded up to 1, 2 or 5 times a power of ten
    rough <- 2 * sqrt(mean((v - mean(v))^2)) / length(v)^0.25
    base <- 10^floor(log10(rough))
    width <- base * c(2, 5, 10)[which(rough / base <= c(2, 5, 10))[1]]
    # Bins centred on multiples of the width, with an empty one beyond each end
    mids <- (-1:(round(1 / width) + 1)) * width
    index <- factor(floor(v / width + 0.5) + 2, levels = seq_along(mids))
    list(mids = mids, index = index)
  }

  x <- axis_bins(samples[, 1])
  y <- axis_bins(samples[, 2])
  list(x = x$mids, y = y$mids,
       z = unname(unclass(table(y$index, x$index))))  # rows: theta2
}

# A square contour plot of a density over (theta1, theta2)
contour_plot <- function(x, y, z) {
  plot_ly(x = x, y = y, z = z, type = "contour", ncontours = 10,
          colorscale = density_colours, showscale = FALSE,
          line = list(color = "rgba(128, 128, 128, 0.8)", width = 1)) %>%
    style_plot() %>%
    layout(xaxis = list(title = "θ1", range = c(0, 1)),
           yaxis = list(title = "θ2", range = c(0, 1), showgrid = FALSE))
}

ui <- withMathJax(
  fluidPage(
    title = "Two coins: Metropolis and Gibbs",
    app_head(),
    app_header("Two independent coins",
               "Compare Metropolis and Gibbs sampling on a posterior with two parameters."),

    sidebarLayout(
      sidebarPanel(
        control_group(
          "Data for Coin 1",
          fluidRow(
            column(6, sliderInput("N1", "\\( N_1= \\) number of tosses:", min = 1, max = 200, value = 20, ticks = FALSE)),
            column(6, uiOutput("z1_ui"))
          )
        ),
        control_group(
          "Data for Coin 2",
          fluidRow(
            column(6, sliderInput("N2", "\\( N_2= \\) number of tosses:", min = 1, max = 200, value = 20, ticks = FALSE)),
            column(6, uiOutput("z2_ui"))
          )
        ),
        control_group(
          HTML("Prior for \\( \\theta_1 \\) (Coin 1)"),
          fluidRow(
            column(6, sliderInput("a1", "Shape parameter \\( a_1 \\):", min = 1, max = 100, value = 5, step = 1, ticks = FALSE)),
            column(6, sliderInput("b1", "Shape parameter \\( b_1 \\):", min = 1, max = 100, value = 5, step = 1, ticks = FALSE))
          )
        ),
        control_group(
          HTML("Prior for \\( \\theta_2 \\) (Coin 2)"),
          fluidRow(
            column(6, sliderInput("a2", "Shape parameter \\( a_2 \\):", min = 1, max = 100, value = 5, step = 1, ticks = FALSE)),
            column(6, sliderInput("b2", "Shape parameter \\( b_2 \\):", min = 1, max = 100, value = 5, step = 1, ticks = FALSE))
          )
        ),

        control_group(
          "MCMC algorithm",
          selectInput("mcmc_algorithm", label = NULL,
                      choices = c("Metropolis" = "metropolis", "Gibbs sampling" = "gibbs"),
                      selected = "metropolis"),
          conditionalPanel(
            condition = "input.mcmc_algorithm == 'gibbs'",
            tags$div(class = "segmented",
                     radioButtons("gibbs_plot_option", label = NULL, inline = TRUE,
                                  choices = c("Step by step" = "step", "Complete" = "complete"),
                                  selected = "complete"))
          )
        ),

        conditionalPanel(
          condition = "input.mcmc_algorithm == 'metropolis' || (input.mcmc_algorithm == 'gibbs' && input.gibbs_plot_option == 'complete')",
          control_group(
            "Number of steps",
            selectInput("metropolis_steps", label = NULL,
                        choices = setNames(c(seq(100, 900, 100), seq(1000, 9000, 1000), seq(10000, 50000, 10000), 100000),
                                           c(seq(100, 900, 100), seq(1000, 9000, 1000), seq(10000, 50000, 10000), "100000")),
                        selected = 1000)
          )
        ),

        conditionalPanel(
          condition = "input.mcmc_algorithm == 'metropolis'",
          control_group(
            HTML("Proposal SD for \\( \\theta_1 \\) and \\( \\theta_2 \\)"),
            sliderInput("proposal_sd", label = NULL, min = 0.01, max = 1, value = 0.1, ticks = FALSE)
          )
        ),

        control_group(
          "Sampler",
          # Hidden in step-by-step Gibbs mode (Next step handles that flow)
          conditionalPanel(
            condition = "!(input.mcmc_algorithm == 'gibbs' && input.gibbs_plot_option == 'step')",
            actionButton("run", "Run sampler", class = "btn-primary btn-block")
          ),
          conditionalPanel(
            condition = "input.mcmc_algorithm == 'gibbs' && input.gibbs_plot_option == 'step'",
            actionButton("next_step", "Next step", class = "btn-primary btn-block")
          )
        )
      ),

      mainPanel(
        conditionalPanel(
          condition = "input.mcmc_algorithm == 'gibbs' && input.gibbs_plot_option == 'step'",
          panel("Step-by-step Gibbs sampling", dot = col_walk,
                plotlyOutput("stepPlot", height = "420px"))
        ),
        conditionalPanel(
          condition = "(input.mcmc_algorithm == 'gibbs' && input.gibbs_plot_option == 'complete') || input.mcmc_algorithm == 'metropolis'",
          fluidRow(
            column(6, panel("MCMC approximation",
                            extra = uiOutput("samplerBadge"),
                            plotlyOutput("mcmcPlot", height = "340px"))),
            column(6, panel("Exact posterior",
                            plotlyOutput("exactPlot", height = "340px")))
          )
        ),
        panel(HTML("Trace plot for &theta;1 and &theta;2"),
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
  
  
  trace_data <- reactiveValues(
    theta1       = 0.5,
    theta2       = 0.5,
    step_count   = 0,
    trace_points = data.frame(theta1 = 0.5, theta2 = 0.5)
  )
  
  # The step-by-step walk starts over when this mode is chosen, and whenever the
  # data or priors change, so that one walk never mixes different settings
  restart_walk <- function() {
    trace_data$theta1       <- 0.5
    trace_data$theta2       <- 0.5
    trace_data$step_count   <- 0
    trace_data$trace_points <- data.frame(theta1 = 0.5, theta2 = 0.5)
  }

  observeEvent(input$gibbs_plot_option, {
    if (input$gibbs_plot_option == "step") restart_walk()
  })

  observeEvent(list(input$N1, input$z1, input$a1, input$b1,
                    input$N2, input$z2, input$a2, input$b2), {
    restart_walk()
  })
  
  # Step-by-step Gibbs: Next Step button unchanged — already event-driven
  observeEvent(input$next_step, {
    z1 <- input$z1;  N1 <- input$N1
    z2 <- input$z2;  N2 <- input$N2
    a1 <- input$a1;  b1 <- input$b1
    a2 <- input$a2;  b2 <- input$b2
    
    if (trace_data$step_count %% 2 == 0) {
      trace_data$theta1 <- rbeta(1, z1 + a1, N1 - z1 + b1)
    } else {
      trace_data$theta2 <- rbeta(1, z2 + a2, N2 - z2 + b2)
    }
    
    trace_data$step_count   <- trace_data$step_count + 1
    trace_data$trace_points <- rbind(
      trace_data$trace_points,
      data.frame(theta1 = trace_data$theta1, theta2 = trace_data$theta2)
    )
  })
  
  observe({
    updateSelectInput(session, "metropolis_steps", selected = 1000)
  })
  
  output$z1_ui <- renderUI({
    tagList(
      sliderInput("z1", label = HTML("\\( z_1= \\) number of heads:"),
                  min = 0, max = input$N1,
                  value = ifelse(is.null(input$z1), input$N1 / 2, min(input$z1, input$N1)),
                  step = 1, ticks = FALSE),
      tags$script("MathJax.Hub.Queue(['Typeset', MathJax.Hub]);")
    )
  })
  
  observe({
    input$N1
    session$sendCustomMessage(type = 'mathjax-queue', message = list())
  })
  
  output$z2_ui <- renderUI({
    tagList(
      sliderInput("z2", label = HTML("\\( z_2= \\) number of heads:"),
                  min = 0, max = input$N2,
                  value = ifelse(is.null(input$z2), input$N2 / 2, min(input$z2, input$N2)),
                  step = 1, ticks = FALSE),
      tags$script("MathJax.Hub.Queue(['Typeset', MathJax.Hub]);")
    )
  })
  
  observe({
    input$N2
    session$sendCustomMessage(type = 'mathjax-queue', message = list())
  })
  
  # FIX 1+3: Metropolis sampler — only runs on Run button click
  metropolis_samples <- eventReactive(input$run, {
    req(isolate(input$mcmc_algorithm) == "metropolis")

    steps       <- isolate(as.numeric(input$metropolis_steps))
    req(!is.na(steps) && steps > 0)
    proposal_sd <- isolate(as.numeric(input$proposal_sd))

    z1 <- isolate(input$z1);  N1 <- isolate(input$N1)
    z2 <- isolate(input$z2);  N2 <- isolate(input$N2)
    a1 <- isolate(input$a1);  b1 <- isolate(input$b1)
    a2 <- isolate(input$a2);  b2 <- isolate(input$b2)

    theta1_current <- 0.5
    theta2_current <- 0.5
    samples        <- matrix(NA, nrow = steps, ncol = 2)
    accepted_moves <- 0

    for (i in 1:steps) {
      # The density is 0 outside [0, 1], so such proposals are always rejected
      theta1_proposal <- rnorm(1, mean = theta1_current, sd = proposal_sd)
      theta2_proposal <- rnorm(1, mean = theta2_current, sd = proposal_sd)

      posterior_current  <- dbeta(theta1_current,  z1 + a1, N1 - z1 + b1) *
                            dbeta(theta2_current,  z2 + a2, N2 - z2 + b2)
      posterior_proposal <- dbeta(theta1_proposal, z1 + a1, N1 - z1 + b1) *
                            dbeta(theta2_proposal, z2 + a2, N2 - z2 + b2)
      acceptance_prob    <- min(1, posterior_proposal / posterior_current)

      if (runif(1) < acceptance_prob) {
        theta1_current <- theta1_proposal
        theta2_current <- theta2_proposal
        accepted_moves <- accepted_moves + 1
      }

      samples[i, ] <- c(theta1_current, theta2_current)
    }

    ess_theta1 <- effective_size(samples[, 1])
    ess_theta2 <- effective_size(samples[, 2])

    list(samples         = samples,
         acceptance_rate = accepted_moves / steps,
         ess1            = ess_theta1,
         ess2            = ess_theta2,
         steps           = steps,
         z1 = z1, N1 = N1, a1 = a1, b1 = b1,
         z2 = z2, N2 = N2, a2 = a2, b2 = b2)
  })

  # FIX 1+3: Gibbs sampler (complete mode) — only runs on Run button click
  gibbs_samples <- eventReactive(input$run, {
    req(isolate(input$mcmc_algorithm) == "gibbs")

    steps <- isolate(as.numeric(input$metropolis_steps))
    req(!is.na(steps) && steps > 0)

    z1 <- isolate(input$z1);  N1 <- isolate(input$N1)
    z2 <- isolate(input$z2);  N2 <- isolate(input$N2)
    a1 <- isolate(input$a1);  b1 <- isolate(input$b1)
    a2 <- isolate(input$a2);  b2 <- isolate(input$b2)

    theta1_current <- 0.5
    theta2_current <- 0.5
    samples        <- matrix(NA, nrow = steps, ncol = 2)

    for (i in 1:steps) {
      theta1_current   <- rbeta(1, z1 + a1, N1 - z1 + b1)
      theta2_current   <- rbeta(1, z2 + a2, N2 - z2 + b2)
      samples[i, ]     <- c(theta1_current, theta2_current)
    }

    ess_theta1 <- effective_size(samples[, 1])
    ess_theta2 <- effective_size(samples[, 2])

    list(samples = samples,
         ess1    = ess_theta1,
         ess2    = ess_theta2,
         steps   = steps,
         z1 = z1, N1 = N1, a1 = a1, b1 = b1,
         z2 = z2, N2 = N2, a2 = a2, b2 = b2)
  })

  get_samples <- reactive({
    if (isolate(input$mcmc_algorithm) == "metropolis") {
      metropolis_samples()
    } else {
      gibbs_samples()
    }
  })

  # Exact posterior for the settings of the last run, so that it always matches
  # the samples shown next to it
  exact_posterior <- reactive({
    data <- get_samples()
    theta1_values <- seq(0, 1, length.out = 100)
    theta2_values <- seq(0, 1, length.out = 100)

    posterior_z <- outer(theta1_values, theta2_values, function(t1, t2) {
      dbeta(t1, data$z1 + data$a1, data$N1 - data$z1 + data$b1) *
        dbeta(t2, data$z2 + data$a2, data$N2 - data$z2 + data$b2)
    })

    list(theta1_values = theta1_values, theta2_values = theta2_values, z = posterior_z)
  })

  # Shown in the plot cards until the sampler has run
  run_first <- function() {
    validate(need(input$run > 0, "Press \"Run sampler\" to start."))
  }

  # Which algorithm produced the samples on screen
  output$samplerBadge <- renderUI({
    req(input$run > 0)
    data <- get_samples()
    tags$span(class = "badge-hdi",
              if (is.null(data$acceptance_rate)) "Gibbs" else "Metropolis")
  })

  output$mcmcPlot <- renderPlotly({
    run_first()
    data <- get_samples()
    req(data)
    grid <- count_2d(data$samples)
    contour_plot(grid$x, grid$y, grid$z)
  })

  output$exactPlot <- renderPlotly({
    run_first()
    exact <- exact_posterior()
    contour_plot(exact$theta1_values, exact$theta2_values, t(exact$z))
  })

  step_by_step <- reactive({
    input$mcmc_algorithm == "gibbs" && input$gibbs_plot_option == "step"
  })

  output$traceBadges <- renderUI({
    req(!step_by_step(), input$run > 0)
    data <- get_samples()
    badge <- function(text) tags$span(class = "badge-hdi", text)
    ess <- function(label, value) {
      badge(paste0("ESS(", label, "): ",
                   if (is.na(value)) "not available" else sprintf("%.1f", value)))
    }
    tagList(
      ess("\u03b81", data$ess1),
      ess("\u03b82", data$ess2),
      if (!is.null(data$acceptance_rate)) {
        badge(sprintf("Acceptance rate: %.2f%%", data$acceptance_rate * 100))
      }
    )
  })

  output$tracePlot <- renderPlotly({
    if (step_by_step()) {
      trace_values <- trace_data$trace_points
      step_indices <- seq_len(nrow(trace_values))
      # Whole numbers only, at most about 20 of them
      x_axis <- list(title = "Step index", tick0 = 1,
                     dtick = max(1, ceiling(nrow(trace_values) / 20)))
    } else {
      run_first()
      data <- get_samples()
      req(data)
      trace_values <- data.frame(theta1 = tail(data$samples[, 1], 100),
                                 theta2 = tail(data$samples[, 2], 100))
      step_indices <- (data$steps - 99):data$steps
      x_axis <- list(title = "Step index", tickformat = "d")
    }

    plot_ly() %>%
      add_lines(x = step_indices, y = trace_values$theta1, name = "Trace of \u03b81",
                line = list(color = col_theta1, width = 2, simplify = FALSE)) %>%
      add_lines(x = step_indices, y = trace_values$theta2, name = "Trace of \u03b82",
                line = list(color = col_theta2, width = 2, simplify = FALSE)) %>%
      style_plot(legend = list(orientation = "h", x = 0, y = 1.15,
                               bgcolor = "rgba(0,0,0,0)")) %>%
      layout(xaxis = x_axis,
             yaxis = list(title = "Parameter value", range = c(0, 1)))
  })

  output$stepPlot <- renderPlotly({
    plot_ly(data = trace_data$trace_points,
            x = ~theta1, y = ~theta2,
            type = 'scatter', mode = 'lines+markers',
            line   = list(color = col_walk, width = 2),
            marker = list(color = col_walk, size = 8)) %>%
      style_plot() %>%
      layout(xaxis = list(title = "\u03b81", range = c(0, 1)),
             yaxis = list(title = "\u03b82", range = c(0, 1)))
  })
}

shinyApp(ui = ui, server = server)

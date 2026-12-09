library(shiny)
library(ggplot2)
library(dplyr)
library(htmltools)

# JavaScript to trigger MathJax typesetting explicitly after updates
js <- "
Shiny.addCustomMessageHandler('mathjax-queue', function(message) {
  if (window.MathJax) {
    MathJax.typesetPromise();
  }
});
"

source("../../theme/helpers.R", local = TRUE)

max_steps <- 1e6  # largest jump allowed

# The map, in its own units. Islands 1 to 6. An island with population 100 has
# radius max_radius; the positions leave room for all islands at that size.
island_x   <- c(1.6, 8.4, 5.6, 13.8, 10.4, 1.6)
island_y   <- c(1.5, 1.9, 5.0,  3.8,  6.6, 6.0)
max_radius <- 1.4
map_width  <- 15.4
map_height <- 8.2

# Colours (readable on light and dark)
col_island     <- "#e07b12"
col_politician <- "#12a58a"
col_move       <- "#ec5063"

# A plain table with a header row and an optional footer row. `highlight` is the
# number of a column to emphasise.
data_table <- function(data, footer = NULL, highlight = 0) {
  row <- function(cells, cell = tags$td) {
    tags$tr(lapply(seq_along(cells), function(i) {
      cell(class = if (i == highlight) "highlight", cells[[i]])
    }))
  }
  tags$table(
    class = "data-table",
    tags$thead(row(names(data), tags$th)),
    tags$tbody(lapply(seq_len(nrow(data)), function(i) row(lapply(data, `[`, i)))),
    if (!is.null(footer)) tags$tfoot(row(footer))
  )
}

# Define UI
ui <- fluidPage(
  title = "Metropolis: island hopping",
  app_head(),
  tags$head(
    # Load MathJax version 3
    tags$script(src = "https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-mml-chtml.js"),
    tags$script(HTML(js))  # Include the MathJax trigger script
  ),

  app_header("Metropolis algorithm",
             "Follow a politician from island to island, one step at a time."),

  sidebarLayout(
    sidebarPanel(
      control_group(
        "Island populations",
        sliderInput("prob1", HTML("Island 1 &mdash; Population:"), min = 10, max = 100, value = 50, ticks = FALSE),
        sliderInput("prob2", HTML("Island 2 &mdash; Population:"), min = 10, max = 100, value = 50, ticks = FALSE),
        sliderInput("prob3", HTML("Island 3 &mdash; Population:"), min = 10, max = 100, value = 50, ticks = FALSE),
        sliderInput("prob4", HTML("Island 4 &mdash; Population:"), min = 10, max = 100, value = 50, ticks = FALSE),
        sliderInput("prob5", HTML("Island 5 &mdash; Population:"), min = 10, max = 100, value = 50, ticks = FALSE),
        sliderInput("prob6", HTML("Island 6 &mdash; Population:"), min = 10, max = 100, value = 50, ticks = FALSE)
      ),
      control_group(
        "One step at a time",
        actionButton("step", "Next step", class = "btn-primary btn-block")
      ),
      control_group(
        "Multiple steps",
        fluidRow(
          column(6, numericInput("multiple_steps", label = NULL, value = 10, min = 1, step = 1)),
          column(6, actionButton("multi_step", "Jump steps", class = "btn-block"))
        )
      )
    ),
    mainPanel(
      panel("The islands", plotOutput("islandPlot")),
      fluidRow(
        column(6, panel("Visits", uiOutput("hopTally"))),
        column(6, panel("Proposals", uiOutput("proposalSummary")))
      ),
      panel("Explanation", tags$div(class = "explanation", htmlOutput("moveExplanation")))
    )
  ),
  app_footer()
)

# Define server logic
server <- function(input, output, session) {
  # Set by ShinyBayes: stops the app when its browser tab is closed
  if (is.function(on_session <- getOption("shinybayes.on_session"))) on_session(session)
  
  # Initialize reactive values to track hop counts, trail, last changed island, proposal status, and table display
  values <- reactiveValues(
    hop_count = rep(0, 6),
    last_changed_island = NULL,
    trail = data.frame(x = island_x[1], y = island_y[1]),
    position = c(island_x[1], island_y[1]),
    proposals_accepted = 0,
    proposals_refused = 0,
    show_proposal_table = FALSE,
    last_move_made = TRUE,
    current_island = 1,         # Initialize with starting island index
    candidate_island = NULL,
    acceptance_prob = NULL,
    area_current = NULL,
    area_candidate = NULL,
    move_accepted = NULL,
    steps_in_progress = FALSE,   # Guard variable to prevent re-entry
    u = 0 # to compare with acceptance probability
  )
  
  # Define islands as a reactive expression to provide probability values
  islands <- reactive({
    data.frame(
      x = island_x,
      y = island_y,
      prob = c(input$prob1, input$prob2, input$prob3, input$prob4, input$prob5, input$prob6) / 100  # Convert back to 0.1-1
    )
  })
  
  # Store normalized areas in reactive values for consistency
  update_normalized_areas <- function() {
    raw_probs <- c(input$prob1, input$prob2, input$prob3, input$prob4, input$prob5, input$prob6) / 100  # Convert to 0.1-1
    values$normalized_areas <- raw_probs / sum(raw_probs)  # Normalize to sum to 1
  }
  
  # Update normalized areas whenever sliders change
  observeEvent({
    list(input$prob1, input$prob2, input$prob3, input$prob4, input$prob5, input$prob6)
  }, {
    update_normalized_areas()
  })
  
  # Reset on slider change
  observeEvent({
    list(input$prob1, input$prob2, input$prob3, input$prob4, input$prob5, input$prob6)
  }, {
    values$hop_count <- rep(0, 6)
    values$last_changed_island <- NULL
    values$trail <- data.frame(x = island_x[1], y = island_y[1])  # Reset to initial position in trail
    values$proposals_accepted <- 0
    values$proposals_refused <- 0
    values$show_proposal_table <- TRUE  # Ensure the second table stays visible after reset
    reset_position()  # Reset position on slider change
  })
  
  # Perform one or more steps, following the rule in the lecture: draw u, and move
  # to the proposed island if u <= alpha. Proposing the current island gives
  # alpha = 1, so it is always accepted. The loop uses ordinary variables and the
  # screen is updated once at the end, which keeps large jumps fast.
  perform_steps <- function(steps) {
    island_data <- islands()
    area <- values$normalized_areas

    # Identify the current island based on position
    current <- which(island_data$x == values$position[1] & island_data$y == values$position[2])

    candidates <- sample.int(6, steps, replace = TRUE)  # Uniform proposals
    u <- runif(steps)
    visits <- integer(steps)
    accepted <- 0

    for (i in seq_len(steps)) {
      previous <- current  # island on which this step starts
      alpha <- min(1, area[candidates[i]] / area[previous])
      move <- u[i] <= alpha
      if (move) {
        current <- candidates[i]
        accepted <- accepted + 1
      }
      visits[i] <- current
    }

    values$hop_count <- values$hop_count + tabulate(visits, nbins = 6)
    values$proposals_accepted <- values$proposals_accepted + accepted
    values$proposals_refused <- values$proposals_refused + steps - accepted
    values$position <- c(island_data$x[current], island_data$y[current])
    values$trail <- data.frame(x = island_data$x[c(previous, current)],
                               y = island_data$y[c(previous, current)])

    # Details of the last step, for the plot and the explanation
    values$current_island <- previous
    values$candidate_island <- candidates[steps]
    values$acceptance_prob <- alpha
    values$u <- u[steps]
    values$last_move_made <- move
  }

  # Describe the last step
  last_step_text <- function() {
    from <- values$current_island
    to <- values$candidate_island
    share <- function(i) sprintf("%.3f", values$normalized_areas[i])

    outcome <- if (!values$last_move_made) {
      paste0("Since \\( u > \\alpha \\), the politician remains on island \\(", from, "\\).")
    } else if (to == from) {
      paste0("Since \\( u \\leq \\alpha \\), the proposal is accepted: the politician stays on island \\(",
             from, "\\), which is also the proposed island.")
    } else {
      paste0("Since \\( u \\leq \\alpha \\), the politician moves to island \\(", to, "\\).")
    }

    paste0(
      "Current island: \\(", from, "\\), with population \\(", share(from), "\\).<br>",
      "Proposed island: \\(", to, "\\), with population \\(", share(to), "\\).<br>",
      "Acceptance probability: \\( \\alpha = \\min(1, \\frac{", share(to), "}{", share(from), "}) = ",
      sprintf("%.2f", values$acceptance_prob), " \\).<br>",
      "Random value: \\( u = ", sprintf("%.2f", values$u), " \\).<br>",
      outcome
    )
  }

  show_explanation <- function(text) {
    explanation_text(HTML(text))
    output$moveExplanation <- renderUI({ explanation_text() })

    session$onFlushed(once = TRUE, function() {
      session$sendCustomMessage(type = "mathjax-queue", message = list())
    })
  }

  # Observe the "Multiple Steps" button to jump multiple steps
  observeEvent(input$multi_step, {
    steps <- input$multiple_steps
    if (!isTRUE(steps >= 1 && steps <= max_steps && steps == round(steps))) {
      showNotification("Enter a whole number of steps, from 1 to 1,000,000.",
                       type = "warning")
      return()
    }

    perform_steps(steps)

    final <- if (values$last_move_made) values$candidate_island else values$current_island
    show_explanation(paste0(
      "After ", format(steps, big.mark = ",", scientific = FALSE),
      if (steps == 1) " step" else " steps",
      ", the politician is on island \\(", final, "\\).<br><br>",
      "<strong>The last step:</strong><br>",
      last_step_text()
    ))
  })

  # Plot the islands and movements
  output$islandPlot <- renderPlot({
    # Circle area proportional to the population of that island alone
    islands_data <- islands() %>%
      mutate(radius = max_radius * sqrt(prob),
             label_y = y + pmax(0.55 * radius, 0.45))

    angle <- seq(0, 2 * pi, length.out = 100)
    circles <- do.call(rbind, lapply(1:6, function(i) {
      data.frame(island = i,
                 x = islands_data$x[i] + islands_data$radius[i] * cos(angle),
                 y = islands_data$y[i] + islands_data$radius[i] * sin(angle))
    }))
    
    # Retrieve the last two trail points if available
    last_two_points <- if (nrow(values$trail) > 1) tail(values$trail, 2) else NULL
    
    ggplot() +
      geom_polygon(data = circles, aes(x = x, y = y, group = island),
                   fill = paste0(col_island, "4D"), colour = col_island) +
      geom_text(data = islands_data, aes(x = x, y = label_y, label = 1:6), 
                color = col_island, size = 10) +
      {
        # Check if we need to draw an arrow or a cross
        if (!is.null(last_two_points)) {
          if (values$last_move_made && 
              !(all(last_two_points[1, ] == last_two_points[2, ]))) {
            # Draw an arrow if the politician moved and it's not a degenerate arrow
            annotate("segment", x = last_two_points$x[1], y = last_two_points$y[1],
                     xend = last_two_points$x[2], yend = last_two_points$y[2],
                     color = col_move, linewidth = 1, arrow = arrow(type = "closed", length = unit(0.2, "inches")))
          } else {
            # Draw a cross if the politician stayed in place or candidate is the same as current
            annotate("point", x = last_two_points$x[1], y = last_two_points$y[1], color = col_move, shape = 4, size = 20, stroke = 2)
          }
        }
      } +
      # Draw the politician at the current position
      geom_point(aes(x = values$position[1], y = values$position[2]), color = col_politician, size = 6, shape = 15) +
      # Same scale in both directions, so the map shrinks as a whole in a narrow window
      coord_fixed(xlim = c(0, map_width), ylim = c(0, map_height), expand = FALSE) +
      theme_minimal() +
      theme(
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        axis.line = element_blank(),
        legend.position = "none",
        plot.background = element_rect(fill = "transparent", colour = NA),
        panel.background = element_rect(fill = "transparent", colour = NA)
      )
  }, bg = "transparent", res = 96)
  
  # Render the hop tally table
  output$hopTally <- renderUI({
    if (input$step > 0 || input$multi_step > 0 || values$show_proposal_table) {
      total_count <- values$proposals_accepted + values$proposals_refused

      island_data <- islands()
      area_values <- island_data$prob / sum(island_data$prob)
      proportion_values <- if (total_count > 0) {
        values$hop_count / total_count  # Use total count including refused proposals
      } else {
        rep(0, length(values$hop_count))
      }

      data_table(
        data.frame(
          Island = paste("Island", 1:6),
          Counts = as.integer(values$hop_count),
          Estimated = sprintf("%.3f", proportion_values),
          True = sprintf("%.3f", area_values)
        ),
        footer = list("", paste("Total:", total_count), "", ""),
        highlight = 4
      )
    }
  })

  # Render the proposal summary table conditionally
  output$proposalSummary <- renderUI({
    req(values$show_proposal_table)

    counts <- c(values$proposals_accepted, values$proposals_refused)
    total_proposals <- sum(counts)
    percentage <- if (total_proposals > 0) counts / total_proposals * 100 else c(0, 0)

    data_table(
      data.frame(
        Category = c("Proposals accepted", "Proposals refused"),
        Count = counts,
        Percentage = sprintf("%.1f %%", percentage)
      ),
      footer = list("", paste("Total:", total_proposals), "")
    )
  })

  # Reactive value to store the LaTeX explanation text
  explanation_text <- reactiveVal("")
  
  # Observe button clicks to update the explanation text
  observeEvent(input$step, {
    perform_steps(1)
    show_explanation(last_step_text())
  })

  reset_position <- function() {
    island_data <- islands()
    starting_island <- sample(1:6, 1)
    values$position <- c(island_data$x[starting_island], island_data$y[starting_island])
    values$trail <- data.frame(x = values$position[1], y = values$position[2])
    
    explanation_text(HTML(paste0("The politician starts on island ", starting_island, ".")))
    output$moveExplanation <- renderUI({
      explanation_text()
    })
    
    session$onFlushed(once = TRUE, function() {
      session$sendCustomMessage(type = "mathjax-queue", message = list())
    })
  }
}


# Run the application 
shinyApp(ui = ui, server = server)

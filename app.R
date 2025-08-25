#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(bslib)
library(baseballr)
library(dplyr)
library(ggplot2)
library(ggforce)

plot_pitch_movement_clock <- function(player_name, season) {
  last_name <- strsplit(player_name, " ")[[1]][2]
  first_name <- strsplit(player_name, " ")[[1]][1]
  
  player_info <- playerid_lookup(last_name, first_name)
  
  if(nrow(player_info) == 0) {
    stop("Player not found.")
  } else {
    print(player_info)
  }
  
  player_id <- player_info$mlbam_id[1]
  
  start_date <- paste0(season, "-03-01")
  end_date <- paste0(season, "-11-30")
  
  pitcher_data <- statcast_search_pitchers(start_date, end_date, player_id)
  
  if(nrow(pitcher_data) == 0) {
    stop("No Statcast data found.")
  }
  
  pitcher_data <- pitcher_data %>%
    filter(!is.na(pfx_x), !is.na(pfx_z), !is.na(release_pos_x), !is.na(release_pos_z)) %>%
    mutate(
      hb = -pfx_x * 12,
      vb = pfx_z * 12
    )
  
  throws <- pitcher_data$p_throws[1]
  
  hand_length <- 15
  avg_angle <- mean(pitcher_data$arm_angle, na.rm = TRUE)
  xend <- if(throws == "L") {
    -hand_length * cos(avg_angle * (pi / 180))
  } else {
    hand_length * cos(avg_angle * (pi / 180))
  }
  yend <- hand_length * sin(avg_angle * (pi / 180))
  
  ggplot(pitcher_data, aes(x = hb, y = vb, color = pitch_type)) +
    geom_circle(aes(x0=0, y0=0, r=25), inherit.aes=FALSE, color="grey70", linetype="dashed") +
    geom_point(alpha = 0.4, size = 2) +
    geom_segment(
      aes(x= 0, y = 0, xend = xend, yend = yend), 
      color = "black", 
      arrow = arrow(length = unit(0.25, "cm")), 
      linewidth = 1.2
    ) +
    coord_equal() +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
    labs(
      title = paste0(player_name, " Pitch Movement Profile (", season, ")"),
      x = "Horizontal Break (inches) Batter Perspective",
      y = "Vertical Break (inches)",
      color = "Pitch Type"
    ) +
    theme_minimal()
}

# Define UI for application that draws a pitch movement clock
ui <- fluidPage(
  titlePanel("Pitcher Movement Profile"),
  sidebarLayout(
    # Sidebar panel for inputs ----
    sidebarPanel(
      textInput(
        inputId = "pitcher",
        label = "Pitcher Name:",
        value = "Clayton Kershaw"
      ),
      numericInput(
        inputId = "year",
        label = "Season:",
        value = 2025,
        min = 2008,
        max = 2025,
        step = 1
      ),
      actionButton("go", "Submit")
    ),
    # Output ----
    mainPanel(
      plotOutput("movementPlot")
    )
  )
)

# Define server logic required to draw a pitch movement clock
server <- function(input, output) {
  plot_data <- eventReactive(input$go, {
    player_name <- input$pitcher
    year <- input$year
    plot_pitch_movement_clock(player_name, year)
  })
  
  output$movementPlot <- renderPlot({
    plot_data()
  })
}

# Run the application 
shinyApp(ui = ui, server = server)

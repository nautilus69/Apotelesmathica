# Birth Chart Shiny Application
# Main entry point

# Load required packages
library(shiny)
library(bslib)
library(shinyjs)

# Source all modules and functions
source("R/modules/mod_input_form.R")
source("R/modules/mod_chart_display.R")
source("R/modules/mod_info_panel.R")
source("R/calculations/astronomical_calc.R")
source("R/calculations/house_system.R")
source("R/calculations/coordinates.R")
source("R/visualization/chart_generator.R")
source("R/visualization/svg_builder.R")
source("R/utils/validation.R")
source("R/utils/data_helpers.R")

# Define UI
ui <- page_fluid(
  # Modern, mobile-responsive theme
  theme = bs_theme(
    version = 5,
    preset = "shiny",
    primary = "#4A5899",
    secondary = "#7C6A8A",
    bg = "#FDFBF7",
    fg = "#2C3E50",
    base_font = font_google("Poppins"),
    heading_font = font_google("Playfair Display")
  ),

  # Initialize shinyjs
  useShinyjs(),

  # Custom CSS and JS
  tags$head(
    tags$link(rel = "stylesheet", href = "css/main.css"),
    tags$link(rel = "stylesheet", href = "css/chart.css"),
    tags$script(src = "js/chart-interactions.js"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1.0")
  ),

  # Title
  div(
    class = "app-header",
    h1("✨ Apotelesmathica", class = "app-title"),
    p("Precise Birth Chart Calculator", class = "app-subtitle")
  ),

  # Main layout - responsive grid
  div(
    class = "container-fluid",
    fluidRow(
      # Input Form Column
      column(
        width = 4,
        card(
          card_header("Birth Information"),
          card_body(
            inputFormUI("input_form")
          )
        )
      ),

      # Chart Display Column - with scrollable container
      column(
        width = 4,
        card(
          card_header("Birth Chart"),
          card_body(
            class = "chart-card-body",
            div(
              class = "chart-scroll-container",
              chartDisplayUI("chart_display")
            )
          )
        )
      ),

      # Info Panel Column - with scrollable container
      column(
        width = 4,
        card(
          card_header("Chart Details"),
          card_body(
            class = "info-card-body",
            infoPanelUI("info_panel")
          )
        )
      )
    )
  ),

  # Footer
  div(
    class = "app-footer",
    p("Powered by Swiss Ephemeris | Phase 1: Interactive Birth Chart")
  )
)

# Define Server
server <- function(input, output, session) {

  # Reactive value to store birth data
  birth_data <- reactiveVal(NULL)

  # Input Form Module
  form_result <- inputFormServer("input_form")

  # When form is submitted, calculate chart data
  observeEvent(form_result(), {
    req(form_result())

    # Get coordinates
    coords <- get_coordinates(
      location = form_result()$location,
      lat = form_result()$latitude,
      lon = form_result()$longitude
    )

    # Calculate astronomical positions
    chart_calc <- calculate_chart(
      date = form_result()$date,
      time = form_result()$time,
      latitude = coords$lat,
      longitude = coords$lon,
      timezone = coords$timezone
    )

    # Store complete birth data
    birth_data(list(
      input = form_result(),
      coordinates = coords,
      calculations = chart_calc
    ))
  })

  # Chart Display Module
  chartDisplayServer("chart_display", birth_data)

  # Info Panel Module
  infoPanelServer("info_panel", birth_data)
}

# Run the application
shinyApp(ui = ui, server = server)

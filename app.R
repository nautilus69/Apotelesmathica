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
source("R/modules/mod_synastry.R")
source("R/calculations/ephemeris.R")
source("R/calculations/astronomical_calc.R")
source("R/calculations/house_system.R")
source("R/calculations/coordinates.R")
source("R/visualization/chart_generator.R")
source("R/visualization/svg_builder.R")
source("R/utils/validation.R")
source("R/utils/data_helpers.R")
source("R/utils/interpretations.R")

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
    tags$script(src = "js/chart-export.js"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1.0")
  ),

  # Title
  div(
    class = "app-header",
    h1("✨ Apotelesmathica", class = "app-title"),
    p("Precise Birth Chart Calculator", class = "app-subtitle")
  ),

  # Main navigation: natal chart vs synastry comparison
  navset_tab(
    id = "main_nav",

    nav_panel(
      "Natal Chart",

      # Main layout - responsive grid: stacked on small screens,
      # form (4) + chart (8) side by side with details below on large screens
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(4, 8, 12)),

        # Input Form Card
        card(
          card_header("Birth Information"),
          inputFormUI("input_form")
        ),

        # Chart Display Card
        card(
          card_header("Birth Chart"),
          chartDisplayUI("chart_display")
        ),

        # Info Panel Card
        card(
          card_header("Chart Details"),
          infoPanelUI("info_panel")
        )
      )
    ),

    nav_panel(
      "Synastry",
      synastryUI("synastry")
    )
  ),

  # Footer
  div(
    class = "app-footer",
    p("✨ Apotelesmathica — Interactive Birth Chart")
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
      timezone = coords$timezone,
      house_system = form_result()$house_system %||% "P"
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

  # Synastry Module (self-contained: own forms, biwheel, aspect table)
  synastryServer("synastry")
}

# Run the application
shinyApp(ui = ui, server = server)

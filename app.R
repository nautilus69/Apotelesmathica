# Birth Chart Shiny Application
# Main entry point

# Load required packages
library(shiny)
library(bslib)
library(shinyjs)

# Source all modules and functions
source("R/storage/database.R")
source("R/storage/charts.R")
source("R/utils/auth.R")
source("R/modules/mod_auth.R")
source("R/modules/mod_saved_charts.R")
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

  # Title (with right-aligned account area; app stays fully usable logged-out)
  div(
    class = "app-header",
    authUI("auth"),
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
          inputFormUI("input_form"),
          savedChartsUI("saved_charts")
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

  # Auth Module (session-scoped account state; NULL when logged out)
  current_user <- authServer("auth")

  # Reactive value to store birth data
  birth_data <- reactiveVal(NULL)

  # Input Form Module. form_set_values lets the saved-charts loader
  # repopulate the form widgets so they match the loaded chart.
  form_set_values <- reactiveVal(NULL)
  form_result <- inputFormServer("input_form", set_values = form_set_values)

  # Shared compute path: resolve coordinates, calculate the chart, and
  # store the result. Used by both the form-submit path and the
  # saved-charts load path (saved charts carry resolved lat/lon, so
  # loading never re-geocodes).
  compute_birth_data <- function(chart_input) {

    # Get coordinates (lat/lon take precedence when present)
    coords <- get_coordinates(
      location = chart_input$location,
      lat = chart_input$latitude,
      lon = chart_input$longitude
    )

    # Calculate astronomical positions
    chart_calc <- calculate_chart(
      date = chart_input$date,
      time = chart_input$time,
      latitude = coords$lat,
      longitude = coords$lon,
      timezone = coords$timezone,
      house_system = chart_input$house_system %||% "P"
    )

    # Store complete birth data
    birth_data(list(
      input = chart_input,
      coordinates = coords,
      calculations = chart_calc
    ))
  }

  # When form is submitted, calculate chart data
  observeEvent(form_result(), {
    req(form_result())
    compute_birth_data(form_result())
  })

  # Saved Charts Module (save/load/delete chart inputs; loading recomputes
  # via the same path as a fresh form submission)
  savedChartsServer(
    "saved_charts",
    birth_data = birth_data,
    current_user = current_user,
    on_load = function(chart_input) {
      compute_birth_data(chart_input)
      # Repopulate the form so it reflects the loaded chart (nonce lets
      # the same chart be loaded repeatedly)
      form_set_values(list(values = chart_input, nonce = Sys.time()))
    }
  )

  # Chart Display Module
  chartDisplayServer("chart_display", birth_data)

  # Info Panel Module
  infoPanelServer("info_panel", birth_data)

  # Synastry Module (self-contained: own forms, biwheel, aspect table)
  synastryServer("synastry")
}

# Run the application
shinyApp(ui = ui, server = server)

# Chart Display Module
# Renders interactive birth chart visualization

#' Chart Display UI
#'
#' @param id Module namespace ID
#'
#' @return Shiny UI elements
chartDisplayUI <- function(id) {
  ns <- NS(id)

  tagList(
    # Chart container - responsive and centered
    div(
      class = "chart-container",
      uiOutput(ns("chart_svg")),

      # Loading indicator
      conditionalPanel(
        condition = sprintf("$('%s').hasClass('calculating')", ns("chart_svg")),
        div(
          class = "chart-loading",
          div(class = "spinner-border text-primary", role = "status"),
          p("Calculating planetary positions...")
        )
      )
    ),

    # Chart legend
    div(
      class = "chart-legend",
      h5("Legend:"),
      div(class = "legend-grid", uiOutput(ns("legend")))
    )
  )
}

#' Chart Display Server
#'
#' @param id Module namespace ID
#' @param birth_data Reactive containing birth chart calculations
#'
#' @return NULL
chartDisplayServer <- function(id, birth_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Generate SVG chart
    output$chart_svg <- renderUI({
      req(birth_data())

      chart_data <- birth_data()$calculations

      # Generate SVG using chart builder
      svg_content <- build_chart_svg(
        planets = chart_data$planets,
        houses = chart_data$houses,
        aspects = chart_data$aspects,
        size = 600  # Will be scaled via CSS
      )

      # Return SVG wrapped in div
      tags$div(
        class = "birth-chart-svg",
        HTML(svg_content)
      )
    })

    # Generate legend
    output$legend <- renderUI({
      req(birth_data())

      planets <- birth_data()$calculations$planets

      # Create legend items
      legend_items <- lapply(seq_len(nrow(planets)), function(i) {
        planet <- planets[i, ]
        tags$div(
          class = "legend-item",
          tags$span(
            class = "planet-symbol",
            `data-planet` = planet$name,
            HTML(get_planet_symbol(planet$name))
          ),
          tags$span(class = "planet-name", planet$name),
          tags$span(
            class = "planet-position",
            sprintf("%.1f° %s", planet$longitude %% 30, get_zodiac_sign(planet$longitude))
          )
        )
      })

      tagList(legend_items)
    })
  })
}

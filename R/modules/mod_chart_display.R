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
    # Overlay controls (biwheel: natal + transits or secondary progressions)
    div(
      class = "chart-overlay-controls",
      selectInput(
        ns("overlay_mode"),
        "Overlay:",
        choices = c("None" = "none", "Transits" = "transits",
                    "Progressions" = "progressions"),
        selected = "none",
        width = "auto"
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] != 'none'", ns("overlay_mode")),
        dateInput(
          ns("overlay_date"),
          "Overlay Date:",
          value = Sys.Date()
        )
      )
    ),

    # Chart container - responsive and centered
    div(
      class = "chart-container",
      uiOutput(ns("chart_svg"))
    ),

    # Export controls (client-side only - handled by www/js/chart-export.js;
    # revealed by JS once a rendered .birth-chart SVG exists)
    div(
      class = "chart-export-buttons",
      tags$button(
        type = "button",
        class = "btn btn-outline-primary btn-sm export-png-btn",
        icon("download"),
        "Download PNG"
      ),
      tags$button(
        type = "button",
        class = "btn btn-outline-primary btn-sm export-print-btn",
        icon("print"),
        "Print / Save PDF"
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

#' Compute the Julian Day for an overlay chart
#'
#' Dedicated mode dispatch so each overlay mode only needs a switch
#' branch here: transits use the real sky at the overlay date, while
#' secondary progressions ("progressions") derive their jd from the
#' natal jd via the day-for-a-year convention
#' (see `calculate_progressed_jd()`).
#'
#' @param mode Overlay mode ("none", "transits", "progressions", ...)
#' @param overlay_date Date selected for the overlay
#' @param natal_jd Julian Day of the natal chart (used by progression-style
#'   modes; unused for transits)
#'
#' @return Julian Day (UT) for the overlay chart, or NULL when the mode
#'   has no overlay
get_overlay_jd <- function(mode, overlay_date, natal_jd) {
  switch(mode,
    transits = calculate_julian_day(overlay_date, "12:00", "UTC"),
    progressions = calculate_progressed_jd(natal_jd, overlay_date),
    NULL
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
      # Empty state before the first calculation
      if (is.null(birth_data())) {
        return(div(
          class = "chart-container empty",
          div(
            class = "chart-placeholder",
            icon("star", class = "fa-2x"),
            p("Enter your birth information to generate a chart")
          )
        ))
      }

      chart_data <- birth_data()$calculations

      # Overlay (biwheel) data: outer planets + cross aspects vs natal
      mode <- input$overlay_mode %||% "none"
      outer_planets <- NULL
      cross_aspects <- NULL
      if (mode != "none" && !is.null(input$overlay_date)) {
        overlay_jd <- get_overlay_jd(mode, input$overlay_date,
                                     chart_data$julian_day)
        if (!is.null(overlay_jd)) {
          outer_planets <- calculate_planets(overlay_jd)
          cross_aspects <- calculate_cross_aspects(chart_data$planets,
                                                   outer_planets)
        }
      }

      # Generate SVG using chart builder
      svg_content <- build_chart_svg(
        planets = chart_data$planets,
        houses = chart_data$houses,
        aspects = chart_data$aspects,
        size = 600,  # Will be scaled via CSS
        outer_planets = outer_planets,
        cross_aspects = cross_aspects,
        outer_label = if (mode == "progressions") "Progressed" else "Transit"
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

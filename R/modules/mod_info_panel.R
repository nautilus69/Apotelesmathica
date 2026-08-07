# Info Panel Module
# Displays detailed information about selected planets and constellations
# (requires R/utils/interpretations.R, sourced by app.R)

#' Info Panel UI
#'
#' @param id Module namespace ID
#'
#' @return Shiny UI elements
infoPanelUI <- function(id) {
  ns <- NS(id)

  tagList(
    # Selected element info
    div(
      class = "info-display",
      uiOutput(ns("selected_info"))
    ),

    # Summary statistics
    div(
      class = "chart-summary",
      h5("Chart Summary:"),
      uiOutput(ns("summary"))
    )
  )
}

#' Info Panel Server
#'
#' @param id Module namespace ID
#' @param birth_data Reactive containing birth chart calculations
#'
#' @return NULL
infoPanelServer <- function(id, birth_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Track selected element (will be updated by JavaScript)
    selected_element <- reactiveVal(NULL)

    # Listen for clicks from JavaScript
    observeEvent(input$element_clicked, {
      selected_element(input$element_clicked)
    })

    # Display info about selected element
    output$selected_info <- renderUI({
      req(birth_data())

      # If something is selected, show its details
      if (!is.null(selected_element())) {
        element_data <- selected_element()
        calc_data <- birth_data()$calculations

        # Enrich planet clicks with in-sign and in-house interpretations
        interpretation_ui <- NULL

        if (identical(element_data$type, "Planet")) {
          planets <- calc_data$planets
          planet_row <- planets[planets$name == element_data$name, ]

          if (nrow(planet_row) == 1) {
            planet_sign <- get_zodiac_sign(planet_row$longitude)
            planet_house <- get_house_position(planet_row$longitude,
                                               calc_data$houses$cusp)

            interpretation_ui <- tagList(
              div(
                class = "interpretation-section",
                h5(sprintf("%s in %s", element_data$name, planet_sign)),
                p(class = "interpretation-text",
                  get_planet_in_sign_interpretation(element_data$name,
                                                    planet_sign))
              ),
              div(
                class = "interpretation-section",
                h5(sprintf("%s in House %d", element_data$name, planet_house)),
                p(class = "interpretation-text",
                  get_planet_in_house_interpretation(element_data$name,
                                                     planet_house))
              )
            )
          }
        }

        # When a zodiac sign is clicked, add the rising interpretation
        # if that sign sits on the Ascendant
        if (identical(element_data$type, "Zodiac Sign")) {
          ascendant <- calc_data$houses$ascendant %||% calc_data$houses$cusp[1]
          rising_sign <- get_zodiac_sign(ascendant)

          if (identical(element_data$name, rising_sign)) {
            interpretation_ui <- div(
              class = "interpretation-section",
              h5(sprintf("%s Rising", rising_sign)),
              p(class = "interpretation-text",
                get_rising_sign_interpretation(rising_sign))
            )
          }
        }

        return(div(
          class = "element-info active",
          h4(element_data$name),
          p(class = "element-type", element_data$type),
          p(class = "element-position", element_data$details),
          hr(),
          p(class = "element-description", element_data$description),
          interpretation_ui
        ))
      }

      # Default message
      div(
        class = "element-info placeholder",
        icon("hand-pointer", class = "fa-2x mb-2"),
        p("Click on any planet or constellation in the chart to see details")
      )
    })

    # Display chart summary
    output$summary <- renderUI({
      req(birth_data())

      calc_data <- birth_data()$calculations
      input_data <- birth_data()$input

      tagList(
        tags$table(
          class = "summary-table",
          tags$tr(
            tags$td(tags$strong("Sun Sign:")),
            tags$td(get_zodiac_sign(calc_data$planets[calc_data$planets$name == "Sun", ]$longitude))
          ),
          tags$tr(
            tags$td(tags$strong("Moon Sign:")),
            tags$td(get_zodiac_sign(calc_data$planets[calc_data$planets$name == "Moon", ]$longitude))
          ),
          tags$tr(
            tags$td(tags$strong("Ascendant:")),
            tags$td(get_zodiac_sign(calc_data$houses$cusp[1]))
          ),
          tags$tr(
            tags$td(tags$strong("Birth Location:")),
            tags$td(sprintf("%.2f°, %.2f°",
                          birth_data()$coordinates$lat,
                          birth_data()$coordinates$lon))
          ),
          tags$tr(
            tags$td(tags$strong("Birth Time:")),
            tags$td(format(as.POSIXct(paste(input_data$date, input_data$time)), "%Y-%m-%d %H:%M"))
          )
        )
      )
    })
  })
}

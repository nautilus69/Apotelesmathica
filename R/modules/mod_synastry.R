# Synastry Module
# Two-chart comparison: biwheel (Person A natal + Person B outer ring)
# plus a table of the inter-chart (cross) aspects

#' Synastry UI
#'
#' Two side-by-side birth forms (stacked on small screens) reusing the
#' input form module, followed by the synastry biwheel and the
#' inter-aspect table once both charts have been submitted.
#'
#' @param id Module namespace ID
#'
#' @return Shiny UI elements
synastryUI <- function(id) {
  ns <- NS(id)

  # The .synastry-panel class is the routing marker used by
  # chart-interactions.js: clicks on chart elements inside it are sent to
  # this module's element_clicked input instead of the natal info panel.
  div(
    class = "synastry-panel",

    # Two birth forms in a responsive grid
    div(
      class = "synastry-forms",
      card(
        card_header("Person A"),
        inputFormUI(ns("person_a"))
      ),
      card(
        card_header("Person B"),
        inputFormUI(ns("person_b"))
      )
    ),

    # Status: whose data is still missing
    uiOutput(ns("status")),

    # Results (biwheel + inter-aspect table) once both charts exist
    uiOutput(ns("results"))
  )
}

#' Synastry Server
#'
#' Nests two input form modules, computes both charts when submitted,
#' and renders the biwheel and the cross-aspect table.
#'
#' @param id Module namespace ID
#'
#' @return NULL
synastryServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Nested input form modules (namespaces resolve to
    # e.g. "synastry-person_a-submit")
    form_a <- inputFormServer("person_a")
    form_b <- inputFormServer("person_b")

    # Compute one chart from a submitted form
    compute_chart <- function(form) {
      coords <- get_coordinates(
        location = form$location,
        lat = form$latitude,
        lon = form$longitude
      )

      calc <- calculate_chart(
        date = form$date,
        time = form$time,
        latitude = coords$lat,
        longitude = coords$lon,
        timezone = coords$timezone,
        house_system = form$house_system %||% "P"
      )

      list(coordinates = coords, calculations = calc)
    }

    # Charts recompute whenever the corresponding form is (re)submitted
    chart_a <- reactive({
      req(form_a())
      compute_chart(form_a())
    })

    chart_b <- reactive({
      req(form_b())
      compute_chart(form_b())
    })

    # Combined synastry data once both charts are available
    synastry_data <- reactive({
      if (is.null(form_a()) || is.null(form_b())) return(NULL)

      calc_a <- chart_a()$calculations
      calc_b <- chart_b()$calculations

      cross <- calculate_cross_aspects(calc_a$planets, calc_b$planets)

      list(a = calc_a, b = calc_b, cross = cross)
    })

    # Status text before both forms have been submitted
    output$status <- renderUI({
      missing <- c(
        if (is.null(form_a())) "Person A",
        if (is.null(form_b())) "Person B"
      )

      if (length(missing) == 0) return(NULL)

      div(
        class = "synastry-status alert alert-info",
        icon("circle-info"),
        sprintf(
          " Waiting for birth data: %s. Fill in and submit %s form%s above to compare the two charts.",
          paste(missing, collapse = " and "),
          if (length(missing) == 2) "both" else "the remaining",
          if (length(missing) == 2) "s" else ""
        )
      )
    })

    # Results: biwheel card + inter-aspect table card
    output$results <- renderUI({
      req(synastry_data())

      tagList(
        card(
          card_header("Synastry Biwheel"),
          p(
            class = "synastry-caption",
            "Inner ring: Person A (natal). Outer ring: Person B. Dashed lines: inter-aspects."
          ),
          div(
            class = "chart-container",
            uiOutput(ns("biwheel_svg"))
          ),
          # Details for the clicked planet/sign (per-person context)
          uiOutput(ns("selected_info"))
        ),
        card(
          card_header("Inter-Aspects"),
          div(
            class = "synastry-aspect-table",
            uiOutput(ns("aspect_table"))
          )
        )
      )
    })

    # Biwheel SVG: Person A natal wheel + Person B outer ring + cross aspects
    output$biwheel_svg <- renderUI({
      req(synastry_data())
      data <- synastry_data()

      svg_content <- build_chart_svg(
        planets = data$a$planets,
        houses = data$a$houses,
        aspects = data$a$aspects,
        size = 600,
        outer_planets = data$b$planets,
        cross_aspects = data$cross,
        outer_label = "Person B"
      )

      tags$div(
        class = "birth-chart-svg",
        HTML(svg_content)
      )
    })

    # Clicked-element details (routed here by chart-interactions.js for
    # clicks inside .synastry-panel). Person A planets get their context
    # from chart A, Person B planets from chart B.
    selected_element <- reactiveVal(NULL)

    observeEvent(input$element_clicked, {
      selected_element(input$element_clicked)
    })

    output$selected_info <- renderUI({
      req(synastry_data(), selected_element())
      el <- selected_element()
      data <- synastry_data()

      extra <- NULL
      if (!is.null(el$type) && grepl("Planet", el$type)) {
        # Which person's chart does this planet belong to?
        chart <- if (grepl("Person B", el$type)) data$b else data$a
        person <- if (grepl("Person B", el$type)) "Person B" else "Person A"

        row <- chart$planets[chart$planets$name == el$name, ]
        if (nrow(row) == 1) {
          sign <- get_zodiac_sign(row$longitude)
          house <- get_house_position(row$longitude, chart$houses$cusp)
          extra <- tagList(
            hr(),
            h5(sprintf("%s's %s in %s (House %d)", person, el$name, sign, house)),
            p(class = "element-description",
              get_planet_in_sign_interpretation(el$name, sign))
          )
        }
      }

      div(
        class = "element-info active synastry-selected-info",
        h4(el$name),
        p(class = "element-type", el$type),
        p(class = "element-position", el$details),
        p(class = "element-description", el$description),
        extra
      )
    })

    # Inter-aspect table: cross aspects sorted by orb (tightest first)
    output$aspect_table <- renderUI({
      req(synastry_data())
      cross <- synastry_data()$cross

      if (is.null(cross) || nrow(cross) == 0) {
        return(p(class = "text-muted", "No inter-aspects within orb."))
      }

      cross <- cross[order(cross$orb), , drop = FALSE]

      rows <- lapply(seq_len(nrow(cross)), function(i) {
        asp <- cross[i, ]
        tags$tr(
          tags$td(
            tags$span(class = "planet-symbol", HTML(get_planet_symbol(asp$planet1))),
            tags$span(class = "planet-name", asp$planet1)
          ),
          tags$td(
            tags$span(class = "aspect-symbol", HTML(get_aspect_symbol(asp$aspect))),
            tags$span(
              class = "aspect-name",
              paste0(asp$aspect, if (!isTRUE(asp$major)) " (minor)" else "")
            )
          ),
          tags$td(
            tags$span(class = "planet-symbol", HTML(get_planet_symbol(asp$planet2))),
            tags$span(class = "planet-name", asp$planet2)
          ),
          tags$td(class = "aspect-orb", sprintf("%.1f°", asp$orb))
        )
      })

      tags$table(
        class = "summary-table synastry-table",
        tags$thead(
          tags$tr(
            tags$th("Person A"),
            tags$th("Aspect"),
            tags$th("Person B"),
            tags$th("Orb")
          )
        ),
        tags$tbody(rows)
      )
    })
  })
}

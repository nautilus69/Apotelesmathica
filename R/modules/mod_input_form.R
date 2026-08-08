# Input Form Module
# Handles user input for birth date, time, and location

#' Input Form UI
#'
#' @param id Module namespace ID
#'
#' @return Shiny UI elements
inputFormUI <- function(id) {
  ns <- NS(id)

  tagList(
    # Date Input
    dateInput(
      ns("birth_date"),
      "Birth Date:",
      value = Sys.Date() - 365 * 25,  # Default: 25 years ago
      max = Sys.Date(),
      format = "yyyy-mm-dd",
      width = "100%"
    ),

    # Time Input with flexible format
    textInput(
      ns("birth_time"),
      "Birth Time (HH:MM):",
      value = "12:00",
      placeholder = "14:30",
      width = "100%"
    ),

    # Location input method selector
    radioButtons(
      ns("location_method"),
      "Location Input Method:",
      choices = c(
        "City/Address" = "city",
        "Coordinates" = "coords"
      ),
      selected = "city",
      inline = TRUE
    ),

    # Conditional UI based on location method
    conditionalPanel(
      condition = sprintf("input['%s'] == 'city'", ns("location_method")),
      textInput(
        ns("location_city"),
        "City/Address:",
        value = "",
        placeholder = "e.g., New York, USA",
        width = "100%"
      )
    ),

    conditionalPanel(
      condition = sprintf("input['%s'] == 'coords'", ns("location_method")),
      fluidRow(
        column(6,
          numericInput(
            ns("latitude"),
            "Latitude:",
            value = 40.7128,
            min = -90,
            max = 90,
            step = 0.0001,
            width = "100%"
          )
        ),
        column(6,
          numericInput(
            ns("longitude"),
            "Longitude:",
            value = -74.0060,
            min = -180,
            max = 180,
            step = 0.0001,
            width = "100%"
          )
        )
      )
    ),

    # House system selector
    selectInput(
      ns("house_system"),
      "House System:",
      choices = c(
        "Placidus" = "P",
        "Equal" = "E",
        "Whole Sign" = "W",
        "Porphyry" = "O"
      ),
      selected = "P",
      width = "100%"
    ),

    # Submit button
    div(
      class = "form-submit-container",
      actionButton(
        ns("submit"),
        "Calculate Birth Chart",
        class = "btn-primary btn-lg w-100",
        icon = icon("calculator")
      )
    ),

    # Validation messages
    uiOutput(ns("validation_msg"))
  )
}

#' Input Form Server
#'
#' @param id Module namespace ID
#' @param set_values Optional reactive carrying list(values, nonce): when it
#'   fires, the form widgets are repopulated from `values` (same fields as
#'   the returned form data: date, time, location_method, location,
#'   latitude, longitude, house_system) and any stale validation message is
#'   cleared. Used by the saved-charts loader; the nonce lets the same
#'   chart be loaded twice in a row.
#'
#' @return Reactive containing validated form data
inputFormServer <- function(id, set_values = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Reactive value to store validated data
    form_data <- reactiveVal(NULL)

    # Validation message output
    output$validation_msg <- renderUI({
      NULL
    })

    # Repopulate the form widgets from externally supplied values
    # (e.g. loading a saved chart), so what the form shows always matches
    # the chart being displayed
    if (!is.null(set_values)) {
      observeEvent(set_values(), {
        v <- set_values()$values
        req(v)

        if (!is.null(v$date)) {
          updateDateInput(session, "birth_date", value = as.Date(v$date))
        }
        if (!is.null(v$time)) {
          updateTextInput(session, "birth_time", value = v$time)
        }
        if (!is.null(v$location_method)) {
          updateRadioButtons(session, "location_method", selected = v$location_method)
        }
        if (!is.null(v$location)) {
          updateTextInput(session, "location_city", value = v$location)
        }
        if (!is.null(v$latitude)) {
          updateNumericInput(session, "latitude", value = v$latitude)
        }
        if (!is.null(v$longitude)) {
          updateNumericInput(session, "longitude", value = v$longitude)
        }
        if (!is.null(v$house_system)) {
          updateSelectInput(session, "house_system", selected = v$house_system)
        }

        # Clear any stale success/error alert from a previous submission
        output$validation_msg <- renderUI(NULL)
      })
    }

    # Handle form submission
    observeEvent(input$submit, {
      # Validate inputs
      validation <- validate_birth_input(
        date = input$birth_date,
        time = input$birth_time,
        location_method = input$location_method,
        city = input$location_city,
        lat = input$latitude,
        lon = input$longitude
      )

      if (!validation$valid) {
        # Show error message
        output$validation_msg <- renderUI({
          div(class = "alert alert-danger mt-3", validation$message)
        })
        return(NULL)
      }

      # Clear any previous errors
      output$validation_msg <- renderUI(NULL)

      # Parse time
      time_parsed <- parse_time_input(input$birth_time)

      # Prepare data
      form_data(list(
        date = input$birth_date,
        time = time_parsed,
        location_method = input$location_method,
        location = if(input$location_method == "city") input$location_city else NULL,
        latitude = if(input$location_method == "coords") input$latitude else NULL,
        longitude = if(input$location_method == "coords") input$longitude else NULL,
        house_system = input$house_system
      ))

      # Show success feedback
      output$validation_msg <- renderUI({
        div(class = "alert alert-success mt-3",
            icon("check"), " Calculating your birth chart...")
      })
    })

    # Return reactive with form data
    return(form_data)
  })
}

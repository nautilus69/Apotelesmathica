# Saved Charts Module
# Compact section for the Birth Information card: save the current chart's
# inputs under a name and load/delete previously saved charts.
#
# Only chart INPUTS are persisted (see R/storage/charts.R); loading a chart
# recomputes it via the on_load callback so calculation-engine improvements
# apply to old saves. Load/Delete links use Shiny.setInputValue on a fixed
# namespaced input, so a single observeEvent per action survives list
# re-renders without duplicating observers.

#' Saved Charts UI
#'
#' @param id Module namespace ID
#'
#' @return Shiny UI elements
savedChartsUI <- function(id) {
  ns <- NS(id)

  div(
    class = "saved-charts-section",
    tags$hr(),
    h6("Saved Charts", class = "saved-charts-title"),

    # Save row: name + button (enabled only when signed in with a chart)
    div(
      class = "saved-charts-save-row",
      textInput(
        ns("chart_name"),
        label = NULL,
        placeholder = "Chart name",
        width = "100%"
      ),
      actionButton(
        ns("save_chart"),
        "Save chart",
        class = "btn-secondary btn-sm w-100",
        icon = icon("floppy-disk")
      )
    ),
    uiOutput(ns("save_hint")),

    # Saved charts list
    uiOutput(ns("chart_list"))
  )
}

#' Saved Charts Server
#'
#' @param id Module namespace ID
#' @param birth_data Reactive holding the current chart
#'   (list(input, coordinates, calculations)) or NULL
#' @param current_user Reactive holding the signed-in user
#'   (list(user_id, email)) or NULL
#' @param on_load Callback taking the parsed saved-input list; the caller
#'   recomputes the chart from these inputs
#'
#' @return NULL (side effects only)
savedChartsServer <- function(id, birth_data, current_user, on_load) {
  moduleServer(id, function(input, output, session) {

    ns <- session$ns

    # Bumped after save/delete so the list re-renders
    refresh_trigger <- reactiveVal(0)

    # --- Save row state ------------------------------------------------------

    can_save <- reactive({
      !is.null(current_user()) && !is.null(birth_data())
    })

    observe({
      shinyjs::toggleState("save_chart", condition = can_save())
    })

    output$save_hint <- renderUI({
      if (is.null(current_user())) {
        div(class = "saved-charts-hint text-muted", "Sign in to save charts.")
      } else if (is.null(birth_data())) {
        div(class = "saved-charts-hint text-muted", "Calculate a chart first.")
      } else {
        NULL
      }
    })

    # --- Save ----------------------------------------------------------------

    observeEvent(input$save_chart, {
      req(can_save())

      data <- birth_data()
      user <- current_user()

      # Persist the form inputs plus the RESOLVED coordinates, so loading a
      # saved chart never needs to re-geocode the location string.
      chart_input <- data$input
      chart_input$latitude <- data$coordinates$lat
      chart_input$longitude <- data$coordinates$lon

      name <- trimws(input$chart_name %||% "")
      if (!nzchar(name)) {
        name <- sprintf("Chart %s %s",
                        format(chart_input$date, "%Y-%m-%d"),
                        chart_input$time %||% "")
        name <- trimws(name)
      }

      result <- save_chart(user$user_id, name, chart_input)

      if (isTRUE(result$success)) {
        updateTextInput(session, "chart_name", value = "")
        showNotification("Chart saved.", type = "message", duration = 3)
        refresh_trigger(refresh_trigger() + 1)
      } else {
        showNotification(result$message, type = "error", duration = 5)
      }
    })

    # --- Saved charts list ---------------------------------------------------

    output$chart_list <- renderUI({
      refresh_trigger()  # re-render after save/delete

      user <- current_user()
      if (is.null(user)) return(NULL)

      charts <- list_charts(user$user_id)

      if (nrow(charts) == 0) {
        return(div(class = "saved-charts-hint text-muted", "No saved charts yet."))
      }

      # Load/Delete links set fixed namespaced inputs via Shiny.setInputValue,
      # so the two observeEvents below survive re-renders without duplication.
      rows <- lapply(seq_len(nrow(charts)), function(i) {
        chart_id <- charts$id[i]

        div(
          class = "saved-chart-row",
          div(
            class = "saved-chart-meta",
            span(class = "saved-chart-name", charts$name[i]),
            span(class = "saved-chart-date text-muted", charts$created_at[i])
          ),
          div(
            class = "saved-chart-actions",
            tags$a(
              href = "#",
              class = "action-button saved-chart-load",
              onclick = sprintf(
                "Shiny.setInputValue('%s', %d, {priority: 'event'}); return false;",
                ns("load_chart_id"), chart_id
              ),
              "Load"
            ),
            tags$a(
              href = "#",
              class = "action-button saved-chart-delete text-danger",
              onclick = sprintf(
                "if (confirm('Delete this saved chart?')) { Shiny.setInputValue('%s', %d, {priority: 'event'}); } return false;",
                ns("delete_chart_id"), chart_id
              ),
              "Delete"
            )
          )
        )
      })

      div(class = "saved-charts-list", rows)
    })

    # --- Load ----------------------------------------------------------------

    observeEvent(input$load_chart_id, {
      user <- current_user()
      req(user)

      # get_chart filters by BOTH ids, so a stale/forged id from another
      # user's chart returns NULL
      chart_input <- get_chart(input$load_chart_id, user$user_id)

      if (is.null(chart_input)) {
        showNotification("Could not load that chart.", type = "error", duration = 5)
        return()
      }

      on_load(chart_input)
    })

    # --- Delete --------------------------------------------------------------

    observeEvent(input$delete_chart_id, {
      user <- current_user()
      req(user)

      delete_chart(input$delete_chart_id, user$user_id)
      refresh_trigger(refresh_trigger() + 1)
    })
  })
}

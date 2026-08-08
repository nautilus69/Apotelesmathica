# Saved Charts Storage Layer
# Persistence for users' saved birth-chart INPUTS.
#
# Only the chart inputs (date, time, location, coordinates, house system)
# are stored — never the computed positions. Charts are recomputed on load,
# so improvements to the calculation engine automatically apply to old
# saved charts. All SQL goes through DBI parameterized queries, and every
# read/delete filters by BOTH chart id AND user id so users can never
# access another user's charts.

#' Save a chart for a user
#'
#' Persists the chart INPUTS (not computed results) as JSON in the
#' saved_charts table.
#'
#' @param user_id Owning user's id (integer)
#' @param name Display name for the saved chart
#' @param chart_input List of chart inputs: date, time, location_method,
#'   location, latitude, longitude, house_system. Extra elements are ignored.
#' @param db_path Optional database path, threaded to with_db (used by tests)
#'
#' @return list(success = logical, chart_id = integer or NULL, message = character)
save_chart <- function(user_id, name, chart_input, db_path = NULL) {

  if (is.null(user_id) || !is.numeric(user_id) || length(user_id) != 1) {
    return(list(success = FALSE, chart_id = NULL, message = "A signed-in user is required to save charts."))
  }

  name <- trimws(name %||% "")
  if (!nzchar(name)) {
    return(list(success = FALSE, chart_id = NULL, message = "Please provide a name for the chart."))
  }
  # Bound stored size (a scripted client could otherwise persist huge rows)
  name <- substr(name, 1, 100)

  if (is.null(chart_input) || !is.list(chart_input)) {
    return(list(success = FALSE, chart_id = NULL, message = "No chart data to save."))
  }

  # Persist only the known input fields (never computed results).
  # [[ indexing is used deliberately: unlike $, it never partial-matches
  # (e.g. a missing "location" must not pick up "location_method").
  to_store <- list(
    date            = if (!is.null(chart_input[["date"]])) as.character(chart_input[["date"]]) else NULL,
    time            = chart_input[["time"]],
    location_method = chart_input[["location_method"]],
    location        = chart_input[["location"]],
    latitude        = chart_input[["latitude"]],
    longitude       = chart_input[["longitude"]],
    house_system    = chart_input[["house_system"]]
  )

  chart_json <- as.character(jsonlite::toJSON(to_store, auto_unbox = TRUE, null = "null"))

  with_db(function(con) {

    DBI::dbExecute(
      con,
      "INSERT INTO saved_charts (user_id, name, chart_json, created_at) VALUES (?, ?, ?, ?)",
      params = list(
        as.integer(user_id),
        name,
        chart_json,
        format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")
      )
    )

    new_id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1]

    list(success = TRUE, chart_id = as.integer(new_id), message = "Chart saved.")
  }, db_path = db_path)
}

#' List a user's saved charts
#'
#' @param user_id Owning user's id
#' @param db_path Optional database path, threaded to with_db (used by tests)
#'
#' @return data.frame with columns id, name, created_at (newest first)
list_charts <- function(user_id, db_path = NULL) {

  if (is.null(user_id) || !is.numeric(user_id) || length(user_id) != 1) {
    return(data.frame(id = integer(0), name = character(0), created_at = character(0),
                      stringsAsFactors = FALSE))
  }

  with_db(function(con) {
    DBI::dbGetQuery(
      con,
      "SELECT id, name, created_at FROM saved_charts WHERE user_id = ? ORDER BY id DESC",
      params = list(as.integer(user_id))
    )
  }, db_path = db_path)
}

#' Load a saved chart's inputs
#'
#' Filters by BOTH chart_id AND user_id so a user can never read another
#' user's saved charts.
#'
#' @param chart_id Saved chart id
#' @param user_id Owning user's id
#' @param db_path Optional database path, threaded to with_db (used by tests)
#'
#' @return Parsed input list (date coerced back to Date), or NULL if no
#'   chart with that id belongs to that user
get_chart <- function(chart_id, user_id, db_path = NULL) {

  if (is.null(chart_id) || is.null(user_id)) return(NULL)

  row <- with_db(function(con) {
    DBI::dbGetQuery(
      con,
      "SELECT chart_json FROM saved_charts WHERE id = ? AND user_id = ?",
      params = list(as.integer(chart_id), as.integer(user_id))
    )
  }, db_path = db_path)

  if (nrow(row) == 0) return(NULL)

  parsed <- jsonlite::fromJSON(row$chart_json[1], simplifyVector = TRUE)

  # Restore R types the app expects
  if (!is.null(parsed$date)) {
    parsed$date <- as.Date(parsed$date)
  }

  parsed
}

#' Delete a saved chart
#'
#' Filters by BOTH chart_id AND user_id: deleting a chart that belongs to
#' another user is a no-op.
#'
#' @param chart_id Saved chart id
#' @param user_id Owning user's id
#' @param db_path Optional database path, threaded to with_db (used by tests)
#'
#' @return Invisibly, the number of rows deleted (0 or 1)
delete_chart <- function(chart_id, user_id, db_path = NULL) {

  if (is.null(chart_id) || is.null(user_id)) return(invisible(0L))

  deleted <- with_db(function(con) {
    DBI::dbExecute(
      con,
      "DELETE FROM saved_charts WHERE id = ? AND user_id = ?",
      params = list(as.integer(chart_id), as.integer(user_id))
    )
  }, db_path = db_path)

  invisible(as.integer(deleted))
}

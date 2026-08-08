# Database Storage Layer
# SQLite-backed persistence for user accounts and saved charts.
#
# SQLite is the local / single-instance store for this app. The layer is
# deliberately thin and uses only standard DBI calls with parameterized
# queries, so it should port to Postgres (or another DBI backend) simply by
# swapping the connection returned from get_db_connection().

#' Get a database connection
#'
#' Opens a connection to the application's SQLite database, creating the
#' containing directory if needed. Foreign key enforcement is enabled on
#' every connection (SQLite disables it by default).
#'
#' @param db_path Optional path to the SQLite file. Defaults to the
#'   APOTELESMATHICA_DB environment variable, falling back to
#'   "data/apotelesmathica.sqlite".
#'
#' @return A DBI connection object
get_db_connection <- function(db_path = NULL) {

  db_path <- db_path %||% Sys.getenv("APOTELESMATHICA_DB", "data/apotelesmathica.sqlite")

  db_dir <- dirname(db_path)
  if (!dir.exists(db_dir)) {
    dir.create(db_dir, recursive = TRUE)
  }

  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)

  # SQLite requires this per-connection; a no-op on backends that
  # enforce foreign keys natively
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON")

  return(con)
}

#' Initialize database schema
#'
#' Creates the users and saved_charts tables if they do not already exist.
#' Safe to call on every connection.
#'
#' @param con A DBI connection
#'
#' @return Invisibly, the connection
init_db_schema <- function(con) {

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS users (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      email TEXT UNIQUE NOT NULL COLLATE NOCASE,
      password_hash TEXT NOT NULL,
      created_at TEXT NOT NULL
    )
  ")

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS saved_charts (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      user_id INTEGER NOT NULL REFERENCES users(id),
      name TEXT NOT NULL,
      chart_json TEXT NOT NULL,
      created_at TEXT NOT NULL
    )
  ")

  invisible(con)
}

#' Run a function against the database
#'
#' Opens a connection, ensures the schema exists, runs fn(con), and always
#' disconnects (via on.exit) even if fn throws an error.
#'
#' @param fn Function taking a single DBI connection argument
#' @param db_path Optional path to the SQLite file (see get_db_connection)
#'
#' @return The value returned by fn(con)
with_db <- function(fn, db_path = NULL) {

  con <- get_db_connection(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  init_db_schema(con)

  fn(con)
}

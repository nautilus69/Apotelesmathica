# Authentication Utilities
# User registration and login verification.
#
# Passwords are hashed with sodium::password_store (scrypt) and never
# stored or logged in plaintext. All SQL goes through DBI parameterized
# queries. verify_user() returns the same generic message for an unknown
# email and a wrong password so the API does not leak which emails exist.

#' Validate an email address format
#'
#' @param email Email address string
#'
#' @return TRUE if the email looks structurally valid
is_valid_email <- function(email) {
  if (is.null(email) || !is.character(email) || length(email) != 1) {
    return(FALSE)
  }
  grepl("^[^\\s@]+@[^\\s@]+\\.[^\\s@]+$", trimws(email), perl = TRUE)
}

#' Register a new user account
#'
#' @param email Email address (stored case-insensitively unique)
#' @param password Plaintext password (min 8 characters); only its
#'   sodium hash is persisted
#' @param db_path Optional database path, threaded to with_db (used by tests)
#'
#' @return list(success = logical, message = character, user_id = integer or NULL)
register_user <- function(email, password, db_path = NULL) {

  email <- trimws(email %||% "")

  if (!is_valid_email(email)) {
    return(list(success = FALSE, message = "Please enter a valid email address.", user_id = NULL))
  }

  if (is.null(password) || !is.character(password) || nchar(password) < 8) {
    return(list(success = FALSE, message = "Password must be at least 8 characters long.", user_id = NULL))
  }

  with_db(function(con) {

    existing <- DBI::dbGetQuery(
      con,
      "SELECT id FROM users WHERE email = ?",
      params = list(email)
    )

    if (nrow(existing) > 0) {
      return(list(
        success = FALSE,
        message = "An account with this email already exists. Please sign in instead.",
        user_id = NULL
      ))
    }

    password_hash <- sodium::password_store(password)

    DBI::dbExecute(
      con,
      "INSERT INTO users (email, password_hash, created_at) VALUES (?, ?, ?)",
      params = list(email, password_hash, format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"))
    )

    new_id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1]

    list(success = TRUE, message = "Account created successfully.", user_id = as.integer(new_id))
  }, db_path = db_path)
}

#' Verify user credentials
#'
#' Uses the same generic failure message for an unknown email and a wrong
#' password, so callers cannot tell which emails are registered.
#'
#' @param email Email address
#' @param password Plaintext password to check against the stored hash
#' @param db_path Optional database path, threaded to with_db (used by tests)
#'
#' @return list(success = logical, user_id = integer or NULL, message = character)
verify_user <- function(email, password, db_path = NULL) {

  generic_failure <- list(
    success = FALSE,
    user_id = NULL,
    message = "Invalid email or password."
  )

  email <- trimws(email %||% "")

  if (!nzchar(email) || is.null(password) || !is.character(password) || !nzchar(password)) {
    return(generic_failure)
  }

  with_db(function(con) {

    row <- DBI::dbGetQuery(
      con,
      "SELECT id, password_hash FROM users WHERE email = ?",
      params = list(email)
    )

    if (nrow(row) == 0) {
      return(generic_failure)
    }

    if (!isTRUE(sodium::password_verify(row$password_hash[1], password))) {
      return(generic_failure)
    }

    list(success = TRUE, user_id = as.integer(row$id[1]), message = "Signed in successfully.")
  }, db_path = db_path)
}

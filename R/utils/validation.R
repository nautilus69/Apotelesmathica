# Validation Utilities
# Input validation functions

#' Validate birth input data
#'
#' @param date Birth date
#' @param time Birth time string
#' @param location_method Method used for location input
#' @param city City/address string
#' @param lat Latitude
#' @param lon Longitude
#'
#' @return List with valid (TRUE/FALSE) and message
validate_birth_input <- function(date, time, location_method, city = NULL, lat = NULL, lon = NULL) {

  # Validate date
  if (is.null(date) || is.na(date)) {
    return(list(valid = FALSE, message = "Please enter a valid birth date."))
  }

  if (date > Sys.Date()) {
    return(list(valid = FALSE, message = "Birth date cannot be in the future."))
  }

  # Validate time
  time_validation <- validate_time_input(time)
  if (!time_validation$valid) {
    return(time_validation)
  }

  # Validate location based on method
  if (location_method == "city") {
    if (is.null(city) || nchar(trimws(city)) == 0) {
      return(list(valid = FALSE, message = "Please enter a city or address."))
    }
  } else if (location_method == "coords") {
    if (is.null(lat) || is.null(lon)) {
      return(list(valid = FALSE, message = "Please enter both latitude and longitude."))
    }

    if (!validate_coordinates(lat, lon)) {
      return(list(valid = FALSE, message = "Invalid coordinates. Latitude must be between -90 and 90, longitude between -180 and 180."))
    }
  } else {
    return(list(valid = FALSE, message = "Invalid location method."))
  }

  return(list(valid = TRUE, message = "Validation successful"))
}

#' Validate time input
#'
#' @param time Time string in HH:MM format
#'
#' @return List with valid and message
validate_time_input <- function(time) {

  if (is.null(time) || nchar(trimws(time)) == 0) {
    return(list(valid = FALSE, message = "Please enter a birth time."))
  }

  # Check format
  if (!grepl("^\\d{1,2}:\\d{2}$", time)) {
    return(list(valid = FALSE, message = "Time must be in HH:MM format (e.g., 14:30)."))
  }

  # Parse and validate
  parts <- as.numeric(strsplit(time, ":")[[1]])
  hour <- parts[1]
  minute <- parts[2]

  if (hour < 0 || hour > 23) {
    return(list(valid = FALSE, message = "Hour must be between 0 and 23."))
  }

  if (minute < 0 || minute > 59) {
    return(list(valid = FALSE, message = "Minute must be between 0 and 59."))
  }

  return(list(valid = TRUE, message = "Time is valid"))
}

#' Parse time input to standardized format
#'
#' @param time Time string
#'
#' @return Formatted time string HH:MM
parse_time_input <- function(time) {

  parts <- as.numeric(strsplit(time, ":")[[1]])
  sprintf("%02d:%02d", parts[1], parts[2])
}

#' Validate date range
#'
#' @param date Date to validate
#' @param min_date Minimum allowed date
#' @param max_date Maximum allowed date
#'
#' @return TRUE if valid, FALSE otherwise
validate_date_range <- function(date, min_date = as.Date("1800-01-01"), max_date = Sys.Date()) {

  if (is.null(date) || is.na(date)) return(FALSE)

  date >= min_date && date <= max_date
}

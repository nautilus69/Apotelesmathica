# Coordinate and Location Utilities
# Handles geocoding and timezone detection

#' Get coordinates from location
#'
#' @param location City or address string (optional if lat/lon provided)
#' @param lat Latitude (optional if location provided)
#' @param lon Longitude (optional if location provided)
#'
#' @return List with lat, lon, timezone, and location name
get_coordinates <- function(location = NULL, lat = NULL, lon = NULL) {

  # If coordinates provided directly, use them
  if (!is.null(lat) && !is.null(lon)) {
    timezone <- get_timezone(lat, lon)

    return(list(
      lat = lat,
      lon = lon,
      timezone = timezone,
      location = sprintf("%.4f°, %.4f°", lat, lon)
    ))
  }

  # Otherwise, geocode the location
  if (!is.null(location) && nchar(location) > 0) {

    # Use tidygeocoder to get coordinates
    tryCatch({
      result <- tidygeocoder::geo(
        address = location,
        method = "osm",  # OpenStreetMap (free, no API key needed)
        full_results = FALSE
      )

      if (!is.na(result$lat) && !is.na(result$long)) {
        timezone <- get_timezone(result$lat, result$long)

        return(list(
          lat = result$lat,
          lon = result$long,
          timezone = timezone,
          location = location
        ))
      }
    }, error = function(e) {
      warning("Geocoding failed: ", e$message)
    })
  }

  # Default to Greenwich if nothing else works
  return(list(
    lat = 51.4769,
    lon = -0.0005,
    timezone = "Europe/London",
    location = "Greenwich, UK (default)"
  ))
}

#' Get timezone from coordinates
#'
#' @param lat Latitude
#' @param lon Longitude
#'
#' @return Timezone string
get_timezone <- function(lat, lon) {

  tryCatch({
    # Use lutz package for timezone lookup.
    # "fast" uses lutz's bundled data ("accurate" would require the sf package).
    tz <- lutz::tz_lookup_coords(lat, lon, method = "fast", warn = FALSE)
    return(tz)
  }, error = function(e) {
    warning("Timezone lookup failed: ", e$message)
    return("UTC")
  })
}

#' Validate coordinates
#'
#' @param lat Latitude
#' @param lon Longitude
#'
#' @return TRUE if valid, FALSE otherwise
validate_coordinates <- function(lat, lon) {

  if (is.null(lat) || is.null(lon)) return(FALSE)
  if (!is.numeric(lat) || !is.numeric(lon)) return(FALSE)
  if (lat < -90 || lat > 90) return(FALSE)
  if (lon < -180 || lon > 180) return(FALSE)

  return(TRUE)
}

#' Convert decimal degrees to DMS (Degrees, Minutes, Seconds)
#'
#' @param decimal Decimal degrees
#'
#' @return Character string in DMS format
decimal_to_dms <- function(decimal) {

  degrees <- floor(abs(decimal))
  minutes <- floor((abs(decimal) - degrees) * 60)
  seconds <- round(((abs(decimal) - degrees) * 60 - minutes) * 60, 1)

  direction <- if (decimal >= 0) "N" else "S"

  sprintf("%d°%d'%.1f\"%s", degrees, minutes, seconds, direction)
}

#' Convert decimal degrees to zodiac position
#'
#' @param longitude Ecliptic longitude in degrees
#'
#' @return Character string with sign and degrees
longitude_to_zodiac <- function(longitude) {

  signs <- c("Aries", "Taurus", "Gemini", "Cancer", "Leo", "Virgo",
             "Libra", "Scorpio", "Sagittarius", "Capricorn", "Aquarius", "Pisces")

  sign_index <- floor(longitude / 30) + 1
  degrees_in_sign <- longitude %% 30

  sprintf("%s %.2f°", signs[sign_index], degrees_in_sign)
}

# Coordinate and Location Utilities
# Handles geocoding and timezone detection.
# Geocoding and timezone lookups are memoised (per-process, in-memory cache)
# so repeated identical queries within a session do not re-hit the OSM API
# or recompute the timezone.

#' Normalize a location string for geocoding
#'
#' Trims leading/trailing whitespace and collapses repeated internal
#' whitespace to a single space so trivially-different inputs
#' (e.g. "London,  UK " vs "London, UK") share a cache entry.
#'
#' @param location Raw location string
#'
#' @return Normalized location string
normalize_location <- function(location) {
  location <- gsub("\\s+", " ", location)
  trimws(location)
}

#' Geocode a location string (uncached implementation)
#'
#' @param location Normalized city or address string
#'
#' @return List with lat and lon, or NULL if geocoding failed
geocode_location_impl <- function(location) {

  # Use tidygeocoder to get coordinates
  tryCatch({
    result <- tidygeocoder::geo(
      address = location,
      method = "osm",  # OpenStreetMap (free, no API key needed)
      full_results = FALSE
    )

    if (!is.na(result$lat) && !is.na(result$long)) {
      return(list(lat = result$lat, lon = result$long))
    }
    NULL
  }, error = function(e) {
    warning("Geocoding failed: ", e$message)
    NULL
  })
}

#' Timezone lookup from coordinates (uncached implementation)
#'
#' @param lat Latitude
#' @param lon Longitude
#'
#' @return Timezone string ("UTC" on failure)
timezone_lookup_impl <- function(lat, lon) {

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

# Memoised wrappers. The cache lives in this process's memory only
# (per-process), so a fresh R session or container starts with an
# empty cache. Note: failed lookups (NULL / "UTC" fallbacks) are also
# cached for the lifetime of the process.
geocode_location_cached <- memoise::memoise(geocode_location_impl)
timezone_lookup_cached <- memoise::memoise(timezone_lookup_impl)

#' Get coordinates from location
#'
#' Results are cached per process via memoise, keyed on the normalized
#' location string (or lat/lon pair), so repeated identical queries do
#' not re-hit the OSM geocoding API.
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

  # Otherwise, geocode the location (cached per process)
  if (!is.null(location) && nchar(location) > 0) {

    location <- normalize_location(location)

    if (nchar(location) > 0) {
      result <- geocode_location_cached(location)

      # Do not let a transient failure (network outage, OSM hiccup) stick
      # for the process lifetime: drop the cache so the next attempt retries.
      # Successful lookups stay cached.
      if (is.null(result)) {
        memoise::forget(geocode_location_cached)
      }

      if (!is.null(result)) {
        timezone <- get_timezone(result$lat, result$lon)

        return(list(
          lat = result$lat,
          lon = result$lon,
          timezone = timezone,
          location = location
        ))
      }
    }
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
#' Results are cached per process via memoise, keyed on the lat/lon
#' pair, so repeated identical lookups are not recomputed.
#'
#' @param lat Latitude
#' @param lon Longitude
#'
#' @return Timezone string
get_timezone <- function(lat, lon) {
  timezone_lookup_cached(lat, lon)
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

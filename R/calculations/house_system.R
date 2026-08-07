# House System Calculations
# Calculates astrological houses using the pure-R ephemeris.

#' Calculate houses for birth chart
#'
#' Supported systems: "P" Placidus (default; falls back to Porphyry at
#' extreme latitudes), "O" Porphyrius, "E" Equal (from Ascendant),
#' "W" Whole Sign. Unsupported codes fall back to Placidus.
#'
#' @param jd Julian Day
#' @param latitude Geographic latitude
#' @param longitude Geographic longitude
#' @param house_system House system to use (default: "P" for Placidus)
#'
#' @return List with house cusps and angles
calculate_houses_system <- function(jd, latitude, longitude, house_system = "P") {

  base <- compute_placidus_houses(jd, latitude, longitude)
  cusps <- base$cusps

  if (house_system == "E") {
    # Equal houses from the Ascendant
    cusps <- (base$ascendant + (0:11) * 30) %% 360
  } else if (house_system == "W") {
    # Whole Sign: house 1 spans the entire rising sign
    start <- floor(base$ascendant / 30) * 30
    cusps <- (start + (0:11) * 30) %% 360
  } else if (house_system == "O") {
    # Porphyry: trisect the ecliptic arcs between the angles
    asc <- base$ascendant
    ic <- (base$mc + 180) %% 360
    dsc <- (asc + 180) %% 360
    arc1 <- (ic - asc) %% 360
    arc4 <- (asc - base$mc) %% 360
    cusps <- numeric(12)
    cusps[1] <- asc
    cusps[2] <- (asc + arc1 / 3) %% 360
    cusps[3] <- (asc + 2 * arc1 / 3) %% 360
    cusps[4] <- ic
    cusps[10] <- base$mc
    cusps[11] <- (base$mc + arc4 / 3) %% 360
    cusps[12] <- (base$mc + 2 * arc4 / 3) %% 360
    cusps[5:9] <- (cusps[c(11, 12, 1, 2, 3)] + 180) %% 360
    cusps[7] <- dsc
  } else if (house_system != "P") {
    warning("House system '", house_system, "' not supported; using Placidus.")
    house_system <- "P"
  }

  return(list(
    cusp = cusps,
    ascendant = base$ascendant,
    mc = base$mc,
    armc = base$armc,
    vertex = base$vertex,
    equatorial_ascendant = base$equatorial_ascendant,
    system = house_system
  ))
}

#' Get house position for a given longitude
#'
#' @param longitude Planet longitude in degrees
#' @param house_cusps Vector of 12 house cusps
#'
#' @return House number (1-12)
get_house_position <- function(longitude, house_cusps) {

  # Normalize longitude
  longitude <- longitude %% 360

  # Find which house the planet is in
  for (i in 1:12) {
    cusp_start <- house_cusps[i]
    cusp_end <- if (i < 12) house_cusps[i + 1] else house_cusps[1]

    # Handle wrap-around at 360/0 degrees
    if (cusp_start > cusp_end) {
      if (longitude >= cusp_start || longitude < cusp_end) {
        return(i)
      }
    } else {
      if (longitude >= cusp_start && longitude < cusp_end) {
        return(i)
      }
    }
  }

  return(1)  # Default to 1st house
}

#' Get house system name
#'
#' @param code House system code
#'
#' @return Full name of house system
get_house_system_name <- function(code) {
  house_systems <- list(
    "P" = "Placidus",
    "K" = "Koch",
    "O" = "Porphyrius",
    "R" = "Regiomontanus",
    "C" = "Campanus",
    "E" = "Equal",
    "W" = "Whole Sign"
  )

  return(house_systems[[code]] %||% "Unknown")
}

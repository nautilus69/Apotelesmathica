# House System Calculations
# Calculates astrological houses using various house systems

#' Calculate houses for birth chart
#'
#' @param jd Julian Day
#' @param latitude Geographic latitude
#' @param longitude Geographic longitude
#' @param house_system House system to use (default: "P" for Placidus)
#'
#' @return List with house cusps and angles
calculate_houses_system <- function(jd, latitude, longitude, house_system = "P") {

  # House system codes for swephR:
  # "P" = Placidus (most common)
  # "K" = Koch
  # "O" = Porphyrius
  # "R" = Regiomontanus
  # "C" = Campanus
  # "E" = Equal (from Ascendant)
  # "W" = Whole Sign

  # This would use swephR::swe_houses in production
  # For now, create placeholder calculation

  houses <- calculate_houses_placeholder(jd, latitude, longitude, house_system)

  return(list(
    cusp = houses$cusps,
    ascendant = houses$ascendant,
    mc = houses$mc,
    armc = houses$armc,
    vertex = houses$vertex,
    equatorial_ascendant = houses$equatorial_asc,
    system = house_system
  ))
}

#' Placeholder for house calculation
#' Will be replaced with actual swephR calls
#'
#' @param jd Julian Day
#' @param latitude Geographic latitude
#' @param longitude Geographic longitude
#' @param house_system House system code
#'
#' @return List with house cusps and angles
calculate_houses_placeholder <- function(jd, latitude, longitude, house_system = "P") {
  # This generates reasonable placeholder data
  # In production, this will use: swephR::swe_houses(jd, latitude, longitude, house_system)

  set.seed(floor(jd + latitude + longitude))

  # Generate 12 house cusps (evenly distributed for placeholder)
  base_cusp <- runif(1, 0, 30)
  cusps <- sapply(0:11, function(i) (base_cusp + i * 30) %% 360)

  # Key angles
  ascendant <- cusps[1]  # 1st house cusp
  mc <- cusps[10]        # 10th house cusp (Midheaven)

  list(
    cusps = cusps,
    ascendant = ascendant,
    mc = mc,
    armc = (mc + 90) %% 360,  # ARMC (Right Ascension of MC)
    vertex = (ascendant + 180) %% 360,
    equatorial_asc = ascendant
  )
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

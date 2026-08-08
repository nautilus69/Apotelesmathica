# Data Helper Utilities
# General utility functions for data transformation

#' Null coalescing operator
#'
#' @param x First value
#' @param y Default value if x is NULL
#'
#' @return x if not NULL, otherwise y
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

#' Format angle to readable string
#'
#' @param angle Angle in degrees
#' @param include_sign Include zodiac sign (default: TRUE)
#'
#' @return Formatted string
format_angle <- function(angle, include_sign = TRUE) {

  angle <- angle %% 360

  if (include_sign) {
    sign <- get_zodiac_sign(angle)
    degrees_in_sign <- angle %% 30
    sprintf("%s %.2f°", sign, degrees_in_sign)
  } else {
    sprintf("%.2f°", angle)
  }
}

#' Calculate angular distance between two positions
#'
#' @param angle1 First angle in degrees
#' @param angle2 Second angle in degrees
#'
#' @return Distance in degrees (0-180)
angular_distance <- function(angle1, angle2) {

  diff <- abs(angle1 - angle2)
  if (diff > 180) diff <- 360 - diff

  return(diff)
}

#' Normalize angle to 0-360 range
#'
#' @param angle Angle in degrees
#'
#' @return Normalized angle
normalize_angle <- function(angle) {
  angle %% 360
}

#' Convert chart data to JSON for JavaScript
#'
#' @param chart_data Chart data list
#'
#' @return JSON string
chart_to_json <- function(chart_data) {

  json_data <- list(
    planets = chart_data$planets,
    houses = chart_data$houses,
    aspects = chart_data$aspects
  )

  jsonlite::toJSON(json_data, auto_unbox = TRUE)
}

#' Get planet description
#'
#' @param planet Planet name
#'
#' @return Description string
get_planet_description <- function(planet) {

  descriptions <- list(
    "Sun" = "The Sun represents your core identity, ego, and life force. It shows how you express yourself and what drives you.",
    "Moon" = "The Moon represents your emotions, instincts, and subconscious. It shows how you feel and respond emotionally.",
    "Mercury" = "Mercury represents communication, thinking, and mental processes. It shows how you process information and express ideas.",
    "Venus" = "Venus represents love, beauty, harmony, and values. It shows what you value and how you relate to others.",
    "Mars" = "Mars represents energy, drive, and assertion. It shows how you take action and assert yourself.",
    "Jupiter" = "Jupiter represents expansion, growth, and wisdom. It shows where you find meaning and opportunity.",
    "Saturn" = "Saturn represents structure, discipline, and responsibility. It shows where you face challenges and build mastery.",
    "Uranus" = "Uranus represents innovation, change, and rebellion. It shows where you seek freedom and uniqueness.",
    "Neptune" = "Neptune represents dreams, spirituality, and imagination. It shows your connection to the divine and creative inspiration.",
    "Pluto" = "Pluto represents transformation, power, and regeneration. It shows where you experience deep change and renewal.",
    "North Node" = "The North Node represents your karmic path and soul's direction of growth. It shows the qualities and experiences you are meant to develop in this lifetime.",
    "Lilith" = "Lilith (the Black Moon) represents your raw instincts, repressed desires, and untamed nature. It shows where you refuse to compromise and reclaim your authentic power.",
    "Chiron" = "Chiron represents the wounded healer, your deepest wound and greatest gift. It shows where early pain becomes a source of wisdom and healing for others."
  )

  return(descriptions[[planet]] %||% "No description available.")
}

#' Get zodiac sign description
#'
#' @param sign Sign name
#'
#' @return Description string
get_sign_description <- function(sign) {

  descriptions <- list(
    "Aries" = "Aries is the first sign of the zodiac, representing initiative, courage, and leadership. It's a fire sign ruled by Mars.",
    "Taurus" = "Taurus represents stability, sensuality, and material security. It's an earth sign ruled by Venus.",
    "Gemini" = "Gemini represents communication, versatility, and curiosity. It's an air sign ruled by Mercury.",
    "Cancer" = "Cancer represents emotion, nurturing, and home. It's a water sign ruled by the Moon.",
    "Leo" = "Leo represents creativity, self-expression, and leadership. It's a fire sign ruled by the Sun.",
    "Virgo" = "Virgo represents analysis, service, and perfectionism. It's an earth sign ruled by Mercury.",
    "Libra" = "Libra represents balance, harmony, and relationships. It's an air sign ruled by Venus.",
    "Scorpio" = "Scorpio represents intensity, transformation, and depth. It's a water sign ruled by Mars and Pluto.",
    "Sagittarius" = "Sagittarius represents expansion, philosophy, and adventure. It's a fire sign ruled by Jupiter.",
    "Capricorn" = "Capricorn represents ambition, structure, and achievement. It's an earth sign ruled by Saturn.",
    "Aquarius" = "Aquarius represents innovation, humanitarianism, and independence. It's an air sign ruled by Saturn and Uranus.",
    "Pisces" = "Pisces represents compassion, spirituality, and imagination. It's a water sign ruled by Jupiter and Neptune."
  )

  return(descriptions[[sign]] %||% "No description available.")
}

#' Round to specified decimal places
#'
#' @param x Numeric value
#' @param digits Number of decimal places
#'
#' @return Rounded value
round_decimal <- function(x, digits = 2) {
  round(x, digits)
}

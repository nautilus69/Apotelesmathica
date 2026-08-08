# Chart Generator
# Prepares data structure for chart visualization

#' Generate chart data structure
#'
#' @param planets Data frame with planet positions
#' @param houses List with house cusps
#' @param aspects Data frame with aspects
#'
#' @return List with organized chart data
generate_chart_data <- function(planets, houses, aspects) {

  # Add zodiac sign information to planets
  planets$sign <- sapply(planets$longitude, get_zodiac_sign)
  planets$degrees_in_sign <- planets$longitude %% 30

  # Calculate house positions for planets
  planets$house <- sapply(planets$longitude, function(long) {
    get_house_position(long, houses$cusp)
  })

  # Organize houses
  houses_df <- data.frame(
    number = 1:12,
    cusp = houses$cusp,
    sign = sapply(houses$cusp, get_zodiac_sign),
    stringsAsFactors = FALSE
  )

  # Return organized structure
  return(list(
    planets = planets,
    houses = houses_df,
    aspects = aspects,
    angles = list(
      ascendant = houses$ascendant,
      mc = houses$mc,
      descendant = (houses$ascendant + 180) %% 360,
      ic = (houses$mc + 180) %% 360
    )
  ))
}

#' Get zodiac sign from longitude
#'
#' @param longitude Ecliptic longitude
#'
#' @return Sign name
get_zodiac_sign <- function(longitude) {
  signs <- c("Aries", "Taurus", "Gemini", "Cancer", "Leo", "Virgo",
             "Libra", "Scorpio", "Sagittarius", "Capricorn", "Aquarius", "Pisces")

  sign_index <- (floor(longitude / 30) %% 12) + 1
  return(signs[sign_index])
}

#' Get zodiac sign symbol
#'
#' @param sign Sign name
#'
#' @return Unicode symbol
get_zodiac_symbol <- function(sign) {
  symbols <- list(
    "Aries" = "♈",
    "Taurus" = "♉",
    "Gemini" = "♊",
    "Cancer" = "♋",
    "Leo" = "♌",
    "Virgo" = "♍",
    "Libra" = "♎",
    "Scorpio" = "♏",
    "Sagittarius" = "♐",
    "Capricorn" = "♑",
    "Aquarius" = "♒",
    "Pisces" = "♓"
  )

  return(symbols[[sign]] %||% "")
}

#' Get planet symbol
#'
#' @param planet Planet name
#'
#' @return Unicode symbol
get_planet_symbol <- function(planet) {
  symbols <- list(
    "Sun" = "☉",
    "Moon" = "☽",
    "Mercury" = "☿",
    "Venus" = "♀",
    "Mars" = "♂",
    "Jupiter" = "♃",
    "Saturn" = "♄",
    "Uranus" = "♅",
    "Neptune" = "♆",
    "Pluto" = "♇",
    "North Node" = "☊",
    "Lilith" = "⚸",
    "Chiron" = "⚷"
  )

  return(symbols[[planet]] %||% "")
}

#' Get aspect symbol
#'
#' @param aspect Aspect name
#'
#' @return Symbol or abbreviation
get_aspect_symbol <- function(aspect) {
  symbols <- list(
    "conjunction" = "☌",
    "opposition" = "☍",
    "trine" = "△",
    "square" = "□",
    "sextile" = "⚹",
    "quincunx" = "⚻",
    "semisextile" = "⚺",
    "semisquare" = "∠",
    "sesquiquadrate" = "⚼",
    "quintile" = "Q",
    "septile" = "S"
  )

  return(symbols[[aspect]] %||% "")
}

#' Get color for aspect
#'
#' @param aspect Aspect name
#'
#' @return Hex color code
get_aspect_color <- function(aspect) {
  colors <- list(
    "conjunction" = "#FFD700",  # Gold
    "opposition" = "#FF4444",   # Red
    "trine" = "#44AA44",        # Green
    "square" = "#FF6644",         # Orange-red
    "sextile" = "#4488FF",        # Blue
    "quincunx" = "#5F9EA0",       # Muted teal (cadet blue)
    "semisextile" = "#8FBC8F",    # Muted sage green
    "semisquare" = "#B08888",     # Muted dusty rose
    "sesquiquadrate" = "#A9A9A9", # Muted grey
    "quintile" = "#7FA8A8",       # Muted grey-teal
    "septile" = "#9999AA"         # Muted slate grey
  )

  return(colors[[aspect]] %||% "#888888")
}

# SVG Builder
# Constructs interactive SVG birth chart

#' Build complete birth chart SVG
#'
#' @param planets Data frame with planet positions
#' @param houses List with house information
#' @param aspects Data frame with aspects
#' @param size Chart diameter in pixels
#'
#' @return SVG string
build_chart_svg <- function(planets, houses, aspects, size = 600) {

  # Chart parameters
  center <- size / 2
  outer_radius <- size * 0.45
  zodiac_inner <- outer_radius * 0.85
  zodiac_outer <- outer_radius
  house_inner <- zodiac_inner * 0.85
  planet_radius <- house_inner * 0.70

  # Start SVG
  svg_parts <- c(
    sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" class="birth-chart">',
            size, size)
  )

  # Background circle
  svg_parts <- c(svg_parts,
    sprintf('<circle cx="%d" cy="%d" r="%f" fill="white" stroke="none"/>',
            center, center, outer_radius)
  )

  # Draw zodiac wheel
  svg_parts <- c(svg_parts, build_zodiac_wheel(center, zodiac_inner, zodiac_outer))

  # Draw house divisions
  svg_parts <- c(svg_parts, build_house_divisions(center, house_inner, houses$cusp))

  # Draw aspect lines
  svg_parts <- c(svg_parts, build_aspect_lines(center, planet_radius, planets, aspects))

  # Draw planets
  svg_parts <- c(svg_parts, build_planets(center, planet_radius, planets))

  # Close SVG
  svg_parts <- c(svg_parts, '</svg>')

  return(paste(svg_parts, collapse = "\n"))
}

#' Build zodiac wheel
#'
#' @param center Center coordinate
#' @param inner_radius Inner radius
#' @param outer_radius Outer radius
#'
#' @return SVG string
build_zodiac_wheel <- function(center, inner_radius, outer_radius) {

  signs <- c("Aries", "Taurus", "Gemini", "Cancer", "Leo", "Virgo",
             "Libra", "Scorpio", "Sagittarius", "Capricorn", "Aquarius", "Pisces")

  svg_parts <- c('<g class="zodiac-wheel">')

  for (i in 1:12) {
    # Calculate angles (starting from Aries at 0°)
    start_angle <- (i - 1) * 30 - 90  # -90 to start at top
    end_angle <- i * 30 - 90

    # Create path for zodiac segment
    path <- create_arc_path(center, center, inner_radius, outer_radius,
                            start_angle, end_angle)

    # Alternate colors for visual distinction
    fill_color <- if (i %% 2 == 0) "#F5F5F5" else "#FAFAFA"

    svg_parts <- c(svg_parts,
      sprintf('<path d="%s" fill="%s" stroke="#CCCCCC" stroke-width="1" class="zodiac-segment" data-sign="%s"/>',
              path, fill_color, signs[i])
    )

    # Add zodiac symbol
    symbol_angle <- (start_angle + end_angle) / 2
    symbol_radius <- (inner_radius + outer_radius) / 2
    symbol_x <- center + symbol_radius * cos(symbol_angle * pi / 180)
    symbol_y <- center + symbol_radius * sin(symbol_angle * pi / 180)

    svg_parts <- c(svg_parts,
      sprintf('<text x="%f" y="%f" text-anchor="middle" dominant-baseline="middle" class="zodiac-symbol" data-sign="%s">%s</text>',
              symbol_x, symbol_y, signs[i], get_zodiac_symbol(signs[i]))
    )
  }

  svg_parts <- c(svg_parts, '</g>')
  return(paste(svg_parts, collapse = "\n"))
}

#' Build house divisions
#'
#' @param center Center coordinate
#' @param radius Radius for house lines
#' @param cusps Vector of house cusps
#'
#' @return SVG string
build_house_divisions <- function(center, radius, cusps) {

  svg_parts <- c('<g class="house-lines">')

  for (i in 1:12) {
    # Convert cusp angle to radians (subtract 90 to start from top)
    angle <- (cusps[i] - 90) * pi / 180

    # Calculate line endpoints
    x1 <- center
    y1 <- center
    x2 <- center + radius * cos(angle)
    y2 <- center + radius * sin(angle)

    # Emphasize angular houses (1, 4, 7, 10)
    stroke_width <- if (i %in% c(1, 4, 7, 10)) 2 else 1
    stroke_color <- if (i %in% c(1, 4, 7, 10)) "#4A5899" else "#AAAAAA"

    svg_parts <- c(svg_parts,
      sprintf('<line x1="%f" y1="%f" x2="%f" y2="%f" stroke="%s" stroke-width="%d" class="house-line" data-house="%d"/>',
              x1, y1, x2, y2, stroke_color, stroke_width, i)
    )

    # Add house number
    number_radius <- radius * 0.90
    number_x <- center + number_radius * cos(angle + 0.26)  # Offset for centering
    number_y <- center + number_radius * sin(angle + 0.26)

    svg_parts <- c(svg_parts,
      sprintf('<text x="%f" y="%f" text-anchor="middle" dominant-baseline="middle" class="house-number">%d</text>',
              number_x, number_y, i)
    )
  }

  svg_parts <- c(svg_parts, '</g>')
  return(paste(svg_parts, collapse = "\n"))
}

#' Build aspect lines
#'
#' @param center Center coordinate
#' @param radius Radius for planet positions
#' @param planets Planet data
#' @param aspects Aspect data
#'
#' @return SVG string
build_aspect_lines <- function(center, radius, planets, aspects) {

  if (nrow(aspects) == 0) return("")

  svg_parts <- c('<g class="aspect-lines">')

  for (i in 1:nrow(aspects)) {
    aspect <- aspects[i, ]

    # Get planet positions
    planet1 <- planets[planets$name == aspect$planet1, ]
    planet2 <- planets[planets$name == aspect$planet2, ]

    # Calculate coordinates
    angle1 <- (planet1$longitude - 90) * pi / 180
    angle2 <- (planet2$longitude - 90) * pi / 180

    x1 <- center + radius * cos(angle1)
    y1 <- center + radius * sin(angle1)
    x2 <- center + radius * cos(angle2)
    y2 <- center + radius * sin(angle2)

    # Get aspect color and opacity
    color <- get_aspect_color(aspect$aspect)
    opacity <- max(0.2, 1 - aspect$orb / 8)  # Fade based on orb

    # Minor aspects render dashed and thinner; majors unchanged
    # (aspects without a major column are treated as major)
    is_major <- if (!is.null(aspect$major)) isTRUE(aspect$major) else TRUE
    stroke_attrs <- if (is_major) {
      'stroke-width="1"'
    } else {
      'stroke-width="0.75" stroke-dasharray="4,3"'
    }

    svg_parts <- c(svg_parts,
      sprintf('<line x1="%f" y1="%f" x2="%f" y2="%f" stroke="%s" %s opacity="%f" class="aspect-line" data-aspect="%s" data-planet1="%s" data-planet2="%s"/>',
              x1, y1, x2, y2, color, stroke_attrs, opacity, aspect$aspect, aspect$planet1, aspect$planet2)
    )
  }

  svg_parts <- c(svg_parts, '</g>')
  return(paste(svg_parts, collapse = "\n"))
}

#' Build planets
#'
#' @param center Center coordinate
#' @param radius Radius for planet positions
#' @param planets Planet data
#'
#' @return SVG string
build_planets <- function(center, radius, planets) {

  svg_parts <- c('<g class="planets">')

  for (i in 1:nrow(planets)) {
    planet <- planets[i, ]

    # Calculate position
    angle <- (planet$longitude - 90) * pi / 180
    x <- center + radius * cos(angle)
    y <- center + radius * sin(angle)

    # Create clickable group (sign derived from longitude; planets may not carry a sign column)
    planet_sign <- if (!is.null(planet$sign)) planet$sign else get_zodiac_sign(planet$longitude)
    svg_parts <- c(svg_parts,
      sprintf('<g class="planet-group" data-planet="%s" data-longitude="%.2f" data-sign="%s">',
              planet$name, planet$longitude, planet_sign)
    )

    # Background circle for better visibility
    svg_parts <- c(svg_parts,
      sprintf('<circle cx="%f" cy="%f" r="18" fill="white" stroke="#4A5899" stroke-width="2"/>',
              x, y)
    )

    # Planet symbol
    svg_parts <- c(svg_parts,
      sprintf('<text x="%f" y="%f" text-anchor="middle" dominant-baseline="middle" class="planet-symbol">%s</text>',
              x, y, get_planet_symbol(planet$name))
    )

    svg_parts <- c(svg_parts, '</g>')
  }

  svg_parts <- c(svg_parts, '</g>')
  return(paste(svg_parts, collapse = "\n"))
}

#' Create SVG arc path
#'
#' @param cx Center X
#' @param cy Center Y
#' @param r_inner Inner radius
#' @param r_outer Outer radius
#' @param start_angle Start angle in degrees
#' @param end_angle End angle in degrees
#'
#' @return SVG path string
create_arc_path <- function(cx, cy, r_inner, r_outer, start_angle, end_angle) {

  # Convert to radians
  start_rad <- start_angle * pi / 180
  end_rad <- end_angle * pi / 180

  # Calculate points
  x1 <- cx + r_inner * cos(start_rad)
  y1 <- cy + r_inner * sin(start_rad)
  x2 <- cx + r_outer * cos(start_rad)
  y2 <- cy + r_outer * sin(start_rad)
  x3 <- cx + r_outer * cos(end_rad)
  y3 <- cy + r_outer * sin(end_rad)
  x4 <- cx + r_inner * cos(end_rad)
  y4 <- cy + r_inner * sin(end_rad)

  large_arc <- if ((end_angle - start_angle) > 180) 1 else 0

  sprintf("M %f,%f L %f,%f A %f,%f 0 %d,1 %f,%f L %f,%f A %f,%f 0 %d,0 %f,%f Z",
          x1, y1, x2, y2, r_outer, r_outer, large_arc, x3, y3,
          x4, y4, r_inner, r_inner, large_arc, x1, y1)
}

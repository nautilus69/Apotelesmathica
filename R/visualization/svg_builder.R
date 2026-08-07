# SVG Builder
# Constructs interactive SVG birth chart

#' Build complete birth chart SVG
#'
#' Renders a single (natal) wheel by default. When `outer_planets` is
#' supplied the chart becomes a biwheel: the natal planet ring shrinks
#' slightly and a second ring of planets (e.g. transits) is drawn between
#' it and the zodiac ring. `cross_aspects` (from
#' `calculate_cross_aspects()`) are drawn as dashed lines connecting the
#' natal ring to the outer ring. Natal-only rendering (outer_planets =
#' NULL) is unchanged from the single-wheel layout.
#'
#' @param planets Data frame with planet positions (natal / inner ring)
#' @param houses List with house information
#' @param aspects Data frame with aspects (within the natal chart)
#' @param size Chart diameter in pixels
#' @param outer_planets Optional data frame with planet positions for the
#'   outer ring (e.g. transits); NULL for a single natal wheel
#' @param cross_aspects Optional data frame of aspects between the natal
#'   and outer planets (planet1 = natal, planet2 = outer)
#' @param outer_label Context label for the outer ring ("Transit",
#'   "Progressed", "Person B", ...) emitted as data-ring-label and used by
#'   the JS tooltips/click payloads
#'
#' @return SVG string
build_chart_svg <- function(planets, houses, aspects, size = 600,
                            outer_planets = NULL, cross_aspects = NULL,
                            outer_label = "Transit") {

  biwheel <- !is.null(outer_planets)

  # Chart parameters
  center <- size / 2
  outer_radius <- size * 0.45
  zodiac_inner <- outer_radius * 0.85
  zodiac_outer <- outer_radius
  house_inner <- zodiac_inner * 0.85
  # In biwheel mode the natal ring moves inward so the outer (transit)
  # ring fits between it and the zodiac ring
  planet_radius <- if (biwheel) house_inner * 0.55 else house_inner * 0.70
  outer_planet_radius <- house_inner * 0.85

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

  if (biwheel) {
    # Collision nudging: fan crowded DISPLAY positions apart in each ring
    # (data-longitude keeps the true longitude)
    natal_display <- spread_longitudes(planets$longitude)
    outer_display <- spread_longitudes(outer_planets$longitude)

    # Natal aspect lines anchored at the nudged positions so they meet
    # the drawn planet circles
    svg_parts <- c(svg_parts,
      build_aspect_lines(center, planet_radius, planets, aspects,
                         display_longitudes = natal_display))

    # Draw cross aspects (natal ring -> outer ring)
    if (!is.null(cross_aspects)) {
      svg_parts <- c(svg_parts,
        build_cross_aspect_lines(center, planet_radius, outer_planet_radius,
                                 planets, outer_planets, cross_aspects,
                                 natal_display, outer_display)
      )
    }

    # Draw both planet rings
    svg_parts <- c(svg_parts,
      build_planets(center, planet_radius, planets,
                    display_longitudes = natal_display))
    svg_parts <- c(svg_parts,
      build_planets(center, outer_planet_radius, outer_planets,
                    chart = "outer", display_longitudes = outer_display,
                    ring_label = outer_label))
  } else {
    # Draw aspect lines and planets (single wheel; unchanged rendering)
    svg_parts <- c(svg_parts, build_aspect_lines(center, planet_radius, planets, aspects))
    svg_parts <- c(svg_parts, build_planets(center, planet_radius, planets))
  }

  # Close SVG
  svg_parts <- c(svg_parts, '</svg>')

  return(paste(svg_parts, collapse = "\n"))
}

#' Spread crowded longitudes apart for display
#'
#' Detects clusters of longitudes closer than `min_sep` degrees (chained:
#' each member is within `min_sep` of its neighbour, including across the
#' 0/360 wraparound) and fans each cluster's members to exactly `min_sep`
#' spacing, centered on the cluster mean and preserving the members'
#' circular order. Isolated longitudes are returned unchanged. Used for
#' DISPLAY positions only — data attributes keep the true longitudes.
#'
#' @param longitudes Numeric vector of longitudes in degrees
#' @param min_sep Minimum separation between displayed positions (degrees)
#'
#' @return Numeric vector of display longitudes in [0, 360), same order
#'   as the input
spread_longitudes <- function(longitudes, min_sep = 7) {

  if (length(longitudes) <= 1) return(longitudes %% 360)

  # Fanning one cluster can push its edge members into a neighbouring
  # cluster's territory, so iterate single passes to a fixed point: any
  # newly-created overlap merges into a bigger cluster on the next pass.
  out <- longitudes %% 360
  for (iter in 1:10) {
    new_out <- .spread_longitudes_once(out, min_sep)
    if (max(abs(((new_out - out + 180) %% 360) - 180)) < 1e-9) break
    out <- new_out
  }
  out
}

#' Single fanning pass for spread_longitudes (internal)
#'
#' @param longitudes Numeric vector of longitudes in degrees
#' @param min_sep Minimum separation between displayed positions (degrees)
#'
#' @return Numeric vector of display longitudes in [0, 360), same order
.spread_longitudes_once <- function(longitudes, min_sep = 7) {

  n <- length(longitudes)
  if (n <= 1) return(longitudes %% 360)

  lons <- longitudes %% 360
  ord <- order(lons)
  sorted <- lons[ord]

  # Circular gaps between consecutive sorted longitudes
  gaps <- c(diff(sorted), sorted[1] + 360 - sorted[n])

  # Start the walk just after a gap wider than min_sep so no cluster is
  # split across the wraparound; if every gap is tight the whole ring is
  # one cluster and any start works
  wide <- which(gaps > min_sep)
  start <- if (length(wide) == 0) 1 else (wide[1] %% n) + 1

  # Rotate to the start and unwrap into a monotone sequence
  idx <- ((start - 1 + seq_len(n) - 1) %% n) + 1
  unwrapped <- sorted[idx]
  for (k in seq_len(n)[-1]) {
    if (unwrapped[k] < unwrapped[k - 1]) unwrapped[k] <- unwrapped[k] + 360
  }

  # Walk the sequence, closing a cluster whenever the gap exceeds min_sep
  display <- unwrapped
  cluster_start <- 1
  for (k in 2:(n + 1)) {
    at_boundary <- (k > n) || (unwrapped[k] - unwrapped[k - 1] > min_sep)
    if (at_boundary) {
      members <- cluster_start:(k - 1)
      m <- length(members)
      if (m > 1) {
        # Fan to min_sep spacing centered on the cluster mean
        cluster_mean <- mean(unwrapped[members])
        display[members] <- cluster_mean + (seq_len(m) - (m + 1) / 2) * min_sep
      }
      cluster_start <- k
    }
  }

  out <- numeric(n)
  out[ord[idx]] <- display %% 360
  out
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
#' @param display_longitudes Optional collision-nudged longitudes so line
#'   endpoints meet the drawn planet circles; NULL uses true longitudes
#'
#' @return SVG string
build_aspect_lines <- function(center, radius, planets, aspects,
                               display_longitudes = NULL) {

  if (nrow(aspects) == 0) return("")

  if (is.null(display_longitudes)) display_longitudes <- planets$longitude

  svg_parts <- c('<g class="aspect-lines">')

  for (i in 1:nrow(aspects)) {
    aspect <- aspects[i, ]

    # Endpoints at the drawn (possibly nudged) planet positions
    lon1 <- display_longitudes[match(aspect$planet1, planets$name)]
    lon2 <- display_longitudes[match(aspect$planet2, planets$name)]

    # Calculate coordinates
    angle1 <- (lon1 - 90) * pi / 180
    angle2 <- (lon2 - 90) * pi / 180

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
#' @param chart Which ring these planets belong to: "natal" (default,
#'   unchanged rendering) or "outer" (transit ring: adds class "outer",
#'   data-chart="outer", and a smaller, differently stroked circle)
#' @param display_longitudes Optional collision-nudged longitudes (from
#'   `spread_longitudes()`) used for DRAWING only; data-longitude always
#'   carries the true longitude. NULL draws at the true longitudes.
#' @param ring_label Context label for outer-ring planets ("Transit",
#'   "Progressed", "Person B", ...), emitted as data-ring-label
#'
#' @return SVG string
build_planets <- function(center, radius, planets, chart = "natal",
                          display_longitudes = NULL, ring_label = "Transit") {

  is_outer <- identical(chart, "outer")

  svg_parts <- c(if (is_outer) '<g class="planets outer-planets">' else '<g class="planets">')

  for (i in 1:nrow(planets)) {
    planet <- planets[i, ]

    # Calculate position (nudged display longitude when provided)
    draw_lon <- if (is.null(display_longitudes)) planet$longitude else display_longitudes[i]
    angle <- (draw_lon - 90) * pi / 180
    x <- center + radius * cos(angle)
    y <- center + radius * sin(angle)

    # Create clickable group (sign derived from longitude; planets may not carry a sign column)
    planet_sign <- if (!is.null(planet$sign)) planet$sign else get_zodiac_sign(planet$longitude)
    svg_parts <- c(svg_parts,
      if (is_outer) {
        sprintf('<g class="planet-group outer" data-chart="outer" data-ring-label="%s" data-planet="%s" data-longitude="%.2f" data-sign="%s">',
                ring_label, planet$name, planet$longitude, planet_sign)
      } else {
        sprintf('<g class="planet-group" data-planet="%s" data-longitude="%.2f" data-sign="%s">',
                planet$name, planet$longitude, planet_sign)
      }
    )

    # Background circle for better visibility
    svg_parts <- c(svg_parts,
      if (is_outer) {
        sprintf('<circle cx="%f" cy="%f" r="15" fill="white" stroke="#7C6A8A" stroke-width="2"/>',
                x, y)
      } else {
        sprintf('<circle cx="%f" cy="%f" r="18" fill="white" stroke="#4A5899" stroke-width="2"/>',
                x, y)
      }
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

#' Build cross-aspect lines (natal ring to outer ring)
#'
#' Draws each cross aspect as a dashed line from the natal planet's
#' position on the inner ring to the outer planet's position on the outer
#' ring, stroked in the aspect color with opacity scaled by orb like the
#' natal aspect lines.
#'
#' @param center Center coordinate
#' @param inner_radius Radius of the natal planet ring
#' @param outer_radius Radius of the outer planet ring
#' @param planets Natal planet data
#' @param outer_planets Outer (transit) planet data
#' @param cross_aspects Cross-aspect data (planet1 = natal, planet2 = outer)
#' @param natal_display Collision-nudged natal display longitudes
#' @param outer_display Collision-nudged outer display longitudes
#'
#' @return SVG string
build_cross_aspect_lines <- function(center, inner_radius, outer_radius,
                                     planets, outer_planets, cross_aspects,
                                     natal_display = NULL,
                                     outer_display = NULL) {

  if (nrow(cross_aspects) == 0) return("")

  if (is.null(natal_display)) natal_display <- planets$longitude
  if (is.null(outer_display)) outer_display <- outer_planets$longitude

  svg_parts <- c('<g class="cross-aspect-lines">')

  for (i in 1:nrow(cross_aspects)) {
    aspect <- cross_aspects[i, ]

    # Endpoints at the drawn (nudged) planet positions so lines meet circles
    lon1 <- natal_display[match(aspect$planet1, planets$name)]
    lon2 <- outer_display[match(aspect$planet2, outer_planets$name)]

    angle1 <- (lon1 - 90) * pi / 180
    angle2 <- (lon2 - 90) * pi / 180

    x1 <- center + inner_radius * cos(angle1)
    y1 <- center + inner_radius * sin(angle1)
    x2 <- center + outer_radius * cos(angle2)
    y2 <- center + outer_radius * sin(angle2)

    # Get aspect color and opacity (same orb fade as natal aspect lines)
    color <- get_aspect_color(aspect$aspect)
    opacity <- max(0.2, 1 - aspect$orb / 8)

    svg_parts <- c(svg_parts,
      sprintf('<line x1="%f" y1="%f" x2="%f" y2="%f" stroke="%s" stroke-width="1" stroke-dasharray="2,2" opacity="%f" class="aspect-line cross-aspect-line" data-aspect="%s" data-planet1="%s" data-planet2="%s"/>',
              x1, y1, x2, y2, color, opacity, aspect$aspect, aspect$planet1, aspect$planet2)
    )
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

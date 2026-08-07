# Astronomical Calculations
# Uses the self-contained pure-R ephemeris (R/calculations/ephemeris.R),
# based on public-domain algorithms. Accuracy ~1-2 arcmin for planets,
# ~3 arcmin for the Moon (valid roughly 1900-2100).

#' Calculate complete birth chart
#'
#' @param date Birth date (Date object)
#' @param time Birth time (as character "HH:MM" or POSIXct)
#' @param latitude Geographic latitude
#' @param longitude Geographic longitude
#' @param timezone IANA timezone of the birth place (e.g. "America/New_York")
#' @param house_system House system code (default "P" for Placidus)
#'
#' @return List with planets, houses, and aspects
calculate_chart <- function(date, time, latitude, longitude, timezone = NULL,
                            house_system = "P") {

  # Convert local birth time to Julian Day (UT)
  jd <- calculate_julian_day(date, time, timezone)

  # Calculate planetary positions
  planets <- calculate_planets(jd)

  # Calculate houses
  houses <- calculate_houses_system(jd, latitude, longitude, house_system)

  # Calculate aspects between planets
  aspects <- calculate_aspects(planets)

  return(list(
    planets = planets,
    houses = houses,
    aspects = aspects,
    julian_day = jd
  ))
}

#' Calculate Julian Day (UT) from local date and time
#'
#' The birth time is interpreted in the birth place's timezone (including
#' historical DST rules via the OS tz database) and converted to UTC before
#' computing the Julian Day.
#'
#' @param date Date object
#' @param time Time string "HH:MM" or POSIXct
#' @param timezone IANA timezone string; UTC is assumed when NULL
#'
#' @return Julian Day number (UT)
calculate_julian_day <- function(date, time, timezone = NULL) {

  # Parse time if it's a string
  if (is.character(time)) {
    time_parts <- as.numeric(strsplit(time, ":")[[1]])
    hour <- time_parts[1]
    minute <- time_parts[2]
  } else {
    hour <- as.numeric(format(time, "%H"))
    minute <- as.numeric(format(time, "%M"))
  }

  tz <- if (is.null(timezone) || is.na(timezone)) "UTC" else timezone

  # Local datetime at the birth place
  datetime <- as.POSIXct(
    sprintf("%s %02d:%02d:00", format(date, "%Y-%m-%d"), hour, minute),
    tz = tz
  )

  # UTC components of the same instant
  year   <- as.numeric(format(datetime, "%Y", tz = "UTC"))
  month  <- as.numeric(format(datetime, "%m", tz = "UTC"))
  day    <- as.numeric(format(datetime, "%d", tz = "UTC"))
  hour_decimal <- as.numeric(format(datetime, "%H", tz = "UTC")) +
    as.numeric(format(datetime, "%M", tz = "UTC")) / 60

  # Gregorian calendar to Julian Day Number (integer math), then add time
  a <- floor((14 - month) / 12)
  y <- year + 4800 - a
  m <- month + 12 * a - 3
  jdn <- day + floor((153 * m + 2) / 5) + 365 * y + floor(y / 4) -
    floor(y / 100) + floor(y / 400) - 32045

  jdn - 0.5 + hour_decimal / 24
}

#' Calculate the progressed Julian Day for secondary progressions
#'
#' Secondary progressions use the classic "day-for-a-year" convention:
#' each mean solar year (365.2425 days, the Gregorian mean year) elapsed
#' after birth corresponds to one day of real planetary motion after the
#' natal moment. The target date is anchored at 12:00 UTC, so
#'
#'   progressed_jd = natal_jd +
#'     (jd(target_date at 12:00 UTC) - natal_jd) / 365.2425
#'
#' e.g. a target 30 years after birth yields a progressed chart roughly
#' 30 days after the natal chart.
#'
#' @param natal_jd Julian Day (UT) of the natal chart
#' @param target_date Date the progressed chart should describe
#'
#' @return Julian Day (UT) of the progressed chart
calculate_progressed_jd <- function(natal_jd, target_date) {

  target_jd <- calculate_julian_day(target_date, "12:00", "UTC")

  natal_jd + (target_jd - natal_jd) / 365.2425
}

#' Calculate positions of all planets
#'
#' @param jd Julian Day (UT)
#'
#' @return Data frame with planet positions
calculate_planets <- function(jd) {

  # Internal ephemeris keys; names give the display name used in the chart
  bodies <- c("Sun" = "Sun", "Moon" = "Moon", "Mercury" = "Mercury",
              "Venus" = "Venus", "Mars" = "Mars", "Jupiter" = "Jupiter",
              "Saturn" = "Saturn", "Uranus" = "Uranus",
              "Neptune" = "Neptune", "Pluto" = "Pluto",
              "North Node" = "NorthNode", "Lilith" = "Lilith",
              "Chiron" = "Chiron")

  results <- lapply(names(bodies), function(display_name) {
    planet_name <- bodies[[display_name]]
    pos <- compute_body_position(planet_name, jd)

    # Daily speed in longitude via central difference (for retrograde detection)
    lon_before <- compute_body_position(planet_name, jd - 0.5)$longitude
    lon_after <- compute_body_position(planet_name, jd + 0.5)$longitude
    speed <- ((lon_after - lon_before + 180) %% 360) - 180

    data.frame(
      name = display_name,
      longitude = pos$longitude,
      latitude = pos$latitude,
      distance = pos$distance,
      speed = speed,
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, results)
}

#' Aspect definitions shared by the aspect calculators
#'
#' Single source of truth for the per-aspect orb table used by both
#' `calculate_aspects()` (within one chart) and `calculate_cross_aspects()`
#' (between two charts). Major aspects get the wide `orb_tolerance` orb;
#' minor aspects use tight aspect-specific orbs that scale proportionally
#' with `orb_tolerance / 8`.
#'
#' @param orb_tolerance Orb for major aspects in degrees (default: 8);
#'   also acts as a proportional multiplier for the minor-aspect orbs
#'
#' @return Data frame with columns aspect, angle, max_orb, and major
get_aspect_definitions <- function(orb_tolerance = 8) {

  # Aspect definitions: exact angle, allowed orb, and major/minor flag
  aspect_defs <- data.frame(
    aspect = c("conjunction", "opposition", "trine", "square", "sextile",
               "quincunx", "semisextile", "semisquare", "sesquiquadrate",
               "quintile", "septile"),
    angle = c(0, 180, 120, 90, 60,
              150, 30, 45, 135,
              72, 51.4286),
    max_orb = c(8, 8, 8, 8, 8,
                3, 2, 2, 2,
                2, 1.5),
    major = c(TRUE, TRUE, TRUE, TRUE, TRUE,
              FALSE, FALSE, FALSE, FALSE,
              FALSE, FALSE),
    stringsAsFactors = FALSE
  )

  # orb_tolerance keeps working as a global tightness control:
  # majors use it directly, minors scale proportionally
  aspect_defs$max_orb <- aspect_defs$max_orb * (orb_tolerance / 8)

  aspect_defs
}

#' Calculate aspects between planets
#'
#' Uses per-aspect orbs: major aspects (conjunction, opposition, trine,
#' square, sextile) get the wide `orb_tolerance` (default 8 degrees), while
#' minor aspects (quincunx, semisextile, semisquare, sesquiquadrate,
#' quintile, septile) use tight aspect-specific orbs. Passing a value other
#' than 8 for `orb_tolerance` scales all orbs proportionally
#' (orb_tolerance / 8), so it keeps working as a global tightness control.
#' Each planet pair reports at most one aspect: the candidate with the
#' smallest orb that falls within its allowed orb.
#'
#' @param planets Data frame of planet positions
#' @param orb_tolerance Orb for major aspects in degrees (default: 8);
#'   also acts as a proportional multiplier for the minor-aspect orbs
#'
#' @return Data frame of aspects with columns planet1, planet2, aspect,
#'   angle, orb, and major (logical)
calculate_aspects <- function(planets, orb_tolerance = 8) {

  aspect_defs <- get_aspect_definitions(orb_tolerance)

  aspects <- data.frame(
    planet1 = character(),
    planet2 = character(),
    aspect = character(),
    angle = numeric(),
    orb = numeric(),
    major = logical(),
    stringsAsFactors = FALSE
  )

  # Check all planet pairs
  for (i in 1:(nrow(planets) - 1)) {
    for (j in (i + 1):nrow(planets)) {

      # Calculate angular difference
      angle_diff <- abs(planets$longitude[i] - planets$longitude[j])
      if (angle_diff > 180) angle_diff <- 360 - angle_diff

      # Orb from each aspect's exact angle; keep only in-orb candidates
      orbs <- abs(angle_diff - aspect_defs$angle)
      in_orb <- which(orbs <= aspect_defs$max_orb)

      if (length(in_orb) > 0) {
        # At most one aspect per pair: the one with the smallest orb
        best <- in_orb[which.min(orbs[in_orb])]

        aspects <- rbind(aspects, data.frame(
          planet1 = planets$name[i],
          planet2 = planets$name[j],
          aspect = aspect_defs$aspect[best],
          angle = angle_diff,
          orb = orbs[best],
          major = aspect_defs$major[best],
          stringsAsFactors = FALSE
        ))
      }
    }
  }

  return(aspects)
}

#' Calculate cross aspects between two charts
#'
#' Detects aspects BETWEEN two sets of planets (e.g. natal vs transits):
#' every pair of one planet from chart A and one from chart B is checked,
#' including same-body pairs such as transit Saturn vs natal Saturn.
#' Reuses the shared per-aspect orb table from `get_aspect_definitions()`,
#' so orbs and the major/minor split behave exactly like
#' `calculate_aspects()`. Each A/B pair reports at most one aspect: the
#' candidate with the smallest orb that falls within its allowed orb.
#'
#' @param planets_a Data frame of planet positions for chart A (natal)
#' @param planets_b Data frame of planet positions for chart B (outer,
#'   e.g. transits)
#' @param orb_tolerance Orb for major aspects in degrees (default: 8);
#'   also acts as a proportional multiplier for the minor-aspect orbs
#'
#' @return Data frame of aspects with columns planet1 (chart A/natal),
#'   planet2 (chart B/outer), aspect, angle, orb, and major (logical)
calculate_cross_aspects <- function(planets_a, planets_b, orb_tolerance = 8) {

  aspect_defs <- get_aspect_definitions(orb_tolerance)

  aspects <- data.frame(
    planet1 = character(),
    planet2 = character(),
    aspect = character(),
    angle = numeric(),
    orb = numeric(),
    major = logical(),
    stringsAsFactors = FALSE
  )

  # Check all A x B pairs (including same-body pairs across the two charts)
  for (i in seq_len(nrow(planets_a))) {
    for (j in seq_len(nrow(planets_b))) {

      # Calculate angular difference
      angle_diff <- abs(planets_a$longitude[i] - planets_b$longitude[j])
      if (angle_diff > 180) angle_diff <- 360 - angle_diff

      # Orb from each aspect's exact angle; keep only in-orb candidates
      orbs <- abs(angle_diff - aspect_defs$angle)
      in_orb <- which(orbs <= aspect_defs$max_orb)

      if (length(in_orb) > 0) {
        # At most one aspect per pair: the one with the smallest orb
        best <- in_orb[which.min(orbs[in_orb])]

        aspects <- rbind(aspects, data.frame(
          planet1 = planets_a$name[i],
          planet2 = planets_b$name[j],
          aspect = aspect_defs$aspect[best],
          angle = angle_diff,
          orb = orbs[best],
          major = aspect_defs$major[best],
          stringsAsFactors = FALSE
        ))
      }
    }
  }

  return(aspects)
}

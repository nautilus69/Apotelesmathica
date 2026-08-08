# Test astronomical calculations against known ephemeris values
# (reference values from Swiss Ephemeris; the pure-R engine is
# accurate to ~1-2 arcmin for planets, ~3 arcmin for the Moon)
library(testthat)

source("../../R/calculations/ephemeris.R")
source("../../R/calculations/astronomical_calc.R")
source("../../R/calculations/house_system.R")
source("../../R/visualization/chart_generator.R")
source("../../R/visualization/svg_builder.R")

test_that("Julian Day conversion handles timezones", {
  # J2000 epoch: 2000-01-01 12:00 UT
  expect_equal(calculate_julian_day(as.Date("2000-01-01"), "12:00", "UTC"), 2451545)

  # 14:30 EDT on 1990-05-15 is 18:30 UT (midnight UT that day is JD 2448026.5)
  jd <- calculate_julian_day(as.Date("1990-05-15"), "14:30", "America/New_York")
  expect_equal(jd, 2448026.5 + 18.5 / 24, tolerance = 1e-9)

  # NULL timezone falls back to UTC
  expect_equal(
    calculate_julian_day(as.Date("2000-01-01"), "12:00", NULL),
    2451545
  )
})

test_that("Planet positions match Swiss Ephemeris reference values", {
  # Reference longitudes at J2000 (Swiss Ephemeris, Moshier)
  planets <- calculate_planets(2451545)

  expect_equal(nrow(planets), 13)
  expect_setequal(
    planets$name,
    c("Sun", "Moon", "Mercury", "Venus", "Mars", "Jupiter",
      "Saturn", "Uranus", "Neptune", "Pluto",
      "North Node", "Lilith", "Chiron")
  )

  ref <- c(Sun = 280.37, Moon = 223.32, Mercury = 271.89, Venus = 241.57,
           Mars = 327.96, Jupiter = 25.25, Saturn = 40.40,
           Uranus = 314.81, Neptune = 303.19, Pluto = 251.45)

  for (name in names(ref)) {
    got <- planets[planets$name == name, "longitude"]
    diff <- abs(((got - ref[[name]] + 180) %% 360) - 180)
    # 0.06 deg = 3.6 arcmin, the engine's documented accuracy envelope
    expect_lt(diff, 0.06, label = sprintf("%s longitude error (deg)", name))
  }

  # All longitudes in [0, 360)
  expect_true(all(planets$longitude >= 0 & planets$longitude < 360))

  # Saturn is retrograde at J2000, the Sun never is
  expect_lt(planets[planets$name == "Saturn", "speed"], 0)
  expect_gt(planets[planets$name == "Sun", "speed"], 0)
})

test_that("North Node and Lilith match Swiss Ephemeris mean values", {
  # Reference values from Swiss Ephemeris (Moshier flag):
  # swe_calc_ut(jd, 10, 4) mean node, swe_calc_ut(jd, 12, 4) mean apogee
  ref <- data.frame(
    jd = c(2433282.5, 2451545, 2469807.5),  # 1950 / J2000 / 2050
    node = c(12.112295, 125.040646, 237.981084),
    lilith = c(28.779323, 263.464333, 137.821672)
  )

  for (k in seq_len(nrow(ref))) {
    node <- compute_body_position("NorthNode", ref$jd[k])
    diff <- abs(((node$longitude - ref$node[k] + 180) %% 360) - 180)
    expect_lt(diff, 0.1, label = sprintf("North Node error at jd %.1f (deg)",
                                         ref$jd[k]))
    expect_equal(node$latitude, 0)

    lilith <- compute_body_position("Lilith", ref$jd[k])
    diff <- abs(((lilith$longitude - ref$lilith[k] + 180) %% 360) - 180)
    expect_lt(diff, 0.1, label = sprintf("Lilith error at jd %.1f (deg)",
                                         ref$jd[k]))
    expect_equal(lilith$latitude, 0)
  }

  # The mean node regresses: its daily speed is negative
  planets <- calculate_planets(2451545)
  expect_lt(planets[planets$name == "North Node", "speed"], 0)
  expect_equal(planets[planets$name == "North Node", "speed"],
               -0.0529538083, tolerance = 1e-6)
  # The mean apogee advances at the perigee rate (w + N rates)
  expect_equal(planets[planets$name == "Lilith", "speed"],
               0.1643573223 - 0.0529538083, tolerance = 5e-3)
})

test_that("Chiron matches JPL Horizons within the fitted envelope", {
  # Reference geocentric ecliptic longitudes/latitudes from JPL Horizons
  # (COMMAND='2060', CENTER='500@399', QUANTITIES='31')
  ref <- data.frame(
    jd = c(2433282.5, 2442413.5, 2451545, 2461041.5, 2469807.5),
    lon = c(255.7772883, 19.9524532, 251.6176090, 22.6001147, 246.5876008),
    lat = c(4.4935375, 0.7499791, 4.0717061, 0.5019674, 3.5241993)
  )

  for (k in seq_len(nrow(ref))) {
    pos <- compute_body_position("Chiron", ref$jd[k])
    dlon <- abs(((pos$longitude - ref$lon[k] + 180) %% 360) - 180)
    dlat <- abs(pos$latitude - ref$lat[k])
    # Fitted single-ellipse envelope: <= 0.18 deg lon, <= 0.07 deg lat
    # over 1950-2050 (Saturn perturbations limit a pure Kepler orbit)
    expect_lt(dlon, 0.25, label = sprintf("Chiron lon error at jd %.1f (deg)",
                                          ref$jd[k]))
    expect_lt(dlat, 0.1, label = sprintf("Chiron lat error at jd %.1f (deg)",
                                         ref$jd[k]))
  }
})

test_that("House calculation returns 12 cusps with consistent angles", {
  houses <- calculate_houses_system(2451545, 40.7128, -74.0060)

  expect_length(houses$cusp, 12)
  expect_true(all(houses$cusp >= 0 & houses$cusp < 360))

  # Ascendant is the 1st house cusp, MC the 10th (Placidus)
  expect_equal(houses$ascendant, houses$cusp[1])
  expect_equal(houses$mc, houses$cusp[10])

  # Swiss Ephemeris reference cusps for J2000, New York (Placidus)
  ref <- c(274.24, 314.07, 355.58, 28.47, 53.24, 73.91,
           94.24, 134.07, 175.58, 208.47, 233.24, 253.91)
  for (i in 1:12) {
    diff <- abs(((houses$cusp[i] - ref[i] + 180) %% 360) - 180)
    expect_lt(diff, 0.05, label = sprintf("cusp %d error (deg)", i))
  }
})

test_that("Alternative house systems are consistent", {
  eq <- calculate_houses_system(2451545, 40.7128, -74.0060, "E")
  expect_equal(eq$cusp[2] - eq$cusp[1], 30)

  ws <- calculate_houses_system(2451545, 40.7128, -74.0060, "W")
  expect_equal(ws$cusp[1] %% 30, 0)

  po <- calculate_houses_system(2451545, 40.7128, -74.0060, "O")
  expect_equal(po$cusp[1], po$ascendant)
  expect_equal(po$cusp[10], po$mc)
})

test_that("Aspects are detected within orb tolerance", {
  planets <- data.frame(
    name = c("A", "B", "C"),
    longitude = c(0, 120, 245),
    stringsAsFactors = FALSE
  )

  aspects <- calculate_aspects(planets, orb_tolerance = 8)

  # A-B exact trine; B-C within 5° of trine; A-C no aspect (245° -> 115° apart? no: 115 off trine by 5)
  trine_ab <- aspects[aspects$planet1 == "A" & aspects$planet2 == "B", ]
  expect_equal(trine_ab$aspect, "trine")
  expect_equal(trine_ab$orb, 0)
  expect_true(trine_ab$major)
})

test_that("Minor aspects are detected with tight per-aspect orbs", {
  # Exact quincunx (150 deg)
  planets <- data.frame(
    name = c("A", "B"),
    longitude = c(0, 150),
    stringsAsFactors = FALSE
  )
  aspects <- calculate_aspects(planets)
  expect_equal(nrow(aspects), 1)
  expect_equal(aspects$aspect, "quincunx")
  expect_equal(aspects$orb, 0)
  expect_false(aspects$major)

  # 4 deg from quincunx exceeds its 3 deg orb: no aspect at all
  planets_off <- data.frame(
    name = c("A", "B"),
    longitude = c(0, 154),
    stringsAsFactors = FALSE
  )
  expect_equal(nrow(calculate_aspects(planets_off)), 0)

  # Other minors: semisextile, semisquare, sesquiquadrate, quintile, septile
  minors <- data.frame(
    name = c("A", "B", "C", "D", "E", "F"),
    longitude = c(0, 30, 45, 135, 72, 51.4286),
    stringsAsFactors = FALSE
  )
  asp <- calculate_aspects(minors)
  get_pair <- function(p1, p2) {
    asp[asp$planet1 == p1 & asp$planet2 == p2, "aspect"]
  }
  expect_equal(get_pair("A", "B"), "semisextile")
  expect_equal(get_pair("A", "C"), "semisquare")
  expect_equal(get_pair("A", "D"), "sesquiquadrate")
  expect_equal(get_pair("A", "E"), "quintile")
  expect_equal(get_pair("A", "F"), "septile")
})

test_that("Each planet pair reports at most one aspect", {
  # 148 deg is within orb of quincunx only, but check a full chart too
  planets <- calculate_planets(2451545)
  aspects <- calculate_aspects(planets)

  pair_keys <- paste(aspects$planet1, aspects$planet2, sep = "-")
  expect_equal(length(pair_keys), length(unique(pair_keys)))

  # major column present and logical
  expect_true(is.logical(aspects$major))

  # A pair between two aspect angles picks the closest one:
  # 51 deg is 0.43 off septile (orb 1.5) and 6 off sextile (orb 8)
  between <- data.frame(
    name = c("A", "B"),
    longitude = c(0, 51),
    stringsAsFactors = FALSE
  )
  asp <- calculate_aspects(between)
  expect_equal(nrow(asp), 1)
  expect_equal(asp$aspect, "septile")
})

test_that("Progressed Julian Day follows the day-for-a-year convention", {
  # Natal at J2000: 2000-01-01 12:00 UTC (jd 2451545)
  natal_jd <- 2451545

  # Target date equal to the natal moment progresses zero days
  expect_equal(calculate_progressed_jd(natal_jd, as.Date("2000-01-01")),
               natal_jd, tolerance = 1e-9)

  # Target 30 years later: 2000-01-01 -> 2030-01-01 spans 10958 real days
  # (30 * 365 + 8 leap days), so the progressed chart sits
  # 10958 / 365.2425 = ~30.0019 days after birth
  prog_jd <- calculate_progressed_jd(natal_jd, as.Date("2030-01-01"))
  expect_equal(prog_jd, natal_jd + 10958 / 365.2425, tolerance = 1e-9)
  expect_equal(prog_jd - natal_jd, 30, tolerance = 0.01)

  # One year after birth progresses ~1 day (366 real days: 2000 is a leap year)
  prog_1y <- calculate_progressed_jd(natal_jd, as.Date("2001-01-01"))
  expect_equal(prog_1y, natal_jd + 366 / 365.2425, tolerance = 1e-9)
})

test_that("Progressed Sun advances about a degree per year of life", {
  natal_jd <- 2451545
  prog_jd <- calculate_progressed_jd(natal_jd, as.Date("2030-01-01"))

  natal_sun <- calculate_planets(natal_jd)
  prog_sun <- calculate_planets(prog_jd)
  natal_lon <- natal_sun[natal_sun$name == "Sun", "longitude"]
  prog_lon <- prog_sun[prog_sun$name == "Sun", "longitude"]

  # ~30 days of real solar motion (~0.986 deg/day) for 30 years of life
  advance <- (prog_lon - natal_lon) %% 360
  expect_gt(advance, 29)
  expect_lt(advance, 31)
})

test_that("Cross aspects detect same-body pairs between two charts", {
  # Same jd for both charts: every transit body conjuncts its natal twin
  planets <- calculate_planets(2451545)
  cross <- calculate_cross_aspects(planets, planets)

  sun_sun <- cross[cross$planet1 == "Sun" & cross$planet2 == "Sun", ]
  expect_equal(nrow(sun_sun), 1)
  expect_equal(sun_sun$aspect, "conjunction")
  expect_equal(sun_sun$orb, 0)
  expect_true(sun_sun$major)

  # Every same-body pair is an exact conjunction
  same_body <- cross[cross$planet1 == cross$planet2, ]
  expect_equal(nrow(same_body), nrow(planets))
  expect_true(all(same_body$aspect == "conjunction"))
  expect_true(all(same_body$orb == 0))

  # Cross aspects are directional A x B: synthetic 2 x 2 check
  natal <- data.frame(name = c("A", "B"), longitude = c(0, 90),
                      stringsAsFactors = FALSE)
  outer <- data.frame(name = c("X", "Y"), longitude = c(120, 0),
                      stringsAsFactors = FALSE)
  cx <- calculate_cross_aspects(natal, outer)
  expect_true(all(cx$planet1 %in% natal$name))
  expect_true(all(cx$planet2 %in% outer$name))
  expect_equal(cx[cx$planet1 == "A" & cx$planet2 == "X", "aspect"], "trine")
  expect_equal(cx[cx$planet1 == "A" & cx$planet2 == "Y", "aspect"], "conjunction")
  expect_equal(cx[cx$planet1 == "B" & cx$planet2 == "X", "aspect"], "semisextile")
  expect_equal(cx[cx$planet1 == "B" & cx$planet2 == "Y", "aspect"], "square")

  # Shared orb table: 4 deg off a quincunx is out of orb across charts too
  off <- calculate_cross_aspects(
    data.frame(name = "A", longitude = 0, stringsAsFactors = FALSE),
    data.frame(name = "X", longitude = 154, stringsAsFactors = FALSE)
  )
  expect_equal(nrow(off), 0)
})

test_that("spread_longitudes fans crowded planets apart", {
  # Well-separated longitudes are unchanged
  spaced <- c(0, 90, 180, 270)
  expect_equal(spread_longitudes(spaced), spaced)

  # A tight cluster spreads to 7-degree spacing centered on its mean,
  # preserving order; input order is preserved in the output
  out <- spread_longitudes(c(100, 104, 102))
  expect_equal(out, c(95, 109, 102))

  # Minimum separation is honored (circularly)
  gaps <- diff(sort(out))
  expect_true(all(gaps >= 7 - 1e-9))

  # Chained cluster: 0, 5, 10 (0-5 and 5-10 within 7, 0-10 not)
  out2 <- spread_longitudes(c(0, 5, 10))
  expect_equal(sort(((out2 - 5 + 180) %% 360) - 180), c(-7, 0, 7))

  # Wraparound cluster at 0/360: 358 and 2 are 4 degrees apart
  out3 <- spread_longitudes(c(358, 2))
  expect_equal(out3, c(356.5, 3.5))
  expect_true(all(out3 >= 0 & out3 < 360))

  # Custom min_sep
  out4 <- spread_longitudes(c(10, 12), min_sep = 10)
  expect_equal(out4, c(6, 16))

  # Degenerate inputs
  expect_equal(spread_longitudes(numeric(0)), numeric(0))
  expect_equal(spread_longitudes(42), 42)
})

test_that("Biwheel SVG adds an outer ring without changing the natal wheel", {
  natal <- calculate_planets(2451545)
  houses <- calculate_houses_system(2451545, 40.7128, -74.0060)
  aspects <- calculate_aspects(natal)

  count_matches <- function(svg, pattern) {
    m <- gregexpr(pattern, svg, fixed = TRUE)[[1]]
    if (m[1] == -1) 0L else length(m)
  }

  # Natal-only chart: 13 planet groups, none marked as outer
  svg_natal <- build_chart_svg(natal, houses, aspects)
  expect_equal(count_matches(svg_natal, '<g class="planet-group"'), 13)
  expect_equal(count_matches(svg_natal, 'data-chart="outer"'), 0)
  expect_equal(count_matches(svg_natal, 'cross-aspect-line'), 0)

  # Biwheel: transit chart one year later
  transit_jd <- calculate_julian_day(as.Date("2001-01-01"), "12:00", "UTC")
  outer <- calculate_planets(transit_jd)
  cross <- calculate_cross_aspects(natal, outer)

  svg_bi <- build_chart_svg(natal, houses, aspects,
                            outer_planets = outer, cross_aspects = cross)

  # 13 natal groups plus 13 outer groups with the outer markers
  expect_equal(count_matches(svg_bi, '<g class="planet-group"'), 13)
  expect_equal(count_matches(svg_bi, '<g class="planet-group outer"'), 13)
  expect_equal(count_matches(svg_bi, 'data-chart="outer"'), 13)

  # Cross aspects render as dashed lines, one per cross aspect
  expect_gt(nrow(cross), 0)
  expect_equal(count_matches(svg_bi, 'class="aspect-line cross-aspect-line"'),
               nrow(cross))

  # Outer groups keep the TRUE longitude in data-longitude
  expect_true(all(sapply(seq_len(nrow(outer)), function(i) {
    grepl(sprintf('data-planet="%s" data-longitude="%.2f"',
                  outer$name[i], outer$longitude[i]),
          svg_bi, fixed = TRUE)
  })))

  # Natal-only rendering is byte-identical with explicit NULL overlay args
  expect_identical(
    svg_natal,
    build_chart_svg(natal, houses, aspects, 600,
                    outer_planets = NULL, cross_aspects = NULL)
  )

  # Natal wheel structural tag counts are unchanged by the new arguments
  expect_equal(count_matches(svg_natal, '<line'),
               12 + nrow(aspects))  # 12 house lines + natal aspect lines
  expect_equal(count_matches(svg_bi, '<line'),
               12 + nrow(aspects) + nrow(cross))
})

# Test astronomical calculations against known ephemeris values
# (reference values from Swiss Ephemeris; the pure-R engine is
# accurate to ~1-2 arcmin for planets, ~3 arcmin for the Moon)
library(testthat)

source("../../R/calculations/ephemeris.R")
source("../../R/calculations/astronomical_calc.R")
source("../../R/calculations/house_system.R")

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

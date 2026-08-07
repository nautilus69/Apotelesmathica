# Test interpretations engine
library(testthat)

# Source dependencies (%||%) and the interpretations engine
source("../../R/utils/data_helpers.R")
source("../../R/utils/interpretations.R")

planets <- c("Sun", "Moon", "Mercury", "Venus", "Mars",
             "Jupiter", "Saturn", "Uranus", "Neptune", "Pluto")
signs <- c("Aries", "Taurus", "Gemini", "Cancer", "Leo", "Virgo",
           "Libra", "Scorpio", "Sagittarius", "Capricorn", "Aquarius", "Pisces")

sign_fallback <- get_planet_in_sign_interpretation("NotAPlanet", "NotASign")
house_fallback <- get_planet_in_house_interpretation("NotAPlanet", 99)
rising_fallback <- get_rising_sign_interpretation("NotASign")
aspect_fallback <- get_aspect_interpretation("NotAnAspect")

test_that("All 120 planet-in-sign interpretations are substantive", {
  for (planet in planets) {
    for (sign in signs) {
      text <- get_planet_in_sign_interpretation(planet, sign)
      expect_type(text, "character")
      expect_gt(nchar(text), 40)
      expect_false(identical(text, sign_fallback))
      # Interpretations should mention the sign by name
      expect_true(grepl(sign, text, fixed = TRUE))
    }
  }
})

test_that("Planet-in-sign interpretations vary across placements", {
  texts <- sapply(signs, function(s) get_planet_in_sign_interpretation("Sun", s))
  expect_equal(length(unique(texts)), length(signs))

  # Openers should not all be identical templated phrases
  openers <- unique(substr(texts, 1, 8))
  expect_gt(length(openers), 1)
})

test_that("All 120 planet-in-house interpretations are substantive", {
  for (planet in planets) {
    for (house in 1:12) {
      text <- get_planet_in_house_interpretation(planet, house)
      expect_type(text, "character")
      expect_gt(nchar(text), 40)
      expect_false(identical(text, house_fallback))
    }
  }
})

test_that("All 12 rising sign interpretations are substantive", {
  for (sign in signs) {
    text <- get_rising_sign_interpretation(sign)
    expect_type(text, "character")
    expect_gt(nchar(text), 40)
    expect_false(identical(text, rising_fallback))
    expect_true(grepl(sign, text, fixed = TRUE))
  }
})

test_that("All aspect types have interpretations, including minors", {
  aspect_types <- c("Conjunction", "Opposition", "Trine", "Square", "Sextile",
                    "Quincunx", "Semisextile", "Semisquare", "Sesquiquadrate",
                    "Quintile", "Septile")

  for (aspect in aspect_types) {
    text <- get_aspect_interpretation(aspect)
    expect_type(text, "character")
    expect_gt(nchar(text), 40)
    expect_false(identical(text, aspect_fallback))
  }

  # Case-insensitive lookup
  expect_equal(get_aspect_interpretation("trine"),
               get_aspect_interpretation("Trine"))
})

test_that("Additional bodies have real interpretations", {
  for (body in c("North Node", "Lilith", "Chiron")) {
    expect_gt(nchar(get_planet_in_sign_interpretation(body, "Aries")), 40)
    expect_false(identical(get_planet_in_sign_interpretation(body, "Aries"), sign_fallback))
    expect_gt(nchar(get_planet_in_house_interpretation(body, 1)), 40)
    expect_false(identical(get_planet_in_house_interpretation(body, 1), house_fallback))
  }
})

test_that("Unknown keys fall back gracefully without errors", {
  # Unknown names
  expect_equal(get_planet_in_sign_interpretation("Vesta", "Aries"), sign_fallback)
  expect_equal(get_planet_in_sign_interpretation("Sun", "Ophiuchus"), sign_fallback)
  expect_equal(get_planet_in_house_interpretation("Sun", 13), house_fallback)
  expect_equal(get_planet_in_house_interpretation("Vulcan", 1), house_fallback)
  expect_equal(get_rising_sign_interpretation("Ophiuchus"), rising_fallback)
  expect_equal(get_aspect_interpretation("Novile"), aspect_fallback)

  # Degenerate inputs
  expect_no_error(get_planet_in_sign_interpretation(NULL, NULL))
  expect_no_error(get_planet_in_sign_interpretation(NA, NA))
  expect_no_error(get_planet_in_house_interpretation("Sun", NA))
  expect_no_error(get_rising_sign_interpretation(character(0)))
  expect_no_error(get_aspect_interpretation(NULL))

  expect_equal(get_planet_in_sign_interpretation(NULL, NULL), sign_fallback)
  expect_equal(get_rising_sign_interpretation(NULL), rising_fallback)

  # Fallbacks are non-empty, sensible strings
  for (fb in c(sign_fallback, house_fallback, rising_fallback, aspect_fallback)) {
    expect_type(fb, "character")
    expect_gt(nchar(fb), 0)
  }
})

test_that("House lookup accepts numeric and string house keys", {
  expect_equal(get_planet_in_house_interpretation("Moon", 4),
               get_planet_in_house_interpretation("Moon", "4"))
})

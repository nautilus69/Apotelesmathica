# Test validation functions
library(testthat)

# Source the validation file
source("../../R/utils/validation.R")

test_that("Time validation works correctly", {
  # Valid times
  expect_true(validate_time_input("12:30")$valid)
  expect_true(validate_time_input("00:00")$valid)
  expect_true(validate_time_input("23:59")$valid)

  # Invalid times
  expect_false(validate_time_input("25:00")$valid)
  expect_false(validate_time_input("12:60")$valid)
  expect_false(validate_time_input("invalid")$valid)
  expect_false(validate_time_input("")$valid)
})

test_that("Coordinate validation works correctly", {
  # Source coordinates file
  source("../../R/calculations/coordinates.R")

  # Valid coordinates
  expect_true(validate_coordinates(40.7128, -74.0060))
  expect_true(validate_coordinates(0, 0))
  expect_true(validate_coordinates(90, 180))
  expect_true(validate_coordinates(-90, -180))

  # Invalid coordinates
  expect_false(validate_coordinates(91, 0))
  expect_false(validate_coordinates(0, 181))
  expect_false(validate_coordinates(-91, 0))
  expect_false(validate_coordinates(0, -181))
  expect_false(validate_coordinates(NULL, 0))
  expect_false(validate_coordinates(0, NULL))
})

test_that("Location string normalization collapses whitespace", {
  source("../../R/calculations/coordinates.R")

  expect_equal(normalize_location("  London, UK  "), "London, UK")
  expect_equal(normalize_location("New   York,\tUSA"), "New York, USA")
  expect_equal(normalize_location("Paris"), "Paris")
  expect_equal(normalize_location("   "), "")
})

test_that("Geocoding and timezone lookups are memoised per process", {
  source("../../R/calculations/coordinates.R")

  expect_true(memoise::is.memoised(geocode_location_cached))
  expect_true(memoise::is.memoised(timezone_lookup_cached))

  # Timezone lookup is offline (lutz bundled data) - safe to exercise.
  memoise::forget(timezone_lookup_cached)
  expect_false(memoise::has_cache(timezone_lookup_cached)(51.5074, -0.1278))
  tz1 <- get_timezone(51.5074, -0.1278)
  expect_true(memoise::has_cache(timezone_lookup_cached)(51.5074, -0.1278))
  tz2 <- get_timezone(51.5074, -0.1278)
  expect_identical(tz1, tz2)
  expect_equal(tz1, "Europe/London")
})

test_that("Date range validation works correctly", {
  # Valid dates
  expect_true(validate_date_range(as.Date("2000-01-01")))
  expect_true(validate_date_range(Sys.Date()))

  # Invalid dates
  expect_false(validate_date_range(as.Date("2050-01-01")))
  expect_false(validate_date_range(NULL))
  expect_false(validate_date_range(NA))
})

# Test saved-charts storage layer
library(testthat)

# Source dependencies
source("../../R/utils/data_helpers.R")
source("../../R/storage/database.R")
source("../../R/storage/charts.R")

# Each test block uses its own temporary SQLite file so tests are isolated
# from the real app database and from each other.
new_test_db <- function() {
  tempfile(fileext = ".sqlite")
}

# Insert a user row directly (charts tests don't need real password hashing)
new_test_user <- function(db, email) {
  with_db(function(con) {
    DBI::dbExecute(
      con,
      "INSERT INTO users (email, password_hash, created_at) VALUES (?, ?, ?)",
      params = list(email, "not-a-real-hash", format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"))
    )
    as.integer(DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1])
  }, db_path = db)
}

sample_input <- function() {
  list(
    date = as.Date("1990-06-15"),
    time = "14:30",
    location_method = "city",
    location = "New York, USA",
    latitude = 40.7128,
    longitude = -74.0060,
    house_system = "P"
  )
}

test_that("Saving a chart makes it appear in list_charts", {
  db <- new_test_db()
  user_id <- new_test_user(db, "alice@example.com")

  result <- save_chart(user_id, "My natal chart", sample_input(), db_path = db)

  expect_true(result$success)
  expect_true(is.integer(result$chart_id))

  charts <- list_charts(user_id, db_path = db)

  expect_equal(nrow(charts), 1)
  expect_equal(charts$id[1], result$chart_id)
  expect_equal(charts$name[1], "My natal chart")
  expect_true(nzchar(charts$created_at[1]))

  unlink(db)
})

test_that("get_chart returns the saved inputs faithfully", {
  db <- new_test_db()
  user_id <- new_test_user(db, "bob@example.com")
  input <- sample_input()

  saved <- save_chart(user_id, "Faithful chart", input, db_path = db)
  loaded <- get_chart(saved$chart_id, user_id, db_path = db)

  expect_false(is.null(loaded))
  expect_equal(as.Date(loaded$date), input$date)
  expect_equal(loaded$time, input$time)
  expect_equal(loaded$location_method, input$location_method)
  expect_equal(loaded$location, input$location)
  expect_equal(loaded$latitude, input$latitude)
  expect_equal(loaded$longitude, input$longitude)
  expect_equal(loaded$house_system, input$house_system)

  unlink(db)
})

test_that("NULL location fields round-trip as NULL", {
  db <- new_test_db()
  user_id <- new_test_user(db, "carol@example.com")

  input <- sample_input()
  input$location <- NULL  # coordinates-only chart

  saved <- save_chart(user_id, "Coords chart", input, db_path = db)
  loaded <- get_chart(saved$chart_id, user_id, db_path = db)

  expect_null(loaded$location)
  expect_equal(loaded$latitude, input$latitude)

  unlink(db)
})

test_that("get_chart with the wrong user_id returns NULL", {
  db <- new_test_db()
  owner_id <- new_test_user(db, "dave@example.com")
  other_id <- new_test_user(db, "eve@example.com")

  saved <- save_chart(owner_id, "Private chart", sample_input(), db_path = db)

  expect_null(get_chart(saved$chart_id, other_id, db_path = db))
  expect_false(is.null(get_chart(saved$chart_id, owner_id, db_path = db)))

  unlink(db)
})

test_that("delete_chart removes the chart", {
  db <- new_test_db()
  user_id <- new_test_user(db, "frank@example.com")

  saved <- save_chart(user_id, "Ephemeral chart", sample_input(), db_path = db)
  expect_equal(nrow(list_charts(user_id, db_path = db)), 1)

  deleted <- delete_chart(saved$chart_id, user_id, db_path = db)

  expect_equal(deleted, 1L)
  expect_equal(nrow(list_charts(user_id, db_path = db)), 0)
  expect_null(get_chart(saved$chart_id, user_id, db_path = db))

  unlink(db)
})

test_that("Deleting another user's chart is a no-op", {
  db <- new_test_db()
  owner_id <- new_test_user(db, "gina@example.com")
  other_id <- new_test_user(db, "hank@example.com")

  saved <- save_chart(owner_id, "Protected chart", sample_input(), db_path = db)

  deleted <- delete_chart(saved$chart_id, other_id, db_path = db)

  expect_equal(deleted, 0L)
  expect_equal(nrow(list_charts(owner_id, db_path = db)), 1)
  expect_false(is.null(get_chart(saved$chart_id, owner_id, db_path = db)))

  unlink(db)
})

test_that("save_chart rejects missing user or empty name", {
  db <- new_test_db()
  user_id <- new_test_user(db, "ivy@example.com")

  no_user <- save_chart(NULL, "A chart", sample_input(), db_path = db)
  expect_false(no_user$success)

  no_name <- save_chart(user_id, "   ", sample_input(), db_path = db)
  expect_false(no_name$success)

  expect_equal(nrow(list_charts(user_id, db_path = db)), 0)

  unlink(db)
})

test_that("list_charts returns newest chart first", {
  db <- new_test_db()
  user_id <- new_test_user(db, "jack@example.com")

  save_chart(user_id, "First chart", sample_input(), db_path = db)
  save_chart(user_id, "Second chart", sample_input(), db_path = db)

  charts <- list_charts(user_id, db_path = db)

  expect_equal(nrow(charts), 2)
  expect_equal(charts$name[1], "Second chart")
  expect_equal(charts$name[2], "First chart")

  unlink(db)
})

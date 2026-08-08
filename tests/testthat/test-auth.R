# Test authentication and database storage
library(testthat)

# Source dependencies
source("../../R/utils/data_helpers.R")
source("../../R/storage/database.R")
source("../../R/utils/auth.R")

# Each test block uses its own temporary SQLite file so tests are isolated
# from the real app database and from each other.
new_test_db <- function() {
  tempfile(fileext = ".sqlite")
}

test_that("Database schema initializes with both tables", {
  db <- new_test_db()

  tables <- with_db(function(con) {
    DBI::dbListTables(con)
  }, db_path = db)

  expect_true("users" %in% tables)
  expect_true("saved_charts" %in% tables)

  unlink(db)
})

test_that("User registration succeeds with valid input", {
  db <- new_test_db()

  result <- register_user("alice@example.com", "supersecret1", db_path = db)

  expect_true(result$success)
  expect_true(is.integer(result$user_id))
  expect_gt(result$user_id, 0)

  unlink(db)
})

test_that("Registration rejects invalid email and short password", {
  db <- new_test_db()

  bad_email <- register_user("not-an-email", "supersecret1", db_path = db)
  expect_false(bad_email$success)

  short_pw <- register_user("bob@example.com", "short", db_path = db)
  expect_false(short_pw$success)

  unlink(db)
})

test_that("Duplicate email is rejected politely", {
  db <- new_test_db()

  first <- register_user("carol@example.com", "supersecret1", db_path = db)
  expect_true(first$success)

  duplicate <- register_user("carol@example.com", "othersecret2", db_path = db)
  expect_false(duplicate$success)
  expect_null(duplicate$user_id)
  expect_true(nzchar(duplicate$message))

  unlink(db)
})

test_that("Correct password verifies successfully", {
  db <- new_test_db()

  reg <- register_user("dave@example.com", "supersecret1", db_path = db)
  result <- verify_user("dave@example.com", "supersecret1", db_path = db)

  expect_true(result$success)
  expect_equal(result$user_id, reg$user_id)

  unlink(db)
})

test_that("Wrong password fails to verify", {
  db <- new_test_db()

  register_user("erin@example.com", "supersecret1", db_path = db)
  result <- verify_user("erin@example.com", "wrongpassword", db_path = db)

  expect_false(result$success)
  expect_null(result$user_id)

  unlink(db)
})

test_that("Unknown email fails with the SAME message as wrong password", {
  db <- new_test_db()

  register_user("frank@example.com", "supersecret1", db_path = db)

  wrong_password <- verify_user("frank@example.com", "wrongpassword", db_path = db)
  unknown_email <- verify_user("nobody@example.com", "supersecret1", db_path = db)

  expect_false(wrong_password$success)
  expect_false(unknown_email$success)
  expect_identical(wrong_password$message, unknown_email$message)

  unlink(db)
})

test_that("Stored password hash is not plaintext and is salted per user", {
  db <- new_test_db()

  register_user("gina@example.com", "samepassword1", db_path = db)
  register_user("hank@example.com", "samepassword1", db_path = db)

  hashes <- with_db(function(con) {
    DBI::dbGetQuery(
      con,
      "SELECT email, password_hash FROM users WHERE email IN (?, ?)",
      params = list("gina@example.com", "hank@example.com")
    )
  }, db_path = db)

  expect_equal(nrow(hashes), 2)

  # Hash is never the plaintext password
  expect_false(any(hashes$password_hash == "samepassword1"))

  # Same password produces different hashes for different users (salted)
  expect_false(hashes$password_hash[1] == hashes$password_hash[2])

  unlink(db)
})

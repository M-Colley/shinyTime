test_that("updateTimeInput clears input with empty string or NA", {
  sent <- NULL
  mock_session <- list(
    sendInputMessage = function(inputId, message) {
      sent <<- list(inputId = inputId, message = message)
    }
  )

  updateTimeInput(mock_session, "t1", value = "")
  expect_equal(sent$inputId, "t1")
  expect_equal(
    sent$message,
    list(value = list(hour = "", min = "", sec = "", civilian = ""))
  )

  sent <- NULL
  updateTimeInput(mock_session, "t1", value = NA)
  expect_equal(
    sent$message,
    list(value = list(hour = "", min = "", sec = "", civilian = ""))
  )

  sent <- NULL
  updateTimeInput(mock_session, "t1", value = hms::hms(NA))
  expect_equal(
    sent$message,
    list(value = list(hour = "", min = "", sec = "", civilian = ""))
  )
})

test_that("updateTimeInput preserves existing value when value is NULL", {
  sent <- NULL
  mock_session <- list(
    sendInputMessage = function(inputId, message) {
      sent <<- list(inputId = inputId, message = message)
    }
  )

  updateTimeInput(mock_session, "t1", label = "New label", value = NULL)
  expect_equal(sent$message, list(label = "New label"))
})

test_that("updateTimeInput accepts character strings and hms values", {
  sent <- NULL
  mock_session <- list(
    sendInputMessage = function(inputId, message) {
      sent <<- list(inputId = inputId, message = message)
    }
  )

  updateTimeInput(mock_session, "t1", value = "21:32:43")
  expect_equal(
    sent$message,
    list(value = list(hour = "21", min = "32", sec = "43", civilian = "PM"))
  )

  updateTimeInput(mock_session, "t1", value = hms::as_hms("09:05:01"))
  expect_equal(
    sent$message,
    list(value = list(hour = "09", min = "05", sec = "01", civilian = "AM"))
  )
})

test_that("timeInput handles empty string and NA across options", {
  html_default <- as.character(timeInput("t1", "Time", value = ""))
  expect_false(grepl('value="NA"', html_default, fixed = TRUE))
  expect_true(grepl('value=""', html_default, fixed = TRUE))

  html_steps <- as.character(timeInput("t2", "Time", value = "", minute.steps = 5))
  expect_false(grepl('value="NA"', html_steps, fixed = TRUE))

  html_civ <- as.character(timeInput("t3", "Time", value = "", use.civilian = TRUE))
  expect_false(grepl('value="NA"', html_civ, fixed = TRUE))

  html_na <- as.character(timeInput("t4", "Time", value = NA, minute.steps = 5, use.civilian = TRUE))
  expect_false(grepl('value="NA"', html_na, fixed = TRUE))
})

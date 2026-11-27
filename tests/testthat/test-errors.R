# Unit tests for the internal abort_tidyplate() helper in R/errors.R.

test_that("abort_tidyplate signals specific and common error classes", {
  classes <- c(
    "tidyplate_invalid_argument",
    "tidyplate_file_not_found",
    "tidyplate_unsupported_file",
    "tidyplate_invalid_format",
    "tidyplate_invalid_well_id",
    "tidyplate_invalid_plate_name",
    "tidyplate_empty_plate"
  )

  for (cls in classes) {
    err <- tryCatch(
      abort_tidyplate("Invalid input.", class = cls),
      error = identity
    )

    expect_s3_class(err, cls)
    expect_s3_class(err, "tidyplate_error")
    expect_s3_class(err, "rlang_error")
    expect_s3_class(err, "error")
    expect_identical(class(err)[1:2], c(cls, "tidyplate_error"))
    expect_identical(conditionMessage(err), "Invalid input.")
    expect_null(conditionCall(err))
  }
})

test_that("abort_tidyplate supports specific and general error handlers", {
  specific <- tryCatch(
    abort_tidyplate("Invalid format.", "tidyplate_invalid_format"),
    tidyplate_invalid_format = function(e) "specific",
    tidyplate_error = function(e) "general"
  )
  expect_identical(specific, "specific")

  general <- tryCatch(
    abort_tidyplate("File not found.", "tidyplate_file_not_found"),
    tidyplate_error = function(e) "general"
  )
  expect_identical(general, "general")
})

test_that("abort_tidyplate does not assign unrelated error classes", {
  err <- tryCatch(
    abort_tidyplate("Invalid well.", "tidyplate_invalid_well_id"),
    error = identity
  )

  expect_false(inherits(err, "tidyplate_invalid_format"))
  expect_false(inherits(err, "tidyplate_file_not_found"))
})

test_that("abort_tidyplate preserves multiple supplied classes", {
  classes <- c("tidyplate_invalid_format", "tidyplate_invalid_argument")
  err <- tryCatch(
    abort_tidyplate("Invalid plate.", classes),
    error = identity
  )

  expect_identical(class(err)[1:3], c(classes, "tidyplate_error"))
})

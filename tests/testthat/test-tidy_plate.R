# Supported geometries and file formats --------------------------------------
plate_dimensions <- list(
  `6` = c(2L, 3L), `12` = c(3L, 4L), `24` = c(4L, 6L),
  `48` = c(6L, 8L), `96` = c(8L, 12L),
  `384` = c(16L, 24L), `1536` = c(32L, 48L)
)

invalid_cases <- c(
  extraCol          = "tidyplate_error_invalid_geometry",
  twoPlatesExtraCol = "tidyplate_error_invalid_geometry",
  noName            = "tidyplate_error_plate_names",
  sameNames         = "tidyplate_error_plate_names",
  badColRowName     = "tidyplate_error_row_ids",
  emptyColRowName   = "tidyplate_error_row_ids",
  badRowName        = "tidyplate_error_row_ids",
  emptyRowName      = "tidyplate_error_row_ids",
  badColName        = "tidyplate_error_column_ids",
  emptyColName      = "tidyplate_error_column_ids"
)

for (size in names(plate_dimensions)) {
  for (ext in c("csv", "xlsx")) {
    fixture <- function(name) {
      file.path("test_data", size, paste0(name, ".", ext))
    }

    read_plate <- function(name, well_id = "wells") {
      suppressMessages(tidy_plate(fixture(name), well_id = well_id))
    }

    label <- paste(size, ext, sep = "-")
    nr <- plate_dimensions[[size]][1L]
    nc <- plate_dimensions[[size]][2L]
    rows <- c(LETTERS, paste0("A", LETTERS))[seq_len(nr)]
    expected_wells <- sort(paste0(
      rep(rows, each = nc), rep(sprintf("%02d", seq_len(nc)), times = nr)
    ))

    test_that(paste(label, "numeric plates work"), {
      result <- read_plate("allPlatesNumeric")
      expect_gt(ncol(result), 1L)
      expect_true(all(vapply(result[-1L], is.numeric, logical(1L))))
    })

    test_that(paste(label, "character plates work"), {
      result <- read_plate("allPlatesChar")
      expect_gt(ncol(result), 1L)
      expect_true(all(vapply(result[-1L], is.character, logical(1L))))
    })

    test_that(paste(label, "complete plates work"), {
      result <- read_plate("allWellIds")
      expect_s3_class(result, "tbl_df")
      expect_named(result, c("wells", "values"))
      expect_equal(nrow(result), as.integer(size))
      expect_identical(result$wells, expected_wells)
      expect_identical(result$values, result$wells)
    })

    test_that(paste(label, "missing wells are removed"), {
      result <- read_plate("wellIdsAndEmptyWells")
      expect_identical(result$values, result$wells)
      expect_lt(nrow(result), as.integer(size))
      expect_gt(nrow(result), 0L)
      expect_false(anyNA(result$values))
      expect_true(all(result$wells %in% expected_wells))
    })

    test_that(paste(label, "partially empty plates work"), {
      result <- read_plate("oneFullOnePartEmpty")
      expect_named(result, c("wells", "full", "partial"))
      expect_equal(nrow(result), as.integer(size))
      expect_identical(result$full, result$wells)
      expect_true(anyNA(result$partial))
      expect_true(any(!is.na(result$partial)))
      expect_true(all(is.na(result$partial) | result$partial == result$wells))
    })

    test_that(paste(label, "default well_id works"), {
      result <- suppressMessages(tidy_plate(fixture("allWellIds")))
      expect_s3_class(result, "tbl_df")
      expect_identical(names(result)[1L], "well")
    })

    test_that(paste(label, "custom well_id works"), {
      result <- read_plate("allWellIds", well_id = "well_position")
      expect_identical(names(result)[1L], "well_position")
      expect_identical(result$well_position, expected_wells)
    })

    test_that(paste(label, "special characters work"), {
      result <- read_plate("weirdCharacters")
      expect_identical(result$values[1:3], c("#a", "`abc", "~"))
    })

    test_that(paste(label, "single well works"), {
      result <- read_plate("oneWell")
      expect_equal(nrow(result), 1L)
      expect_identical(result$values, "singleton")
      expect_true(result$wells %in% expected_wells)
    })

    for (case in names(invalid_cases)) {
      test_that(paste(label, "rejects", case), {
        expect_error(tidy_plate(fixture(case), well_id = "wells"),
          class = invalid_cases[[case]]
        )
      })
    }

    test_that(paste(label, "rejects conflicting well_id"), {
      expect_error(
        tidy_plate(fixture("oneFullOnePartEmpty"), well_id = "full"),
        class = "tidyplate_error_invalid_well_id"
      )
    })
  }
}

# Input argument validation -------------------------------------------------
test_that("tidy_plate rejects invalid file arguments", {
  invalid <- list(
    NULL, character(0), NA_character_, "",
    TRUE, 1, 1L, c("a.csv", "b.csv")
  )
  for (file in invalid) {
    expect_error(tidy_plate(file), class = "tidyplate_error_invalid_file")
  }
})

test_that("tidy_plate rejects invalid well_id arguments", {
  file <- file.path("test_data", "96", "allWellIds.csv")
  invalid <- list(
    NULL, character(0), NA_character_, "",
    1, 1L, TRUE, c("xxx", "yyy")
  )
  for (well_id in invalid) {
    expect_error(tidy_plate(file, well_id = well_id),
      class = "tidyplate_error_invalid_well_id"
    )
  }
})

test_that("tidy_plate rejects nonexistent files", {
  for (ext in c("csv", "xls", "xlsx")) {
    expect_error(tidy_plate(tempfile(fileext = paste0(".", ext))),
      class = "tidyplate_error_file_not_found"
    )
  }
})

test_that("tidy_plate rejects unsupported file formats", {
  expect_error(tidy_plate("test_data/badFileType.txt"),
    class = "tidyplate_error_file_format"
  )
})

test_that("tidy_plate rejects empty files", {
  expect_error(tidy_plate("test_data/emptyFile.csv"),
    class = "tidyplate_error_empty_input"
  )
})

# Regression tests for the v4 extraction algorithm --------------------------
# Use temporary CSVs without adding a package dependency.
with_plate_csv <- function(lines, code) {
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  writeLines(lines, file)
  code(file)
}

test_that("tidy_plate supports mixed types across plates", {
  with_plate_csv(c(
    "numeric,1,2,3", "A,10,20,30", "B,40,50,60", ",,,",
    "character,1,2,3", "A,a,b,c", "B,d,e,f"
  ), function(file) {
    result <- suppressMessages(tidy_plate(file))
    expect_identical(result$numeric, c(10L, 20L, 30L, 40L, 50L, 60L))
    expect_identical(result$character, letters[1:6])
  })
})

test_that("tidy_plate retains the union of populated wells", {
  with_plate_csv(c(
    "numeric,1,2,3", "A,10,,", "B,,,30", ",,,",
    "character,1,2,3", "A,,hello,", "B,,,world"
  ), function(file) {
    result <- suppressMessages(tidy_plate(file))
    expect_identical(result$well, c("A01", "A02", "B03"))
    expect_identical(result$numeric, c(10L, NA_integer_, 30L))
    expect_identical(result$character, c(NA_character_, "hello", "world"))
  })
})

test_that("tidy_plate rejects completely empty plates", {
  with_plate_csv(c("values,1,2,3", "A,,,", "B,,,"), function(file) {
    expect_error(tidy_plate(file), class = "tidyplate_error_empty_plates")
  })
})

test_that("tidy_plate permits an empty plate beside a populated plate", {
  with_plate_csv(c(
    "full,1,2,3", "A,10,20,30", "B,40,50,60", ",,,",
    "empty,1,2,3", "A,,,", "B,,,"
  ), function(file) {
    result <- suppressMessages(tidy_plate(file))
    expect_named(result, c("well", "full", "empty"))
    expect_equal(nrow(result), 6L)
    expect_true(all(is.na(result$empty)))
    expect_false(anyNA(result$full))
  })
})

test_that("tidy_plate rejects nonempty separator rows", {
  with_plate_csv(c(
    "plate1,1,2,3", "A,10,20,30", "B,40,50,60", ",unexpected,,",
    "plate2,1,2,3", "A,11,21,31", "B,41,51,61"
  ), function(file) {
    expect_error(tidy_plate(file), class = "tidyplate_error_separator")
  })
})

test_that("tidyplate errors inherit from the parent class", {
  err <- tryCatch(tidy_plate(tempfile(fileext = ".csv")), error = identity)
  expect_s3_class(err, "tidyplate_error_file_not_found")
  expect_s3_class(err, "tidyplate_error")
  expect_s3_class(err, "rlang_error")
})

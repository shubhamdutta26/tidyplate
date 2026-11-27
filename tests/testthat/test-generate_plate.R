# Tests for the optimized, self-contained generate_plate().
# Temporary files are isolated and cleaned up even when a test fails.
with_plate_files <- function(code) {
  files <- c(
    csv = tempfile(fileext = ".csv"),
    xlsx = tempfile(fileext = ".xlsx")
  )
  on.exit(unlink(files), add = TRUE)
  code(files)
}

plate_fixture <- function() {
  tibble::tibble(
    well = c("A01", "A02", "A03", "B01", "B02"),
    values = c(10, 15, 20, 25, 30)
  )
}

# Valid inputs and output files ---------------------------------------------
test_that("generate_plate creates CSV and XLSX files", {
  with_plate_files(function(files) {
    df <- tibble::tibble(well_id = c("A01", "B02"), value = c(10, 20))
    for (file in files) {
      generate_plate(df, "well_id", 96, file)
      expect_true(file.exists(file))
      expect_gt(file.info(file)$size, 0)
    }
  })
})

test_that("generate_plate accepts both data frames and tibbles", {
  with_plate_files(function(files) {
    df <- plate_fixture()
    generate_plate(df, "well", 96, files[["csv"]])
    expected <- readLines(files[["csv"]])

    expect_silent(generate_plate(as.data.frame(df), "well", 96, files[["csv"]]))
    expect_identical(readLines(files[["csv"]]), expected)
  })
})

test_that("generate_plate accepts a well column name or numeric index", {
  with_plate_files(function(files) {
    df <- plate_fixture()[c("values", "well")]
    generate_plate(df, "well", 96, files[["csv"]])
    expected <- readLines(files[["csv"]])

    for (index in list(2L, 2)) {
      generate_plate(df, index, 96, files[["csv"]])
      expect_identical(readLines(files[["csv"]]), expected)
    }

    restored <- suppressMessages(tidy_plate(files[["csv"]]))
    expect_identical(names(restored), c("well", "values"))
    expect_equal(restored, df[c("well", "values")])
  })
})

# Round-trip tests for all supported geometries -----------------------------
for (type in c(6L, 12L, 24L, 48L, 96L, 384L, 1536L)) {
  for (ext in c("csv", "xlsx")) {
    test_that(paste("generate_plate round-trips", type, "wells as", ext), {
      with_plate_files(function(files) {
        input <- system.file(
          "extdata", sprintf("example_%s_well.%s", type, ext),
          package = "tidyplate"
        )
        expect_true(nzchar(input))
        if (!nzchar(input)) stop("Missing example fixture.", call. = FALSE)

        expected <- suppressMessages(tidy_plate(input))
        generate_plate(expected, "well", type, files[[ext]])
        restored <- suppressMessages(tidy_plate(files[[ext]]))

        expect_identical(names(restored), names(expected))
        expect_identical(restored$well, expected$well)
        # Allow only small floating-point differences from text serialization.
        expect_equal(restored, expected, tolerance = 1e-12)
      })
    })
  }
}

# Independently verify exported layout and positions ------------------------
test_that("generate_plate exports correct headers, values and separators", {
  with_plate_files(function(files) {
    # Shuffled wells, multiple measurement columns, and missing measurements.
    df <- tibble::tibble(
      well = c("H12", "A01", "B02"),
      value = c(30L, 10L, 20L),
      group = c("gamma", "alpha", NA_character_)
    )
    expected <- df[order(df$well), ]

    for (ext in names(files)) {
      file <- files[[ext]]
      generate_plate(df, "well", 96, file)

      raw <- if (ext == "csv") {
        utils::read.csv(file,
          header = FALSE, colClasses = "character",
          na.strings = "", check.names = FALSE
        )
      } else {
        readxl::read_xlsx(file,
          col_names = FALSE, col_types = "text",
          .name_repair = "minimal"
        )
      }
      raw <- as.matrix(raw)

      expect_equal(dim(raw), c(19L, 13L))
      expect_identical(unname(raw[c(1L, 11L), 1L]), c("value", "group"))
      expect_identical(unname(raw[1L, -1L]), as.character(1:12))
      expect_identical(unname(raw[11L, -1L]), as.character(1:12))
      expect_identical(unname(raw[2:9, 1L]), LETTERS[1:8])
      expect_identical(unname(raw[12:19, 1L]), LETTERS[1:8])
      expect_true(all(is.na(raw[10L, ]) | raw[10L, ] == ""))

      # A01, B02 and H12 in the two physical plate blocks.
      expect_identical(
        unname(raw[cbind(c(2L, 3L, 9L), c(2L, 3L, 13L))]),
        c("10", "20", "30")
      )
      expect_identical(
        unname(raw[cbind(c(12L, 13L, 19L), c(2L, 3L, 13L))]),
        c("alpha", NA_character_, "gamma")
      )
      expect_true(is.na(raw[2L, 3L]) || raw[2L, 3L] == "")

      restored <- suppressMessages(tidy_plate(file))
      expect_equal(restored, expected, tolerance = 1e-12)
    }
  })
})

test_that("generate_plate exports the correct single-plate dimensions", {
  with_plate_files(function(files) {
    df <- tibble::tibble(well = c("A01", "A02"), value = c(10, 20))
    for (ext in names(files)) {
      file <- files[[ext]]
      generate_plate(df, "well", 96, file)
      raw <- if (ext == "csv") {
        utils::read.csv(file, header = FALSE)
      } else {
        readxl::read_xlsx(file, col_names = FALSE, .name_repair = "minimal")
      }
      expect_equal(dim(raw), c(9L, 13L))
    }
  })
})

# Error classes ------------------------------------------------------------
test_that("generate_plate rejects non-data-frame input", {
  expect_error(
    generate_plate(1, "well", 96, tempfile(fileext = ".csv")),
    class = "tidyplate_invalid_argument"
  )
})

test_that("generate_plate rejects invalid well column references", {
  df <- plate_fixture()
  file <- tempfile(fileext = ".csv")
  for (id in list(
    list("well"), "nonexistent", 20L, 3, 0L, -1L,
    1.5, NA_character_, character(), c("well", "values")
  )) {
    expect_error(generate_plate(df, id, 96, file),
      class = "tidyplate_invalid_well_id"
    )
  }
})

test_that("generate_plate rejects unsupported plate dimensions", {
  df <- plate_fixture()
  file <- tempfile(fileext = ".csv")
  for (type in list(100L, NA_integer_, integer(), c(6L, 12L))) {
    expect_error(generate_plate(df, "well", type, file),
      class = "tidyplate_invalid_format"
    )
  }
})

test_that("generate_plate rejects invalid output paths and extensions", {
  df <- plate_fixture()
  for (file in list(NULL, NA_character_, "", 1, c("a.csv", "b.csv"))) {
    expect_error(generate_plate(df, "well", 96, file),
      class = "tidyplate_invalid_argument"
    )
  }
  expect_error(generate_plate(df, "well", 96, tempfile(fileext = ".txt")),
    class = "tidyplate_unsupported_file"
  )
})

test_that("generate_plate rejects invalid wells and duplicate wells", {
  file <- tempfile(fileext = ".csv")
  for (ids in list(
    c("Z99", "A00"), c("A01", NA_character_),
    c("A01", "A01"), c("A1", "A02")
  )) {
    df <- tibble::tibble(well = ids, value = c(10, 20))
    expect_error(generate_plate(df, "well", 96, file),
      class = "tidyplate_invalid_well_id"
    )
  }
})

test_that("generate_plate validates exact boundaries for every plate type", {
  limits <- data.frame(
    type = c(6L, 12L, 24L, 48L, 96L, 384L, 1536L),
    last = c("B03", "C04", "D06", "F08", "H12", "P24", "AF48"),
    extra_row = c("C01", "D01", "E01", "G01", "I01", "Q01", "AG01"),
    extra_col = c("A04", "A05", "A07", "A09", "A13", "A25", "A49")
  )
  with_plate_files(function(files) {
    file <- files[["csv"]]
    for (i in seq_len(nrow(limits))) {
      type <- limits$type[i]
      df <- tibble::tibble(well = limits$last[i], value = 10L)
      expect_silent(generate_plate(df, "well", type, file))
      expect_equal(suppressMessages(tidy_plate(file)), df)
      for (well in c(limits$extra_row[i], limits$extra_col[i])) {
        df$well <- well
        expect_error(generate_plate(df, "well", type, file),
          class = "tidyplate_invalid_well_id"
        )
      }
    }
  })
})

test_that("generate_plate supports AA-AF wells only for 1536-well plates", {
  df <- tibble::tibble(
    well_id = paste0("A", LETTERS[1:6], sprintf("%02d", 1:6)),
    values = seq(5, 30, by = 5)
  )
  with_plate_files(function(files) {
    file <- files[["csv"]]
    expect_error(generate_plate(df, "well_id", 96, file),
      class = "tidyplate_invalid_well_id"
    )
    expect_silent(generate_plate(df, "well_id", 1536, file))
    expect_equal(
      suppressMessages(tidy_plate(file, well_id = "well_id")),
      df[order(df$well_id), ]
    )
  })
})

test_that("generate_plate rejects missing or duplicated plate names", {
  file <- tempfile(fileext = ".csv")
  for (ids in list(
    c("well", "", "other"), c("well", " ", "other"),
    c("well", "value", "value"), c("well", "well", "other"),
    c("well", NA_character_, "other")
  )) {
    df <- data.frame(well = "A01", x = 10, y = 20)
    names(df) <- ids
    expect_error(generate_plate(df, 1L, 96, file),
      class = "tidyplate_invalid_plate_name"
    )
  }
})

test_that("generate_plate requires at least one measurement column", {
  df <- tibble::tibble(well = "A01")
  expect_error(generate_plate(df, "well", 96, tempfile(fileext = ".csv")),
    class = "tidyplate_empty_plate"
  )
})

test_that("generate_plate errors inherit from tidyplate_error", {
  expect_error(generate_plate(1, "well", 96, tempfile(fileext = ".csv")),
    class = "tidyplate_error"
  )
})

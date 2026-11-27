# Use a fresh directory per test and clean up even if an assertion fails.
with_build_plate_dir <- function(code) {
  dir <- tempfile("tidyplate-build-")
  dir.create(dir)
  old_wd <- getwd()
  on.exit(
    {
      setwd(old_wd)
      unlink(dir, recursive = TRUE)
    },
    add = TRUE
  )
  code(dir)
}

# Read templates independently of the tidyplate implementation.
read_build_plate_template <- function(file) {
  if (tolower(tools::file_ext(file)) == "csv") {
    utils::read.csv(file,
      header = FALSE, colClasses = "character",
      na.strings = "", blank.lines.skip = FALSE
    )
  } else {
    readxl::read_xlsx(file,
      col_names = FALSE, col_types = "text",
      .name_repair = "minimal"
    )
  }
}

plate_types <- c(6L, 12L, 24L, 48L, 96L, 384L, 1536L)
row_counts <- c(2L, 3L, 4L, 6L, 8L, 16L, 32L)
col_counts <- c(3L, 4L, 6L, 8L, 12L, 24L, 48L)

for (i in seq_along(plate_types)) {
  test_that(paste("build_plate creates valid empty", plate_types[i], "well templates"), {
    with_build_plate_dir(function(dir) {
      nr <- row_counts[i]
      nc <- col_counts[i]
      headers <- 1L + (0:2) * (nr + 2L)
      gaps <- headers[-1L] - 1L
      rows <- rep(headers, each = nr) + rep(seq_len(nr), 3L)
      labels <- c(LETTERS, paste0("A", LETTERS[1:6]))[seq_len(nr)]

      for (ext in c("csv", "xlsx")) {
        file <- file.path(dir, paste0("template.", ext))
        build_plate(plate_type = plate_types[i], n_plates = 3L, file = file)
        expect_true(file.exists(file))
        raw <- read_build_plate_template(file)

        expect_equal(dim(raw), c(3L * (nr + 2L) - 1L, nc + 1L))
        expect_identical(raw[[1L]][headers], paste0("plate_", 1:3))
        expect_identical(raw[[1L]][rows], rep(labels, 3L))
        expect_identical(
          unname(as.matrix(raw[headers, -1L, drop = FALSE])),
          matrix(rep(as.character(seq_len(nc)), each = 3L), nrow = 3L)
        )
        expect_true(all(is.na(raw[gaps, , drop = FALSE])))
        expect_true(all(is.na(raw[rows, -1L, drop = FALSE])))
        expect_identical(view_plate_names(file), paste0("plate_", 1:3))
        expect_error(check_plate(file), class = "tidyplate_empty_plate")
        # The original V4 download predates custom error classes. Keep this
        # cross-function assertion compatible with that version too.
        expect_error(tidy_plate(file), "Plate(s) are empty.", fixed = TRUE)
      }
    })
  })
}

test_that("build_plate rejects unsupported plate types", {
  for (type in list("x", TRUE, 2.4, NA_integer_, integer(), c(6, 12))) {
    expect_error(build_plate(plate_type = type), class = "tidyplate_invalid_format")
  }
})

test_that("build_plate retains the deprecated file_type argument", {
  with_build_plate_dir(function(dir) {
    old <- options(lifecycle_verbosity = "warning")
    on.exit(options(old), add = TRUE)
    file <- file.path(dir, "legacy")
    expect_warning(
      build_plate(
        plate_type = 6L, n_plates = 2L,
        plate_names = c("alpha", "beta"), file = file, file_type = "csv"
      ),
      class = "lifecycle_warning_deprecated"
    )
    expect_true(file.exists(paste0(file, ".csv")))
  })
})

test_that("build_plate rejects invalid plate counts", {
  for (n in list(0, -1, 1.5, TRUE, NA_real_, Inf, numeric(), c(1, 2))) {
    expect_error(build_plate(n_plates = n), class = "tidyplate_invalid_argument")
  }
})

test_that("build_plate rejects invalid plate names", {
  for (ids in list(
    "alpha", c("alpha", "alpha"), c(1, 2),
    c("alpha", NA_character_), c("alpha", ""), c("alpha", "  ")
  )) {
    expect_error(build_plate(n_plates = 2L, plate_names = ids),
      class = "tidyplate_invalid_plate_name"
    )
  }
})

test_that("build_plate rejects invalid file arguments", {
  for (file in list(1, "", NA_character_, character(), c("a.csv", "b.csv"))) {
    expect_error(build_plate(file = file), class = "tidyplate_invalid_argument")
  }
  expect_error(build_plate(file = "file.txt"), class = "tidyplate_unsupported_file")
})

test_that("build_plate supplies the default filename and CSV extension", {
  with_build_plate_dir(function(dir) {
    setwd(dir)
    expect_silent(build_plate(
      plate_type = 6L, n_plates = 2L,
      plate_names = c("alpha", "beta")
    ))
    expect_true(file.exists("template_6-well.csv"))
    expect_silent(build_plate(
      plate_type = 6L, n_plates = 2L,
      plate_names = c("alpha", "beta"), file = "custom"
    ))
    expect_true(file.exists("custom.csv"))
    expect_identical(view_plate_names("custom.csv"), c("alpha", "beta"))
  })
})

test_that("build_plate preserves custom names and uppercase extensions", {
  with_build_plate_dir(function(dir) {
    for (ext in c("CSV", "XLSX")) {
      file <- file.path(dir, paste0("custom.", ext))
      build_plate(12L, 2L, c("A", "AB"), file)
      expect_true(file.exists(file))
      expect_identical(view_plate_names(file), c("A", "AB"))
    }
  })
})

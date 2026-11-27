for (i in c(6L, 12L, 24L, 48L, 96L, 384L, 1536L)) {
  path <- file.path("test_data", i)

  test_that(paste("view_plate_names extracts names from", i, "well plates"), {
    for (ext in c("csv", "xlsx")) {
      file <- file.path(path, paste0("oneFullOnePartEmpty.", ext))
      expect_identical(view_plate_names(file), c("full", "partial"))
    }
  })

  test_that(paste("view_plate_names rejects invalid", i, "well dimensions"), {
    for (stem in c("extraCol", "twoPlatesExtraCol")) {
      for (ext in c("csv", "xlsx")) {
        file <- file.path(path, paste0(stem, ".", ext))
        expect_error(view_plate_names(file), class = "tidyplate_invalid_format")
      }
    }
  })

  test_that(paste("view_plate_names reports empty names and returns them:", i), {
    for (ext in c("csv", "xlsx")) {
      file <- file.path(path, paste0("noName.", ext))
      expect_message(ids <- view_plate_names(file),
        class = "tidyplate_invalid_plate_name_message"
      )
      expect_type(ids, "character")
      expect_true(any(is.na(ids) | ids %in% c("", " ")))
    }
  })

  test_that(paste("view_plate_names reports duplicate names and returns them:", i), {
    for (ext in c("csv", "xlsx")) {
      file <- file.path(path, paste0("sameNames.", ext))
      expect_message(ids <- view_plate_names(file),
        class = "tidyplate_invalid_plate_name_message"
      )
      expect_type(ids, "character")
      expect_true(anyDuplicated(ids[!is.na(ids) & !ids %in% c("", " ")]) > 0L)
    }
  })
}

test_that("view_plate_names rejects invalid file arguments", {
  files <- file.path("test_data", c("allWellIds.csv", "oneFullOnePartEmpty.csv"))
  for (file in list(files, 1L, NA_character_, "", character())) {
    expect_error(view_plate_names(file), class = "tidyplate_invalid_argument")
  }
})

test_that("view_plate_names rejects missing files", {
  for (ext in c("csv", "xlsx")) {
    file <- tempfile(fileext = paste0(".", ext))
    expect_error(view_plate_names(file), class = "tidyplate_file_not_found")
  }
})

test_that("view_plate_names rejects unsupported file types", {
  expect_error(view_plate_names(file.path("test_data", "badFileType.txt")),
    class = "tidyplate_unsupported_file"
  )
})

test_that("view_plate_names rejects empty input files", {
  expect_error(view_plate_names(file.path("test_data", "emptyFile.csv")),
    class = "tidyplate_empty_plate"
  )
})

test_that("view_plate_names rejects files with extra rows", {
  for (ext in c("csv", "xlsx")) {
    file <- file.path("test_data", paste0("extraRow.", ext))
    expect_error(view_plate_names(file), class = "tidyplate_invalid_format")
  }
})

test_that("view_plate_names rejects simultaneous empty and duplicate names", {
  for (ext in c("csv", "xlsx")) {
    file <- file.path("test_data", paste0("noNameDup.", ext))
    expect_error(view_plate_names(file), class = "tidyplate_invalid_plate_name")
  }
})

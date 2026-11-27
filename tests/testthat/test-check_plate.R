for (i in c(6L, 12L, 24L, 48L, 96L, 384L, 1536L)) {
  path <- file.path("test_data", i)

  test_that(paste("check_plate identifies", i, "well plates"), {
    expect_message(check_plate(file.path(path, "allWellIds.csv")),
      paste0("allWellIds.csv: OK; Plate type: ", i, "-well"),
      fixed = TRUE
    )
    for (ext in c("csv", "xlsx")) {
      file <- file.path(path, paste0("oneFullOnePartEmpty.", ext))
      expect_message(check_plate(file),
        paste0(basename(file), ": OK; Plate type: ", i, "-well"),
        fixed = TRUE
      )
    }
  })

  test_that(paste("check_plate rejects invalid", i, "well dimensions"), {
    for (stem in c("extraCol", "twoPlatesExtraCol")) {
      for (ext in c("csv", "xlsx")) {
        file <- file.path(path, paste0(stem, ".", ext))
        expect_error(check_plate(file, well_id = "wells"),
          class = "tidyplate_invalid_format"
        )
      }
    }
  })

  test_that(paste("check_plate rejects well_id matching a plate name:", i), {
    for (ext in c("csv", "xlsx")) {
      file <- file.path(path, paste0("oneFullOnePartEmpty.", ext))
      expect_error(check_plate(file, well_id = "full"),
        class = "tidyplate_invalid_well_id"
      )
    }
  })

  test_that(paste("check_plate rejects empty or duplicate plate names:", i), {
    for (stem in c("noName", "sameNames")) {
      for (ext in c("csv", "xlsx")) {
        file <- file.path(path, paste0(stem, ".", ext))
        expect_error(check_plate(file, well_id = "wells"),
          class = "tidyplate_invalid_plate_name"
        )
      }
    }
  })

  test_that(paste("check_plate rejects invalid row and column identifiers:", i), {
    for (stem in c(
      "badColRowName", "emptyColRowName", "badRowName",
      "emptyRowName", "badColName", "emptyColName"
    )) {
      for (ext in c("csv", "xlsx")) {
        file <- file.path(path, paste0(stem, ".", ext))
        expect_error(check_plate(file, well_id = "wells"),
          class = "tidyplate_invalid_format"
        )
      }
    }
  })
}

test_that("check_plate rejects invalid file arguments", {
  files <- file.path("test_data", c("allWellIds.csv", "oneFullOnePartEmpty.csv"))
  for (file in list(files, 1L, NA_character_, "", character())) {
    expect_error(check_plate(file), class = "tidyplate_invalid_argument")
  }
})

test_that("check_plate rejects invalid well_id arguments", {
  file <- file.path("test_data", "6", "allWellIds.csv")
  for (id in list(1, 1L, c("xxx", "yyy"), TRUE, "", NA_character_, character())) {
    expect_error(check_plate(file, well_id = id), class = "tidyplate_invalid_well_id")
  }
})

test_that("check_plate rejects missing files", {
  for (ext in c("csv", "xlsx")) {
    file <- tempfile(fileext = paste0(".", ext))
    expect_error(check_plate(file), class = "tidyplate_file_not_found")
  }
})

test_that("check_plate rejects unsupported file types", {
  expect_error(check_plate(file.path("test_data", "badFileType.txt")),
    class = "tidyplate_unsupported_file"
  )
})

test_that("check_plate rejects empty input files", {
  expect_error(check_plate(file.path("test_data", "emptyFile.csv")),
    class = "tidyplate_empty_plate"
  )
})

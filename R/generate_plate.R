#' Generates a microwell plate shaped csv or excel file from tibble or dataframe
#'
#' @description
#' `generate_plate()` transforms a dataframe or tibble into microwell plate
#' data for visual inspection. It performs the reverse of `tidy_plate()`.
#'
#' @param x A dataframe or tibble.
#' @param well_id A character string or an integer indicating the column
#' containing the well ids.
#' @param plate_type A specific integer (6, 12, 24, 48, 96, 384, 1536)
#' indicating the type of microwell plate.
#' @param file A character string with the output file path. Only CSV and XLSX
#' files are supported.
#'
#' @seealso [tidy_plate()], [build_plate()]
#' @details Validation errors identify the offending input row or column when
#' available. Row numbers refer to the input data frame, not the output file.
#'
#' @return A CSV or XLSX file, written to `file`.
#' @export
#' @examples
#' file_path <- system.file("extdata", "tidy_12_well.csv", package = "tidyplate")
#' tbl <- read.csv(file_path)
#' temp_file <- tempfile(fileext = ".csv")
#' generate_plate(tbl, well_id = "well", plate_type = 12, file = temp_file)
generate_plate <- function(x, well_id, plate_type, file) {
  # Format input diagnostics only on failure.
  describe <- function(z) {
    if (is.null(z)) {
      return("NULL")
    }
    if (length(z) == 1L && is.atomic(z) && !is.object(z)) {
      if (is.na(z)) {
        return("<missing>")
      }
      return(encodeString(as.character(z), quote = '"'))
    }
    paste0(paste(class(z), collapse = "/"), " (length ", length(z), ")")
  }

  # Validate input.
  if (!is.data.frame(x)) {
    abort_tidyplate(
      c("`x` must be a tibble or data frame.",
        "x" = paste0("Received: ", describe(x), ".")
      ),
      class = "tidyplate_invalid_argument"
    )
  }
  if (length(well_id) != 1L ||
    !(is.character(well_id) || is.numeric(well_id)) || is.na(well_id)) {
    abort_tidyplate(
      c("`well_id` must identify a single column.",
        "x" = paste0("Received: ", describe(well_id), "."),
        "i" = "Supply a column name or a whole-number column index."
      ),
      class = c("tidyplate_error_invalid_well_id", "tidyplate_invalid_well_id")
    )
  }
  well_idx <- if (is.character(well_id)) {
    match(well_id, names(x))
  } else if (is.numeric(well_id) && is.finite(well_id) &&
    well_id == floor(well_id) && well_id >= 1 && well_id <= ncol(x)) {
    as.integer(well_id)
  } else {
    NA_integer_
  }
  if (is.na(well_idx) || well_idx < 1L || well_idx > ncol(x)) {
    abort_tidyplate(
      c("`well_id` must refer to an existing column.",
        "x" = paste0("Requested: ", describe(well_id), "."),
        "i" = paste0("Input has ", ncol(x), " columns: ", paste(names(x), collapse = ", "), ".")
      ),
      class = c("tidyplate_error_invalid_well_id", "tidyplate_invalid_well_id")
    )
  }

  # Determine plate geometry.
  plate_types <- c(6L, 12L, 24L, 48L, 96L, 384L, 1536L)
  plate_rows <- c(2L, 3L, 4L, 6L, 8L, 16L, 32L)
  plate_cols <- c(3L, 4L, 6L, 8L, 12L, 24L, 48L)
  if (length(plate_type) != 1L || !plate_type %in% plate_types) {
    abort_tidyplate(
      c("Unsupported plate dimensions.",
        "x" = paste0("Received plate_type: ", describe(plate_type), "."),
        "i" = "Expected one of: 6, 12, 24, 48, 96, 384 or 1536."
      ),
      class = c("tidyplate_error_invalid_geometry", "tidyplate_invalid_format")
    )
  }
  idx <- match(plate_type, plate_types)
  nr <- plate_rows[idx]
  nc <- plate_cols[idx]

  # Validate output file.
  if (!is.character(file) || length(file) != 1L ||
    is.na(file) || !nzchar(file)) {
    abort_tidyplate(
      c("`file` must be a single file path.",
        "x" = paste0("Received: ", describe(file), ".")
      ),
      class = c("tidyplate_error_invalid_file", "tidyplate_invalid_argument")
    )
  }
  ext <- tolower(tools::file_ext(file))
  if (!ext %in% c("csv", "xlsx")) {
    abort_tidyplate(
      c("Only CSV and XLSX files are supported.",
        "i" = paste0("Output file: ", file),
        "x" = paste0("Extension: ", describe(ext), ".")
      ),
      class = c("tidyplate_error_file_format", "tidyplate_unsupported_file")
    )
  }

  # Generate valid well identifiers and locate the input wells.
  row_labels <- c(LETTERS, paste0("A", LETTERS[1:6]))[seq_len(nr)]
  valid_wells <- paste0(
    rep(row_labels, times = nc),
    rep(sprintf("%02d", seq_len(nc)), each = nr)
  )
  well_pos <- match(as.character(x[[well_idx]]), valid_wells)
  if (anyNA(well_pos)) {
    i <- which(is.na(well_pos))[1L]
    abort_tidyplate(
      c("Invalid well identifiers for the selected plate type.",
        "i" = paste0("Output file: ", file, "; Plate type: ", plate_type, "-well"),
        "x" = paste0(
          "Input row ", i, ", column ", well_idx, " (",
          describe(names(x)[well_idx]), "): found ",
          describe(as.character(x[[well_idx]])[i]), "."
        ),
        "i" = paste0(
          "Expected a well in the range A01 to ", valid_wells[length(valid_wells)],
          " with a two-digit column number."
        )
      ),
      class = c("tidyplate_error_invalid_well_id", "tidyplate_invalid_well_id")
    )
  }
  if (anyDuplicated(well_pos)) {
    i <- anyDuplicated(well_pos)
    previous <- match(well_pos[i], well_pos)
    abort_tidyplate(
      c("Duplicated well identifiers.",
        "i" = paste0("Output file: ", file),
        "x" = paste0(
          "Input row ", i, ", column ", well_idx, " (",
          describe(names(x)[well_idx]), "): well ",
          describe(valid_wells[well_pos[i]]), " is duplicated."
        ),
        "i" = paste0("First occurrence: input row ", previous, ".")
      ),
      class = c("tidyplate_error_invalid_well_id", "tidyplate_invalid_well_id")
    )
  }

  # Identify measurement columns.
  measurement_cols <- seq_len(ncol(x))[-well_idx]
  plate_ids <- names(x)[measurement_cols]
  np <- length(measurement_cols)
  if (np == 0L) {
    abort_tidyplate(
      c("No measurement columns found.",
        "i" = paste0("Output file: ", file),
        "x" = "Supply at least one measurement column in addition to the well column."
      ),
      class = c("tidyplate_error_empty_plates", "tidyplate_empty_plate")
    )
  }
  if (anyNA(plate_ids) || any(!nzchar(trimws(plate_ids))) ||
    anyDuplicated(c(names(x)[well_idx], plate_ids))) {
    all_ids <- c(names(x)[well_idx], plate_ids)
    bad <- which(is.na(plate_ids) | !nzchar(trimws(plate_ids)) |
      duplicated(all_ids)[-1L])
    i <- bad[1L]
    previous <- match(plate_ids[i], all_ids)
    previous_col <- c(well_idx, measurement_cols)[previous]
    extra <- if (!is.na(plate_ids[i]) && nzchar(trimws(plate_ids[i])) &&
      previous < i + 1L) {
      c("i" = paste0("Name first used in input column ", previous_col, "."))
    } else {
      NULL
    }
    abort_tidyplate(
      c("Plate names must be non-empty and unique.",
        "i" = paste0("Output file: ", file),
        "x" = paste0(
          "Input column ", measurement_cols[i], " (plate ", i,
          "): found ", describe(plate_ids[i]), "."
        ), extra
      ),
      class = c("tidyplate_error_plate_names", "tidyplate_invalid_plate_name")
    )
  }

  # Allocate once, and populate the complete plate layout.
  stride <- nr + 2L
  total_rows <- np * stride - 1L
  out <- matrix(NA_character_, nrow = total_rows, ncol = nc + 1L)
  headers <- 1L + (seq_len(np) - 1L) * stride
  out[headers, 1L] <- plate_ids
  out[headers, -1L] <- rep(as.character(seq_len(nc)), each = np)
  row_positions <- rep(headers, each = nr) + rep(seq_len(nr), times = np)
  out[row_positions, 1L] <- rep(row_labels, times = np)
  offsets <- (well_pos - 1L) %% nr + 1L +
    ((well_pos - 1L) %/% nr + 1L) * as.double(total_rows)
  for (i in seq_len(np)) {
    out[headers[i] + offsets] <- as.character(x[[measurement_cols[i]]])
  }

  # Export.
  if (ext == "csv") {
    utils::write.table(out,
      file = file, sep = ",", col.names = FALSE,
      row.names = FALSE, na = ""
    )
  } else {
    openxlsx::write.xlsx(as.data.frame(out),
      file = file, colNames = FALSE,
      rowNames = FALSE
    )
  }
}

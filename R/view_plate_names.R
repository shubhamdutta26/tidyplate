#' Returns the name of each plate in the file
#'
#' @description
#' `view_plate_names()` returns the names of all plates in the input file as a
#' character vector. If names are empty or duplicated, it emits an informational
#' message and returns the names. If both issues occur, it throws an error.
#'
#' @param file This is the path to an XLS, XLSX or CSV file containing data for the
#' following types of plates: 6, 12, 24, 48, 96, 384, and 1536.
#' @param sheet If file type is xlsx this is the sheet name (character) or
#' number (integer).
#'
#' @details Name diagnostics identify the plate and imported cell address. Empty
#' or duplicate names alone are informational; both together are an error.
#'
#' @return A character vector
#' @export
#'
#' @examples
#' file_path <- system.file("extdata", "example_12_well.xlsx", package = "tidyplate")
#'
#' data_12 <- view_plate_names(file = file_path)
#'
#' data_12
view_plate_names <- function(file, sheet = 1) {
  # 1. Read input ------------------------------------------------------------
  if (!is.character(file) || length(file) != 1L ||
    is.na(file) || !nzchar(file)) {
    abort_tidyplate(
      "`file` must be a single non-empty path.",
      class = c("tidyplate_error_invalid_file", "tidyplate_invalid_argument")
    )
  }
  if (!file.exists(file)) {
    abort_tidyplate(
      c("File does not exist!", "i" = paste0("File: ", file)),
      class = c("tidyplate_error_file_not_found", "tidyplate_file_not_found")
    )
  }

  ext <- tolower(tools::file_ext(file))
  # Format diagnostic details only when a validation error occurs.
  input_location <- function() {
    label <- paste0("File: ", file)
    if (ext %in% c("xls", "xlsx")) {
      label <- paste0(label, "; Sheet: ", sheet)
    }
    label
  }

  if (ext %in% c("csv", "xls", "xlsx") &&
    isTRUE(file.info(file)$size == 0)) {
    abort_tidyplate(
      c("Input is empty.", "i" = input_location()),
      class = c("tidyplate_error_empty_input", "tidyplate_empty_plate")
    )
  }
  raw <- switch(ext,
    csv = suppressWarnings(data.table::fread(
      file = file, sep = ",", header = FALSE, na.strings = "",
      data.table = FALSE
    )),
    xlsx = readxl::read_xlsx(
      file,
      sheet = sheet, col_names = FALSE, .name_repair = "minimal"
    ),
    xls = readxl::read_xls(
      file,
      sheet = sheet, col_names = FALSE, .name_repair = "minimal"
    ),
    abort_tidyplate(
      c("Unsupported file format. Use CSV, XLS or XLSX.",
        "i" = input_location()
      ),
      class = c("tidyplate_error_file_format", "tidyplate_unsupported_file")
    )
  )
  if (!nrow(raw) || !ncol(raw)) {
    abort_tidyplate(
      c("Input is empty.", "i" = input_location()),
      class = c("tidyplate_error_empty_input", "tidyplate_empty_plate")
    )
  }

  # 2. Infer plate geometry --------------------------------------------------
  total_rows <- nrow(raw)
  nc <- ncol(raw) - 1L
  nr <- switch(as.character(nc),
    `3` = 2L,
    `4` = 3L,
    `6` = 4L,
    `8` = 6L,
    `12` = 8L,
    `24` = 16L,
    `48` = 32L,
    NULL
  )
  if (is.null(nr)) {
    abort_tidyplate(
      c("Unsupported plate dimensions. Use build_plate() for a template.",
        "i" = input_location(),
        "x" = paste0("Found ", ncol(raw), " columns (including the row-label column)."),
        "i" = "Expected one of: 4, 5, 7, 9, 13, 25 or 49 total columns."
      ),
      class = c("tidyplate_error_invalid_geometry", "tidyplate_invalid_format")
    )
  }
  stride <- nr + 2L
  n <- (as.double(total_rows) + 1) %/% stride
  if (n < 1L || n * stride - 1L != total_rows) {
    abort_tidyplate(
      c("Invalid plate layout or separator rows.",
        "i" = input_location(),
        "x" = paste0("Found ", total_rows, " rows for a ", nr * nc, "-well layout."),
        "i" = paste0(
          "Expected ", nr + 1L, " rows for one plate, plus ",
          stride, " rows for each additional plate (including a separator)."
        )
      ),
      class = c("tidyplate_error_invalid_geometry", "tidyplate_invalid_format")
    )
  }

  headers <- 1L + (seq_len(n) - 1L) * stride
  gaps <- headers[-n] + nr + 1L
  ids <- as.character(raw[[1L]][headers])

  show_value <- function(x) {
    if (is.na(x)) "<missing>" else encodeString(as.character(x), quote = '"')
  }

  # Name inspection validates separators, not row/column labels or measurements.
  if (length(gaps)) {
    for (j in seq_len(ncol(raw))) {
      col <- raw[[j]]
      if (any(!is.na(col[gaps]))) {
        i <- which(!is.na(col[gaps]))[1L]
        address <- paste0(c(LETTERS, paste0("A", LETTERS))[j], gaps[i])
        abort_tidyplate(c(
          "Separator rows must be empty.",
          "i" = input_location(),
          "i" = paste0("Separator between plates ", i, " and ", i + 1L, "."),
          "x" = paste0(
            "Cell ", address, " (imported row ", gaps[i],
            ", column ", j, "): expected an empty separator cell; found ",
            show_value(col[gaps[i]]), "."
          )
        ), class = c("tidyplate_error_separator", "tidyplate_invalid_format"))
      }
    }
  }

  empty <- is.na(ids) | ids %in% c("", " ")
  duplicates <- !empty & (duplicated(ids) | duplicated(ids, fromLast = TRUE))
  empty_pos <- which(empty)
  dup_pos <- which(duplicates)
  full_name <- basename(file)

  # Construct cell-level details only when a name issue is detected.
  name_details <- function(pos) {
    vapply(pos, function(i) {
      paste0(
        "Plate ", i, ", cell A", headers[i], " (imported row ",
        headers[i], ", column 1): found ", show_value(ids[i]), "."
      )
    }, character(1L), USE.NAMES = FALSE)
  }
  if (length(empty_pos) && length(dup_pos)) {
    abort_tidyplate(c(
      paste0("Empty (blank or NA) & duplicate plate names found in ", full_name, ":"),
      "i" = input_location(),
      "i" = paste0("Empty position(s): ", paste(empty_pos, collapse = ", ")),
      "i" = paste0("Duplicated name(s): ", paste(unique(ids[dup_pos]), collapse = ", ")),
      "i" = paste0("Duplicated position(s): ", paste(dup_pos, collapse = ", ")),
      structure(name_details(c(empty_pos, dup_pos)), names = rep("x", length(empty_pos) + length(dup_pos))),
      "x" = "No empty or duplicate plate names are allowed."
    ), class = c("tidyplate_error_plate_names", "tidyplate_invalid_plate_name"))
  }
  if (length(empty_pos)) {
    rlang::inform(c(
      paste0("Empty (blank or NA) plate name(s) found in ", full_name, ":"),
      "i" = input_location(),
      "i" = paste0("Position(s): ", paste(empty_pos, collapse = ", ")),
      structure(name_details(empty_pos), names = rep("x", length(empty_pos))),
      "x" = "Empty plate name(s) are not allowed."
    ), class = "tidyplate_invalid_plate_name_message")
  }
  if (length(dup_pos)) {
    rlang::inform(c(
      paste0("Duplicated plate name(s) found in ", full_name, ":"),
      "i" = input_location(),
      "i" = paste0("Duplicated name(s): ", paste(unique(ids[dup_pos]), collapse = ", ")),
      "i" = paste0("Position(s): ", paste(dup_pos, collapse = ", ")),
      structure(name_details(dup_pos), names = rep("x", length(dup_pos))),
      "x" = "No duplicate name(s) are allowed."
    ), class = "tidyplate_invalid_plate_name_message")
  }
  ids
}

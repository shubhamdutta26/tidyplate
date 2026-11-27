#' Build a csv or xlsx template for each plate type
#'
#' @description
#' `build_plate()` helps the user build an empty csv or xlsx file that can be
#' used as a template for storing plate data. Ensure that plate names are unique.
#' Once populated it can be used as an input for `tidy_plate()` function.
#'
#' @param plate_type A specific integer (6, 12, 24, 48, 96, 384, or 1536)
#' indicating the type of microwell plate.
#' @param n_plates A positive integer indicating the number of plates.
#' @param plate_names A character vector of unique values that will be assigned
#' to each plate. Its length should be equal to the value of `n_plates`.
#' @param file A character string naming the file.
#' @param file_type `r lifecycle::badge("deprecated")` A character string of the
#' output file type. It can either be a csv or xlsx file. The default is csv.
#'
#' @seealso [tidy_plate()], [generate_plate()]
#'
#' @details Validation errors identify invalid arguments and, where applicable,
#' the plate-name position and planned output cell address.
#'
#' @return A csv or xlsx template file.
#' @export
#' @importFrom utils write.table
#'
#' @examples
#' temp_file <- tempfile(fileext = ".csv")
#'
#' build_plate(plate_type = 6, n_plates = 2, file = temp_file)
build_plate <- function(plate_type = 6,
                        n_plates = 1,
                        plate_names = NULL,
                        file = NULL,
                        file_type = NULL) {
  # Preserve the deprecated argument for backward compatibility.
  if (!is.null(file_type)) {
    lifecycle::deprecate_soft(
      "2.1.0", "build_plate(file_type)",
      "build_plate(file)"
    )
  }

  # Format argument diagnostics only on failure.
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

  # Validate geometry and count.
  types <- c(6L, 12L, 24L, 48L, 96L, 384L, 1536L)
  if (length(plate_type) != 1L || !plate_type %in% types) {
    abort_tidyplate(
      c("Unsupported plate dimensions.",
        "x" = paste0("Received plate_type: ", describe(plate_type), "."),
        "i" = "Expected one of: 6, 12, 24, 48, 96, 384 or 1536."
      ),
      class = c("tidyplate_error_invalid_geometry", "tidyplate_invalid_format")
    )
  }
  idx <- match(plate_type, types)
  nr <- c(2L, 3L, 4L, 6L, 8L, 16L, 32L)[idx]
  nc <- c(3L, 4L, 6L, 8L, 12L, 24L, 48L)[idx]

  if (!is.numeric(n_plates) || length(n_plates) != 1L ||
    !is.finite(n_plates) || n_plates < 1 || n_plates != floor(n_plates)) {
    abort_tidyplate(
      c("`n_plates` must be a positive integer.",
        "x" = paste0("Received: ", describe(n_plates), ".")
      ),
      class = "tidyplate_invalid_argument"
    )
  }
  stride <- nr + 2L
  total_rows <- as.double(n_plates) * stride - 1
  if (total_rows > .Machine$integer.max) {
    abort_tidyplate(
      c("The requested template has too many rows.",
        "x" = paste0("Requested ", n_plates, " plates requiring ", total_rows, " rows."),
        "i" = paste0("Maximum rows: ", .Machine$integer.max, ".")
      ),
      class = "tidyplate_invalid_argument"
    )
  }
  n_plates <- as.integer(n_plates)
  total_rows <- as.integer(total_rows)

  # Resolve output path, honoring the legacy fallback extension.
  if (!is.null(file) && (!is.character(file) || length(file) != 1L ||
    is.na(file) || !nzchar(file))) {
    abort_tidyplate(
      c("`file` must be a single non-empty path.",
        "x" = paste0("Received: ", describe(file), ".")
      ),
      class = c("tidyplate_error_invalid_file", "tidyplate_invalid_argument")
    )
  }
  ext <- if (is.null(file)) "" else tolower(tools::file_ext(file))
  if (!nzchar(ext)) {
    fallback <- if (is.null(file_type)) "csv" else file_type
    if (!is.character(fallback) || length(fallback) != 1L ||
      is.na(fallback) || !tolower(fallback) %in% c("csv", "xlsx")) {
      abort_tidyplate(
        c("Unsupported file type. Only CSV and XLSX are supported.",
          "x" = paste0("Received file_type: ", describe(fallback), ".")
        ),
        class = c("tidyplate_error_file_format", "tidyplate_unsupported_file")
      )
    }
    ext <- tolower(fallback)
    if (is.null(file)) file <- paste0("template_", plate_type, "-well")
    file <- paste0(file, ".", ext)
  }
  if (!ext %in% c("csv", "xlsx")) {
    abort_tidyplate(
      c("Unsupported file type. Only CSV and XLSX are supported.",
        "i" = paste0("Output file: ", file),
        "x" = paste0("Extension: ", describe(ext), ".")
      ),
      class = c("tidyplate_error_file_format", "tidyplate_unsupported_file")
    )
  }
  if (ext == "xlsx" && total_rows > 1048576L) {
    abort_tidyplate(
      c("The template exceeds the XLSX worksheet row limit.",
        "i" = paste0("Output file: ", file),
        "x" = paste0("Requested ", total_rows, " rows; maximum is 1048576."),
        "i" = paste0("Maximum plates of this type: ", (1048576 + 1) %/% stride, ".")
      ),
      class = "tidyplate_invalid_argument"
    )
  }

  # Validate or generate plate names.
  if (is.null(plate_names)) {
    plate_names <- paste0("plate_", seq_len(n_plates))
  } else if (!is.character(plate_names) || length(plate_names) != n_plates ||
    anyNA(plate_names) || any(!nzchar(trimws(plate_names))) ||
    anyDuplicated(plate_names)) {
    details <- if (!is.character(plate_names)) {
      c("x" = paste0("Expected a character vector; received ", describe(plate_names), "."))
    } else if (length(plate_names) != n_plates) {
      c("x" = paste0("Expected ", n_plates, " names; received ", length(plate_names), "."))
    } else {
      i <- which(is.na(plate_names) | !nzchar(trimws(plate_names)) |
        duplicated(plate_names))[1L]
      previous <- match(plate_names[i], plate_names)
      extra <- if (!is.na(plate_names[i]) && nzchar(trimws(plate_names[i])) && previous < i) {
        c("i" = paste0(
          "Name first used at position ", previous,
          " (output cell A", 1 + (previous - 1) * stride, ")."
        ))
      } else {
        NULL
      }
      c("x" = paste0(
        "plate_names[", i, "] (output cell A", 1 + (i - 1) * stride,
        "): found ", describe(plate_names[i]), "."
      ), extra)
    }
    abort_tidyplate(
      c("`plate_names` must contain one non-empty, unique name per plate.",
        "i" = paste0("Output file: ", file), details
      ),
      class = c("tidyplate_error_plate_names", "tidyplate_invalid_plate_name")
    )
  }

  # Build the complete template in column-major order, without plate loops.
  headers <- 1L + (seq_len(n_plates) - 1L) * stride
  data_rows <- rep(headers, each = nr) + rep.int(seq_len(nr), n_plates)
  row_labels <- c(LETTERS, paste0("A", LETTERS[1:6]))[seq_len(nr)]

  first <- rep(NA_character_, total_rows)
  first[headers] <- plate_names
  first[data_rows] <- rep.int(row_labels, n_plates)

  # Keep numeric column headers numeric in CSV/XLSX, as in the original.
  body <- matrix(NA_integer_, nrow = total_rows, ncol = nc)
  body[headers, ] <- rep(seq_len(nc), each = n_plates)
  out <- data.frame(first, body, stringsAsFactors = FALSE)

  if (ext == "csv") {
    utils::write.table(out,
      file = file, sep = ",", row.names = FALSE,
      col.names = FALSE, na = ""
    )
  } else {
    openxlsx::write.xlsx(out, file = file, colNames = FALSE, rowNames = FALSE)
  }
}

#' Reads and transforms microwell plate to a tibble
#'
#' @description
#' `tidy_plate()` reads a microwell plate shaped csv or excel file and returns
#' a tibble for downstream data analysis. In order to create an template file
#' use the `build_plate()` function.
#'
#' @param file A character string containing the path to a csv or excel file.
#' The format is described below.
#' @param well_id A character string that will be the name for the well id
#' column.
#' @param sheet A character or integer indicating the excel sheet to be
#' read.
#'
#' @seealso [build_plate()], [generate_plate()]
#'
#' @details Validation errors identify the first detected problem, with the
#' input file, plate and cell coordinates when available. Coordinates refer to
#' the imported table (A1 is its top-left cell).
#'
#' @return A tibble.
#' @export
#' @examples
#' file_path <- system.file("extdata", "example_12_well.xlsx",
#'   package = "tidyplate"
#' )
#'
#' data_12 <- tidy_plate(file = file_path)
#'
#' head(data_12)
tidy_plate <- function(file, well_id = "well", sheet = 1) {
  # 1. Read input ------------------------------------------------------------
  if (!is.character(file) || length(file) != 1L ||
    is.na(file) || !nzchar(file)) {
    abort_tidyplate(
      "`file` must be a single file path.",
      class = c("tidyplate_error_invalid_file", "tidyplate_invalid_argument")
    )
  }
  if (!is.character(well_id) || length(well_id) != 1L ||
    is.na(well_id) || !nzchar(well_id)) {
    abort_tidyplate(
      "`well_id` must be a single non-empty string.",
      class = c("tidyplate_error_invalid_well_id", "tidyplate_invalid_well_id")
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
  n <- (total_rows + 1L) %/% stride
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
  row_labels <- c(LETTERS, paste0("A", LETTERS[1:6]))[seq_len(nr)]
  data_rows <- rep(headers, each = nr) + rep.int(seq_len(nr), n)

  # 3. Validate directly, without slicing individual plates -----------------
  first <- as.character(raw[[1L]])
  ids <- first[headers]
  # Local diagnostic helpers. Cell addresses are relative to the imported
  # table, not necessarily the physical worksheet if the reader trims margins.
  show_value <- function(x) {
    if (is.na(x)) "<missing>" else encodeString(as.character(x), quote = '"')
  }

  cell_error <- function(message, class, row, column, plate,
                         expected, found, extra = NULL) {
    letters <- c(LETTERS, paste0("A", LETTERS))
    address <- paste0(letters[column], row)
    details <- c(
      message,
      "i" = input_location(),
      "i" = paste0("Plate ", plate, " (", show_value(ids[plate]), ")"),
      "x" = paste0(
        "Cell ", address, " (imported row ", row,
        ", column ", column, "): expected ", expected,
        "; found ", show_value(found), "."
      ),
      extra
    )
    abort_tidyplate(details, class = class)
  }

  if (anyNA(ids) || any(ids %in% c("", " ")) || anyDuplicated(ids)) {
    missing_ids <- which(is.na(ids) | ids %in% c("", " "))
    duplicate_ids <- which(duplicated(ids))
    i <- min(c(missing_ids, duplicate_ids))
    extra <- if (i %in% missing_ids) {
      NULL
    } else {
      previous <- match(ids[i], ids)
      c("i" = paste0(
        "Name first used in cell A", headers[previous],
        " (plate ", previous, ")."
      ))
    }
    cell_error(
      "Plate names cannot be empty or duplicated.",
      c("tidyplate_error_plate_names", "tidyplate_invalid_plate_name"),
      headers[i], 1L, i, "a non-empty, unique plate name", ids[i], extra
    )
  }
  if (well_id %in% ids) {
    i <- match(well_id, ids)
    cell_error(
      "`well_id` cannot match a plate name.",
      c("tidyplate_error_invalid_well_id", "tidyplate_invalid_well_id"),
      headers[i], 1L, i, "a plate name different from `well_id`", ids[i]
    )
  }
  expected_rows <- rep.int(row_labels, n)
  if (!identical(first[data_rows], expected_rows)) {
    actual_rows <- first[data_rows]
    k <- which(is.na(actual_rows) | actual_rows != expected_rows)[1L]
    i <- (k - 1L) %/% nr + 1L
    cell_error(
      "Invalid plate row identifiers.",
      c("tidyplate_error_row_ids", "tidyplate_invalid_format"),
      data_rows[k], 1L, i, show_value(expected_rows[k]), actual_rows[k]
    )
  }
  if (any(!is.na(first[gaps]))) {
    i <- which(!is.na(first[gaps]))[1L]
    cell_error(
      "Separator rows must be empty.",
      c("tidyplate_error_separator", "tidyplate_invalid_format"),
      gaps[i], 1L, i, "an empty separator cell", first[gaps[i]],
      c("i" = paste0("Separator between plates ", i, " and ", i + 1L, "."))
    )
  }

  columns <- unname(as.list(raw)[-1L])
  for (j in seq_len(nc)) {
    col <- columns[[j]]
    if (!isTRUE(all(as.character(col[headers]) == as.character(j)))) {
      actual <- as.character(col[headers])
      i <- which(is.na(actual) | actual != as.character(j))[1L]
      cell_error(
        "Invalid plate column identifiers.",
        c("tidyplate_error_column_ids", "tidyplate_invalid_format"),
        headers[i], j + 1L, i, show_value(j), actual[i]
      )
    }
    if (any(!is.na(col[gaps]))) {
      i <- which(!is.na(col[gaps]))[1L]
      cell_error(
        "Separator rows must be empty.",
        c("tidyplate_error_separator", "tidyplate_invalid_format"),
        gaps[i], j + 1L, i, "an empty separator cell", col[gaps[i]],
        c("i" = paste0("Separator between plates ", i, " and ", i + 1L, "."))
      )
    }
  }

  # 4. Generate well IDs and gather indices once -----------------------------
  wells <- paste0(
    rep(row_labels, each = nc),
    rep.int(sprintf("%02d", seq_len(nc)), nr)
  )
  idx <- order(wells) # Preserve original locale-dependent ordering.
  wells <- wells[idx]
  r <- rep(seq_len(nr), each = nc)[idx]
  col_offset <- rep.int(seq_len(nc) - 1L, nr)[idx]
  offsets <- r + col_offset * as.double(total_rows)

  # Fast path: unclassed homogeneous character or numeric/logical columns.
  simple <- all(vapply(columns, function(x) {
    !is.object(x) && typeof(x) %in% c("logical", "integer", "double", "character")
  }, logical(1L)))
  chars <- vapply(columns, is.character, logical(1L))
  fast <- simple && (all(chars) || !any(chars))
  if (fast) {
    flat <- unlist(columns, use.names = FALSE)
  } else {
    # Preserve the original per-plate matrix coercion for classed/mixed columns.
    local_offsets <- r + col_offset * nr
  }

  values <- vector("list", n)
  keep <- rep(FALSE, nr * nc)
  for (i in seq_len(n)) {
    if (fast) {
      x <- flat[headers[i] + offsets]
    } else {
      rows <- headers[i] + seq_len(nr)
      block <- as.data.frame(lapply(columns, `[`, rows), optional = TRUE)
      x <- as.matrix(block)[local_offsets]
    }
    if (is.character(x)) {
      blanks <- which(x == "")
      if (length(blanks)) x[blanks] <- NA_character_
    }
    keep <- keep | !is.na(x)
    values[[i]] <- x
  }
  if (!any(keep)) {
    abort_tidyplate(
      c("Plate(s) are empty.",
        "i" = input_location(),
        "x" = paste0(
          "No measurements found in any of the ", n,
          " plate(s) (", nr * nc, " wells per plate)."
        )
      ),
      class = c("tidyplate_error_empty_plates", "tidyplate_empty_plate")
    )
  }

  # 5. Convert types and construct a tibble only once ------------------------
  all_present <- all(keep)
  for (i in seq_len(n)) {
    x <- values[[i]]
    if (!all_present) x <- x[keep]
    values[[i]] <- utils::type.convert(x, as.is = TRUE)
  }
  if (!all_present) wells <- wells[keep]
  out <- c(list(wells), values)
  names(out) <- c(well_id, ids)
  result <- tibble::as_tibble(out)
  rlang::inform(paste0("Plate type: ", nr * nc, "-well"))
  result
}

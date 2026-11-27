# Build a csv or xlsx template for each plate type

`build_plate()` helps the user build an empty csv or xlsx file that can
be used as a template for storing plate data. Ensure that plate names
are unique. Once populated it can be used as an input for
[`tidy_plate()`](https://shubhamdutta26.github.io/tidyplate/reference/tidy_plate.md)
function.

## Usage

``` r
build_plate(
  plate_type = 6,
  n_plates = 1,
  plate_names = NULL,
  file = NULL,
  file_type = NULL
)
```

## Arguments

- plate_type:

  A specific integer (6, 12, 24, 48, 96, 384, or 1536) indicating the
  type of microwell plate.

- n_plates:

  A positive integer indicating the number of plates.

- plate_names:

  A character vector of unique values that will be assigned to each
  plate. Its length should be equal to the value of `n_plates`.

- file:

  A character string naming the file.

- file_type:

  **\[deprecated\]** A character string of the output file type. It can
  either be a csv or xlsx file. The default is csv.

## Value

A csv or xlsx template file.

## Details

Validation errors identify invalid arguments and, where applicable, the
plate-name position and planned output cell address.

## See also

[`tidy_plate()`](https://shubhamdutta26.github.io/tidyplate/reference/tidy_plate.md),
[`generate_plate()`](https://shubhamdutta26.github.io/tidyplate/reference/generate_plate.md)

## Examples

``` r
temp_file <- tempfile(fileext = ".csv")

build_plate(plate_type = 6, n_plates = 2, file = temp_file)
```

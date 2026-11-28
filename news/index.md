# Changelog

## tidyplate (development version)

## tidyplate 3.0.0

CRAN release: 2026-11-27

### Major changes

- Rewrote the core package functions to improve computational
  efficiency, maintainability, and reliability.
- Refactored the internal package architecture to reduce code
  duplication and improve consistency across functions.
- Introduced a centralized error-handling system.
- Improved input validation and microplate geometry validation.
- Enhanced error diagnostics to provide more informative and actionable
  messages, including the location and nature of invalid input where
  applicable.
- Standardized error and warning handling across the package.

### Performance improvements

- Optimized internal microplate data processing workflows.
- Improved the benchmarking framework for performance comparisons with
  `plater::read_plate()`.
- Introduced output equivalence validation in the benchmarking workflow.
- Moved the benchmarking script to a dedicated `benchmarks/` directory
  for reproducibility and to minimize package build and check times.

### Testing and reliability

- Revised and expanded unit tests for core package functions.
- Added dedicated tests for the centralized error-handling system.
- Improved test coverage for invalid inputs, edge cases, and supported
  microplate formats.

### Documentation

- Updated function documentation to reflect the revised implementation.
- Updated the performance comparison vignette with benchmarking
  methodology, reproducibility instructions, and limitations.
- Improved documentation accessibility by adding alternative text to
  figures.
- Updated the pkgdown website.

## tidyplate 2.2.0

CRAN release: 2024-12-06

### Bug fixes

- Fixed a type mismatch when comparing column identifiers during plate
  validation.

### Documentation

- Added a vignette comparing the performance of
  [`tidy_plate()`](https://shubhamdutta26.github.io/tidyplate/reference/tidy_plate.md)
  with `plater::read_plate()`.
- Added the benchmarking script to the `inst/` directory.

## tidyplate 2.1.0

CRAN release: 2024-11-18

### New features

- Added
  [`generate_plate()`](https://shubhamdutta26.github.io/tidyplate/reference/generate_plate.md)
  to export tidy data into plate-shaped CSV or Excel files.

### Major changes

- Soft-deprecated the `file_type` argument in
  [`build_plate()`](https://shubhamdutta26.github.io/tidyplate/reference/build_plate.md)
  in favor of the `file` argument.
- Updated
  [`view_plate_names()`](https://shubhamdutta26.github.io/tidyplate/reference/view_plate_names.md)
  to return plate names even when invalid names are detected,
  accompanied by a warning.

### Minor improvements

- Improved error and warning messages.
- Improved README and vignette documentation.
- Added descriptions to function documentation.
- Expanded unit test coverage.

## tidyplate 2.0.1

CRAN release: 2024-10-08

### Bug fixes

- Exported
  [`build_plate()`](https://shubhamdutta26.github.io/tidyplate/reference/build_plate.md)
  in the package `NAMESPACE`.

## tidyplate 2.0.0

CRAN release: 2024-10-04

### New features

- Added
  [`build_plate()`](https://shubhamdutta26.github.io/tidyplate/reference/build_plate.md)
  to generate microplate templates.

### Major changes

- Rewrote all existing functions to improve computational performance
  and efficiency.

### Documentation

- Added more examples to the vignettes and README.
- Improved roxygen2 documentation.

## tidyplate 1.1.0

CRAN release: 2024-02-04

### Minor improvements

- Removed unnecessary package warnings.
- Updated well identifiers in the `well_id` column to include leading
  zeros.

### Bug fixes

- Fixed duplicated file extensions in output messages.

## tidyplate 1.0.0

CRAN release: 2024-01-11

### Minor improvements

- Added quotation marks around the package name in `DESCRIPTION`.
- Removed unnecessary package files.

## tidyplate 0.9.0

### Initial release

- Introduced
  [`tidy_plate()`](https://shubhamdutta26.github.io/tidyplate/reference/tidy_plate.md)
  to convert microplate data into tidy tibbles.
- Introduced
  [`check_plate()`](https://shubhamdutta26.github.io/tidyplate/reference/check_plate.md)
  to validate microplate input files.
- Introduced
  [`view_plate_names()`](https://shubhamdutta26.github.io/tidyplate/reference/view_plate_names.md)
  to retrieve individual plate names from input files.

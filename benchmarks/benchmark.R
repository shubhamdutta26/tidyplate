
# ==============================================================================
# tidyplate: Performance benchmarking against plater
# File: benchmarks/benchmark.R
# Run from the tidyplate package root directory.
# ==============================================================================

# Load dependencies ------------------------------------------------------------

library(microbenchmark)
library(ggplot2)
library(dplyr)
library(tidyr)
library(purrr)
library(rlang)

# Load the latest development version of tidyplate
devtools::load_all(".", quiet = TRUE)

# Benchmark configuration ------------------------------------------------------

plate_formats <- c(6, 12, 24, 48, 96, 384, 1536)

package_colors <- c(
  tidyplate = "#E69F00",
  plater = "#56B4E9"
)

package_labels <- c(
  tidyplate = "tidyplate::tidy_plate()",
  plater = "plater::read_plate()"
)

# Validate equivalent outputs --------------------------------------------------

validate_outputs <- function(tidy_output, plater_output, file_path) {

  normalize_output <- function(data) {
    data %>%
      as_tibble() %>%
      mutate(well = as.character(well)) %>%
      arrange(well) %>%
      select(all_of(sort(names(.))))
  }

  tidy_output <- normalize_output(tidy_output)
  plater_output <- normalize_output(plater_output)

  comparison <- all.equal(
    tidy_output,
    plater_output,
    check.attributes = FALSE
  )

  if (!isTRUE(comparison)) {
    abort(c(
      "Benchmark outputs are not equivalent.",
      "i" = paste("File:", file_path),
      "x" = paste(comparison, collapse = "; ")
    ))
  }

  invisible(TRUE)
}

# Benchmark an individual plate format -----------------------------------------

benchmark_plate_format <- function(file_path,
                                   plate_format,
                                   times = 50) {

  if (!file.exists(file_path)) {
    abort(c(
      "Benchmark file not found.",
      "i" = paste("File:", file_path)
    ))
  }

  message("Benchmarking ", plate_format, "-well plate...")

  # Validate tidyplate before benchmarking
  tidy_output <- tryCatch(
    tidyplate::tidy_plate(
      file_path,
      well_id = "well"
    ),
    error = function(e) {
      abort(
        paste("tidyplate failed for:", file_path),
        parent = e
      )
    }
  )

  # Validate plater before benchmarking
  plater_output <- tryCatch(
    plater::read_plate(
      file_path,
      well_ids_column = "well"
    ),
    error = function(e) {
      abort(
        paste("plater failed for:", file_path),
        parent = e
      )
    }
  )

  # Ensure both functions return equivalent data
  validate_outputs(
    tidy_output,
    plater_output,
    file_path
  )

  # Perform benchmarking
  benchmark_results <- microbenchmark(
    tidyplate = tidyplate::tidy_plate(
      file_path,
      well_id = "well"
    ),
    plater = plater::read_plate(
      file_path,
      well_ids_column = "well"
    ),
    times = times,
    control = list(order = "random")
  )

  benchmark_results %>%
    as_tibble() %>%
    mutate(
      plate_format = as.integer(plate_format),
      expr = as.character(expr),
      time_ms = time / 1e6
    )
}

# Benchmark all plate formats --------------------------------------------------

benchmark_all_formats <- function(
    base_path = "inst/extdata",
    times = 50
) {

  if (!dir.exists(base_path)) {
    abort(c(
      "Benchmark directory not found.",
      "i" = paste("Directory:", base_path),
      "i" = "Run the script from the tidyplate package root."
    ))
  }

  if (
    length(times) != 1L ||
    !is.numeric(times) ||
    !is.finite(times) ||
    times < 2 ||
    times != floor(times)
  ) {
    abort("times must be a whole number of at least 2.")
  }

  # Run benchmark for each plate format
  combined_results <- map(
    plate_formats,
    function(format) {

      file_path <- file.path(
        base_path,
        sprintf("example_%s_well.csv", format)
      )

      benchmark_plate_format(
        file_path = file_path,
        plate_format = format,
        times = times
      )
    }
  ) %>%
    bind_rows()

  # Validate recorded execution times
  if (any(
    !is.finite(combined_results$time_ms) |
    combined_results$time_ms <= 0
  )) {
    abort("Invalid or non-positive benchmark execution times.")
  }

  # Calculate summary statistics
  summary_stats <- combined_results %>%
    group_by(plate_format, expr) %>%
    summarise(
      median_time = median(time_ms),
      mean_time = mean(time_ms),
      sd_time = sd(time_ms),
      min_time = min(time_ms),
      max_time = max(time_ms),
      q1_time = quantile(time_ms, 0.25),
      q3_time = quantile(time_ms, 0.75),
      .groups = "drop"
    ) %>%
    arrange(plate_format, expr)

  # Calculate performance ratios
  performance_ratio <- summary_stats %>%
    select(plate_format, expr, median_time) %>%
    pivot_wider(
      names_from = expr,
      values_from = median_time
    ) %>%
    mutate(
      ratio = plater / tidyplate,
      interpretation = case_when(
        near(ratio, 1) ~
          "Equal median execution times",

        ratio > 1 ~ sprintf(
          "tidyplate is %.2fx faster than plater",
          ratio
        ),

        ratio < 1 ~ sprintf(
          "plater is %.2fx faster than tidyplate",
          1 / ratio
        )
      )
    ) %>%
    arrange(plate_format)

  # Common plot theme ----------------------------------------------------------

  benchmark_theme <- theme_bw(base_size = 12) +
    theme(
      legend.position = "top",
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold")
    )

  # Plot 1: Execution time distributions ----------------------------------------

  box_plot <- ggplot(
    combined_results,
    aes(
      x = factor(plate_format, levels = plate_formats),
      y = time_ms,
      fill = expr
    )
  ) +
    geom_boxplot(alpha = 0.7) +
    scale_y_log10() +
    scale_fill_manual(
      values = package_colors,
      breaks = names(package_labels),
      labels = unname(package_labels)
    ) +
    labs(
      title = "Performance comparison",
      x = "Plate format (wells)",
      y = "Execution time (milliseconds, log scale)",
      fill = NULL
    ) +
    benchmark_theme

  # Plot 2: Mean execution time ------------------------------------------------

  bar_plot <- ggplot(
    summary_stats,
    aes(
      x = factor(plate_format, levels = plate_formats),
      y = mean_time,
      fill = expr
    )
  ) +
    geom_col(
      position = position_dodge(width = 0.9),
      alpha = 0.7
    ) +
    geom_errorbar(
      aes(
        ymin = mean_time - sd_time,
        ymax = mean_time + sd_time
      ),
      position = position_dodge(width = 0.9),
      width = 0.25
    ) +
    scale_fill_manual(
      values = package_colors,
      breaks = names(package_labels),
      labels = unname(package_labels)
    ) +
    labs(
      title = "Mean performance comparison",
      subtitle = "Mean execution time +/- standard deviation",
      x = "Plate format (wells)",
      y = "Execution time (milliseconds)",
      fill = NULL
    ) +
    benchmark_theme

  # Plot 3: Performance scaling ------------------------------------------------

  scaling_plot <- ggplot(
    summary_stats,
    aes(
      x = plate_format,
      y = median_time,
      color = expr,
      group = expr
    )
  ) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2.5) +
    scale_x_log10(
      breaks = plate_formats
    ) +
    scale_y_log10() +
    scale_color_manual(
      values = package_colors,
      breaks = names(package_labels),
      labels = unname(package_labels)
    ) +
    labs(
      title = "Performance scaling with plate size",
      x = "Number of wells (log scale)",
      y = "Median execution time (milliseconds, log scale)",
      color = NULL
    ) +
    benchmark_theme

  # Return results -------------------------------------------------------------

  list(
    raw_data = combined_results,
    summary_stats = summary_stats,
    performance_ratio = performance_ratio,
    box_plot = box_plot,
    bar_plot = bar_plot,
    scaling_plot = scaling_plot
  )
}

# Save benchmark results -------------------------------------------------------

save_benchmark_results <- function(results, times) {

  tidyplate_version <- read.dcf(
    "DESCRIPTION",
    fields = "Version"
  )[1, 1]

  run_id <- paste0(
    "tidyplate-",
    tidyplate_version,
    "-",
    format(Sys.time(), "%Y%m%d-%H%M%S")
  )

  output_dir <- file.path(
    "benchmarks",
    "results",
    run_id
  )

  dir.create(
    output_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  dir.create(
    "vignettes/images",
    recursive = TRUE,
    showWarnings = FALSE
  )

  # Save raw data
  write.csv(
    results$raw_data,
    file.path(output_dir, "raw_data.csv"),
    row.names = FALSE
  )

  # Save summary statistics
  write.csv(
    results$summary_stats,
    file.path(output_dir, "summary_stats.csv"),
    row.names = FALSE
  )

  # Save performance ratios
  write.csv(
    results$performance_ratio,
    file.path(output_dir, "performance_ratio.csv"),
    row.names = FALSE
  )

  # Save benchmark metadata and numerical results
  saveRDS(
    list(
      tidyplate_version = tidyplate_version,
      plater_version = as.character(
        packageVersion("plater")
      ),
      date = Sys.time(),
      iterations = times,
      system = Sys.info(),
      session = sessionInfo(),
      raw_data = results$raw_data,
      summary_stats = results$summary_stats,
      performance_ratio = results$performance_ratio
    ),
    file.path(output_dir, "benchmark.rds")
  )

  # Save session information as readable text
  writeLines(
    capture.output(sessionInfo()),
    file.path(output_dir, "session_info.txt")
  )

  # Save all plots
  plots <- c(
    "box_plot",
    "bar_plot",
    "scaling_plot"
  )

  walk(plots, function(plot_name) {
    ggsave(
      filename = file.path(
        output_dir,
        paste0(plot_name, ".png")
      ),
      plot = results[[plot_name]],
      width = 7,
      height = 4,
      units = "in",
      dpi = 300,
      bg = "white"
    )
  })

  # Update the comparison figure used by the vignette
  ggsave(
    filename = "vignettes/images/comparison_plot.png",
    plot = results$box_plot,
    width = 7,
    height = 4,
    units = "in",
    dpi = 300,
    bg = "white"
  )

  message("Benchmark results saved to: ", output_dir)
  message("Vignette comparison plot updated.")

  invisible(output_dir)
}

# Run benchmarking -------------------------------------------------------------

set.seed(123)

n_iterations <- 50

results <- benchmark_all_formats(
  base_path = "inst/extdata",
  times = n_iterations
)

# Print summary statistics -----------------------------------------------------

results$summary_stats %>%
  mutate(across(where(is.numeric), round, 3)) %>%
  print(n = Inf)

# Print performance ratios -----------------------------------------------------

results$performance_ratio %>%
  mutate(across(where(is.numeric), round, 3)) %>%
  print(n = Inf)

# Display plots ----------------------------------------------------------------

if (interactive()) {
  print(results$box_plot)
  print(results$bar_plot)
  print(results$scaling_plot)
}

# Print textual interpretation -------------------------------------------------

cat("\nPerformance comparison\n")
cat("======================\n")

results$performance_ratio %>%
  select(plate_format, interpretation) %>%
  pwalk(function(plate_format, interpretation) {
    cat(
      sprintf(
        "%s-well plate: %s\n",
        plate_format,
        interpretation
      )
    )
  })

# Save results -----------------------------------------------------------------

save_benchmark_results(
  results,
  times = n_iterations
)

# ==============================================================================
# End of script
# ==============================================================================

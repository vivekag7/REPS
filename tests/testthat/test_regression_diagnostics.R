test_that("Test Regression Diagnostics", {
  save_refs <- FALSE  # Set to TRUE to save reference output
  ref_file <- test_path("test_data", "diagnostics_output.rds")
  
  diagnostics_tbl <- calculate_regression_diagnostics(
    dataset = hedonic_data,
    period_variable = "period",
    dependent_variable = "price",
    numerical_variables = c("floor_area", "dist_trainstation"),
    categorical_variables = c("dummy_large_city", "neighbourhood_code")
  )
  
  if (save_refs) {
    dir.create(dirname(ref_file), showWarnings = FALSE, recursive = TRUE)
    saveRDS(diagnostics_tbl, ref_file)
    succeed("Reference file saved.")
  } else {
    ref_tbl <- readRDS(ref_file)
    expect_equal(diagnostics_tbl, ref_tbl, tolerance = 1e-8)
  }
})

test_that("Test Diagnostics Plot", {
  diagnostics_result <- calculate_regression_diagnostics(
    dataset = hedonic_data,
    period_variable = "period",
    dependent_variable = "price",
    numerical_variables = c("floor_area", "dist_trainstation"),
    categorical_variables = c("dummy_large_city", "neighbourhood_code")
  )
  
  # Open a temporary PNG device with sufficient size for multi-panel layout
  tmpfile <- tempfile(fileext = ".png")
  png(filename = tmpfile, width = 1200, height = 800)
  
  # Check that the plotting function runs without errors
  expect_silent(
    plot_regression_diagnostics(diagnostics_result)
  )
  
  # Close the graphics device
  dev.off()
  
  # Remove the temporary file
  unlink(tmpfile)
})

test_that("plot_regression_diagnostics limits x-ticks for large period counts", {
  capture_x_ticks <- function(periods) {
    df <- data.frame(
      period = periods,
      norm_pvalue = rep(0.5, length(periods)),
      r_adjust = rep(0.8, length(periods)),
      bp_pvalue = rep(0.5, length(periods)),
      autoc_pvalue = rep(0.5, length(periods)),
      autoc_dw = rep(2.0, length(periods)),
      stringsAsFactors = FALSE
    )

    axis_calls <- list()
    text_calls <- list()
    orig_axis <- graphics::axis
    orig_text <- graphics::text

    pdf(NULL)
    on.exit(dev.off(), add = TRUE)

    with_mocked_bindings(
      axis = function(side, at = NULL, labels = TRUE, ...) {
        if (identical(as.integer(side), 1L)) {
          axis_calls[[length(axis_calls) + 1L]] <<- at
        }
        orig_axis(side = side, at = at, labels = labels, ...)
      },
      text = function(x, y = NULL, labels = seq_along(x), ...) {
        text_calls[[length(text_calls) + 1L]] <<- labels
        orig_text(x = x, y = y, labels = labels, ...)
      },
      .package = "REPS",
      plot_regression_diagnostics(df)
    )

    list(axis = axis_calls, text = text_calls)
  }

  # Standard dataset preserves all 13 yearly ticks
  res_standard <- capture_x_ticks(sort(unique(hedonic_data$period)))
  expect_length(res_standard$axis, 5L)
  expect_equal(length(res_standard$axis[[1L]]), 13L)
  expect_equal(res_standard$text[[1L]], paste0(2008:2020, "Q1"))

  # 50 years of quarterly data (200 periods) is thinned to <= 15 ticks
  res_50yr <- capture_x_ticks(paste0(rep(1975:2024, each = 4L), "Q", 1:4))
  expect_lte(length(res_50yr$axis[[1L]]), 15L)
  expect_gte(length(res_50yr$axis[[1L]]), 5L)
  expect_equal(length(res_50yr$axis[[1L]]), length(res_50yr$text[[1L]]))
  expect_true(all(grepl("Q1$", res_50yr$text[[1L]])))

  # Monthly YYYYMM format over 16 years (192 periods) uses year starts and <= 15 ticks
  res_yyyymm <- capture_x_ticks(sprintf("%d%02d", rep(2010:2025, each = 12L), 1:12))
  expect_lte(length(res_yyyymm$axis[[1L]]), 15L)
  expect_true(all(grepl("01$", res_yyyymm$text[[1L]])))

  # Numeric periods (100 periods) are thinned and keep numeric order
  res_num <- capture_x_ticks(1:100)
  expect_lte(length(res_num$axis[[1L]]), 15L)
  expect_equal(res_num$text[[1L]][1L], "1")
  expect_true(all(diff(as.integer(res_num$text[[1L]])) > 0L))
})



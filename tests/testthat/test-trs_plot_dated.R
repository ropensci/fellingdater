# Test data setup helper
create_test_data <- function() {
     # Create overlapping series for testing
     x <- data.frame(
          trs_001 = c(
               1.2,
               1.5,
               0.8,
               1.1,
               0.9,
               1.3,
               1.0,
               1.4,
               1.1,
               0.7,
               1.2,
               1.0
          )
     )
     rownames(x) <- 1990:2001

     y <- data.frame(
          ref_001 = c(
               0.9,
               1.3,
               0.7,
               1.0,
               1.2,
               1.1,
               1.5,
               0.8,
               1.0,
               1.3,
               0.9,
               1.1,
               1.4,
               0.8
          )
     )
     rownames(y) <- 1988:2001

     list(x = x, y = y)
}

# Test basic functionality
test_that("trs_plot_dated creates ggplot object", {
     skip_if_not_installed("ggplot2", minimum_version = "3.5.0")

     data <- create_test_data()

     # Should create a ggplot without errors
     expect_no_error(p <- suppressWarnings(trs_plot_dated(data$x, data$y)))
     expect_s3_class(p, "ggplot")
     expect_s3_class(p, "gg")
})

# Test input validation
test_that("input validation catches errors", {
     skip_if_not_installed("ggplot2", minimum_version = "3.5.0")

     data <- create_test_data()

     # Test with insufficient overlap
     x_short <- data.frame(trs = c(1, 2, 3))
     rownames(x_short) <- 2010:2012

     expect_error(
          trs_plot_dated(x_short, data$y),
          "overlap less than 10 years"
     )

     # Test with non-numeric rownames (if function doesn't handle)
     x_bad <- data$x
     rownames(x_bad) <- paste0("year_", 1990:2001)

     # This should error in as.numeric conversion
     expect_error(suppressWarnings(trs_plot_dated(x_bad, data$y)))
})

test_that("new plotting arguments validate their inputs", {
     data <- create_test_data()

     expect_error(
          trs_plot_dated(data$x, data$y, end_year = c(2000, 2001)),
          "`end_year` must be a single finite numeric value"
     )
     expect_error(
          trs_plot_dated(data$x, data$y, zscore = NA),
          "`zscore` must be a single non-missing logical value"
     )
     expect_error(
          trs_plot_dated(data$x, data$y, pv_highlight = 1),
          "`pv_highlight` must be a single non-missing logical value"
     )
     expect_error(
          trs_plot_dated(data$x, data$y, pv_alpha = 1.1),
          "`pv_alpha` must be a single finite number between 0 and 1"
     )
     expect_error(
          trs_plot_dated(data$x, data$y, show_stats = "yes"),
          "`show_stats` must be a single non-missing logical value"
     )
     expect_error(
          trs_plot_dated(data$x, data$y, labels = c(TRUE, FALSE)),
          "`labels` must be a single non-missing logical value"
     )
     expect_error(
          trs_plot_dated(data$x, data$y, label_size = 0),
          "`label_size` must be a single positive finite number"
     )
     expect_error(
          trs_plot_dated(data$x, data$y, x_breaks = c(10, 20)),
          "`x_breaks` must be a single positive finite number or `NULL`"
     )
})

test_that("optional plot components can be disabled together", {
     data <- create_test_data()

     p <- expect_no_warning(trs_plot_dated(
          data$x,
          data$y,
          end_year = 2001,
          zscore = FALSE,
          pv_highlight = FALSE,
          pv_alpha = 0.5,
          show_stats = FALSE,
          labels = FALSE,
          label_size = 2,
          x_breaks = 5
     ))

     expect_null(p$labels$subtitle)
     expect_false(any(vapply(
          p$layers,
          function(layer) inherits(layer$geom, "GeomRect"),
          logical(1)
     )))
     expect_false(any(vapply(
          p$layers,
          function(layer) inherits(layer$geom, "GeomLabel"),
          logical(1)
     )))
})


# Test parameter effects
test_that("zscore parameter works correctly", {
     skip_if_not_installed("ggplot2", minimum_version = "3.5.0")

     data <- create_test_data()

     p1 <- expect_no_warning(trs_plot_dated(data$x, data$y, zscore = TRUE))
     p2 <- expect_no_warning(trs_plot_dated(data$x, data$y, zscore = FALSE))

     # Y-axis labels should be different
     expect_true(p1$labels$y != p2$labels$y)
     expect_equal(p1$labels$y, "z-score\n")
     expect_equal(p2$labels$y, "ring width\n")
})

# Test data requirements
test_that("data requirements are enforced", {
     skip_if_not_installed("ggplot2", minimum_version = "3.5.0")

     # Empty data frames
     expect_error(trs_plot_dated(data.frame(), data.frame()))

     # Data frames with no numeric rownames
     x_bad <- data.frame(series = c(1, 2, 3))
     rownames(x_bad) <- c("a", "b", "c")

     expect_error(suppressWarnings(trs_plot_dated(x_bad)))
})

# Test with different data types/structures
test_that("handles different data structures", {
     skip_if_not_installed("ggplot2", minimum_version = "3.5.0")

     # Test with matrices converted to data.frames
     x_matrix <- matrix(runif(12), ncol = 1)
     rownames(x_matrix) <- 1990:2001
     x_df <- as.data.frame(x_matrix)

     y_matrix <- matrix(runif(12), ncol = 1)
     rownames(y_matrix) <- 1990:2001
     y_df <- as.data.frame(y_matrix)

     expect_no_error(suppressWarnings(trs_plot_dated(x_df, y_df)))
})

test_that("trs_plot_dated errors when gaps leave less than 10 common years", {
  x <- trs_pseudo_rwl(n_series = 1, series_length = 12, end_date = 2000, seed = 1)
  y <- trs_pseudo_rwl(n_series = 1, series_length = 40, end_date = 2000, seed = 2)
  x[c(3, 5, 7), 1] <- NA

  expect_error(suppressWarnings(trs_plot_dated(x, y)), "overlap less than 10 years")
  # without the statistics there is nothing against drawing the series
  expect_no_warning(plot <- trs_plot_dated(x, y, show_stats = FALSE))
  expect_s3_class(plot, "ggplot")
})

# Test data setup using trs_pseudo_rwl
setup_test_data <- function() {
  # Create realistic test data using trs_pseudo_rwl
  x_data <- trs_pseudo_rwl(
    n_series = 3, series_length = 50, end_date = 2020,
    common_signal = 0.4, seed = 123
  )

  y_data <- trs_pseudo_rwl(
    n_series = 2, series_length = 40, end_date = 2015,
    common_signal = 0.3, seed = 456
  )

  # Ensure some overlap between datasets
  common_years <- intersect(rownames(x_data), rownames(y_data))
  if (length(common_years) < 10) {
    # Adjust y_data to have more overlap
    y_data <- trs_pseudo_rwl(
      n_series = 2, series_length = 45, end_date = 2018,
      mean_width = 1.1, common_signal = 0.3, seed = 456
    )
  }

  list(x = x_data, y = y_data)
}

# Test 1: Basic functionality with pseudo-rwl data
test_that("trs_tbp basic functionality works with realistic data", {
  test_data <- setup_test_data()

  result <- trs_tbp(test_data$x, test_data$y, min_overlap = 10)

  expect_type(result, "list")
  expect_named(result, c("t_BP", "overlap"))
  expect_equal(dim(result$t_BP), c(3, 2)) # 3 test series vs 2 reference series
  expect_equal(dim(result$overlap), c(3, 2))
  expect_equal(rownames(result$t_BP), colnames(test_data$x))
  expect_equal(colnames(result$t_BP), colnames(test_data$y))

  # Check that we have some valid t-values
  expect_true(any(!is.na(result$t_BP)))
  expect_true(all(result$overlap >= 0, na.rm = TRUE))
})

# Test 2: Data frame output format with realistic data
test_that("trs_tbp data frame output works with realistic data", {
  test_data <- setup_test_data()

  result <- trs_tbp(test_data$x, test_data$y, min_overlap = 10, as_df = TRUE)

  expect_s3_class(result, "data.frame")
  expect_named(result, c("series", "reference", "t_BP", "overlap"))
  expect_equal(nrow(result), 6) # 3x2 combinations

  expect_type(result$t_BP, "double")
  expect_type(result$overlap, "integer")

  # Check that series names match original data
  expect_true(all(result$series %in% colnames(test_data$x)))
  expect_true(all(result$reference %in% colnames(test_data$y)))
})

# Test 3: Self-comparison with realistic data
test_that("trs_tbp self-comparison works with realistic data", {
  test_data <- setup_test_data()

  result <- trs_tbp(test_data$x, y = NULL, min_overlap = 10)

  expect_equal(dim(result$t_BP), c(3, 3))
  expect_equal(rownames(result$t_BP), colnames(result$t_BP))

  # Diagonal should be infinite (perfect correlation with self)
  diag_values <- diag(result$t_BP)
  expect_true(all(is.infinite(diag_values[!is.na(diag_values)])))

  # Off-diagonal values should be finite t-values or NA
  off_diag <- result$t_BP[row(result$t_BP) != col(result$t_BP)]
  finite_values <- off_diag[!is.na(off_diag)]
  expect_true(all(is.finite(finite_values)))
})

# Test 4: Parameter validation
test_that("trs_tbp parameter validation works", {
  test_data <- setup_test_data()

  # Non-data.frame input
  expect_error(trs_tbp("not_a_dataframe"))
  expect_error(trs_tbp(test_data$x, "not_a_dataframe"))

  # Invalid min_overlap
  expect_error(trs_tbp(test_data$x, min_overlap = 2))
  expect_error(trs_tbp(test_data$x, min_overlap = 5.5))
  expect_error(trs_tbp(test_data$x, min_overlap = -1))

  # Non-numeric data frames
  non_numeric_x <- test_data$x
  non_numeric_x[, 1] <- as.character(non_numeric_x[, 1])
  expect_error(trs_tbp(non_numeric_x, test_data$y))
})

# Test 5: Edge cases with realistic data
test_that("trs_tbp handles edge cases with realistic data", {
  # Single series
  single_series <- trs_pseudo_rwl(n_series = 1, series_length = 30, end_date = 2020, seed = 789)

  result <- trs_tbp(single_series, min_overlap = 10)
  expect_equal(dim(result$t_BP), c(1, 1))
  expect_true(is.infinite(result$t_BP[1, 1]) || is.na(result$t_BP[1, 1]))

  # No overlapping years
  x_early <- trs_pseudo_rwl(n_series = 2, series_length = 20, end_date = 1990, seed = 111)
  y_late <- trs_pseudo_rwl(n_series = 2, series_length = 20, end_date = 2020, seed = 222)

  expect_error(trs_tbp(x_early, y_late))

  # Insufficient overlap due to high min_overlap threshold
  test_data <- setup_test_data()
  result <- trs_tbp(test_data$x, test_data$y, min_overlap = 100) # Very high threshold
  expect_true(all(is.na(result$t_BP)) || sum(!is.na(result$t_BP)) == 0)
})

test_that("trs_tbp returns NA when the overlap leaves no degrees of freedom", {
  x <- trs_pseudo_rwl(n_series = 1, series_length = 5, end_date = 2000, seed = 1)
  y <- trs_pseudo_rwl(n_series = 1, series_length = 5, end_date = 2000, seed = 2)

  expect_no_warning(result <- trs_tbp(x, y, min_overlap = 3))
  expect_true(is.na(result$t_BP[1, 1]) && !is.nan(result$t_BP[1, 1]))
})

# Test 6: Transform parameter with realistic data
test_that("trs_tbp transform parameter works with realistic data", {
  test_data <- setup_test_data()

  # With transformation (default)
  result1 <- trs_tbp(test_data$x, test_data$y, min_overlap = 10, transform = TRUE)

  # Without transformation (assuming pre-transformed data)
  result2 <- trs_tbp(test_data$x, test_data$y, min_overlap = 10, transform = FALSE)

  # Results should be different (unless there are no valid comparisons)
  if (any(!is.na(result1$t_BP)) && any(!is.na(result2$t_BP))) {
    expect_false(identical(result1$t_BP, result2$t_BP))
  }
})

test_that("trs_tbp accepts transformed data without explicit row names", {
  x <- trs_tbp_transform(data.frame(a = c(3, 5, 4, 6, 5, 7, 4, 5, 6, 8)))
  y <- trs_tbp_transform(data.frame(b = c(2, 5, 3, 6, 4, 8, 4, 6, 6, 7)))
  rownames(x) <- rownames(y) <- NULL

  expect_equal(trs_tbp(x, y, min_overlap = 7, transform = FALSE)$overlap[1, 1], 10)
})

test_that("trs_tbp does not depend on the other series in the data frame", {
  x <- trs_pseudo_rwl(n_series = 1, series_length = 60, end_date = 1960, seed = 1)
  long <- trs_pseudo_rwl(n_series = 1, series_length = 120, end_date = 1990, seed = 2)
  set.seed(1)
  long[rownames(x), 1] <- x[[1]] * exp(rnorm(60, 0, 0.2))
  short <- long
  short[1:50, 1] <- NA
  short_only <- short[51:120, , drop = FALSE]
  both <- cbind(short, long)
  names(both) <- c("short", "long")

  alone <- trs_tbp(x, short_only, min_overlap = 30)$t_BP[1, 1]

  expect_gt(alone, 2)
  expect_equal(trs_tbp(x, both, min_overlap = 30)$t_BP[1, "short"], alone)
  expect_equal(trs_crossdate(x, both, min_overlap = 30, sliding = FALSE, pb = FALSE)$t_BP[2], alone)
})

# Test 7: Missing values handling with realistic data
test_that("trs_tbp handles missing values in realistic data", {
  # Create data with intentional missing values
  test_data_na <- trs_pseudo_rwl(n_series = 3, series_length = 40, end_date = 2020, seed = 333)

  # Introduce additional missing values
  test_data_na[sample(nrow(test_data_na), 5), 1] <- NA
  test_data_na[sample(nrow(test_data_na), 3), 3] <- NA

  ref_data_na <- trs_pseudo_rwl(n_series = 2, series_length = 35, end_date = 2018, seed = 444)
  ref_data_na[sample(nrow(ref_data_na), 4), 2] <- NA

  result <- trs_tbp(test_data_na, ref_data_na, min_overlap = 5)

  expect_type(result, "list")
  expect_true(all(!is.na(result$overlap))) # Overlap counts should be valid
  # Some t-values might be NA due to insufficient overlap, but structure should be intact
  expect_equal(dim(result$t_BP), c(3, 2))
})

test_that("trs_tbp still matches series that contain a missing (zero) ring", {
  x <- trs_pseudo_rwl(n_series = 1, series_length = 80, end_date = 2000, seed = 1)
  set.seed(1)
  y <- x * exp(rnorm(80, 0, 0.1))
  complete <- trs_tbp(x, y, min_overlap = 30)$t_BP[1, 1]
  x[40, 1] <- 0

  result <- trs_tbp(x, y, min_overlap = 30)

  expect_equal(result$t_BP[1, 1], complete, tolerance = 0.1)
  expect_equal(result$overlap[1, 1], 79)
})

# Test 8: Rowname consistency
test_that("trs_tbp requires proper rownames", {
  test_data <- setup_test_data()

  # Remove rownames
  x_no_names <- test_data$x
  rownames(x_no_names) <- NULL

  y_no_names <- test_data$y
  rownames(y_no_names) <- NULL

  # Should still work with default rownames
  expect_error(trs_tbp(x_no_names, y_no_names), NA)
})

# Test 9: Correlation edge cases with realistic data
test_that("trs_tbp handles correlation edge cases with realistic data", {
  # Create data with high correlation by using similar parameters
  perfect_data1 <- trs_pseudo_rwl(
    n_series = 2, series_length = 30, end_date = 2020,
    common_signal = 0.9, seed = 555
  )

  # Create nearly identical second series
  perfect_data2 <- perfect_data1
  colnames(perfect_data2) <- c("ref1", "ref2")
  # Add tiny random noise to avoid perfect correlation
  perfect_data2[, 1] <- perfect_data2[, 1] * (1 + rnorm(nrow(perfect_data2), 0, 0.001))

  result <- trs_tbp(perfect_data1, perfect_data2, min_overlap = 10)

  # Should have high t-values due to strong correlation
  finite_t_values <- result$t_BP[is.finite(result$t_BP)]
  if (length(finite_t_values) > 0) {
    expect_true(any(abs(finite_t_values) > 5)) # High t-values expected
  }
})

# Test 10: Baillie & Pilcher specific behavior
test_that("trs_tbp Baillie & Pilcher specific behavior", {
  test_data <- setup_test_data()

  result <- trs_tbp(test_data$x, test_data$y, min_overlap = 10)

  # Check that negative correlations are handled (set to 0)
  # This is harder to test directly, but we can check that all finite t-values are >= 0
  finite_t_values <- result$t_BP[is.finite(result$t_BP) & !is.na(result$t_BP)]
  expect_true(all(finite_t_values >= 0))

  # Check that t-values are rounded to 2 decimal places
  if (length(finite_t_values) > 0) {
    decimal_places <- sapply(finite_t_values, function(x) {
      as.character(x) %>%
        strsplit("\\.") %>%
        sapply(function(y) ifelse(length(y) > 1, nchar(y[2]), 0))
    })
    expect_true(all(decimal_places <= 2))
  }
})

test_that("trs_tbp uses overlap - 6 degrees of freedom", {
  x <- trs_pseudo_rwl(n_series = 1, series_length = 60, end_date = 2000, seed = 1)
  set.seed(1)
  y <- x * exp(rnorm(60, 0, 0.3))

  index <- function(w) {
    padded <- c(w[3:2], w, w[59:58])
    log(w / sapply(1:60, function(i) mean(padded[i:(i + 4)])))
  }
  r <- cor(index(x[[1]]), index(y[[1]]))

  expect_equal(trs_tbp(x, y)$t_BP[1, 1], round(r * sqrt(60 - 6) / sqrt(1 - r^2), 2))
})

test_that("trs_tbp_transform basic functionality", {
  # Test data setup using trs_pseudo_rwl
  setup_test_data <- function() {
    # Create realistic test data using trs_pseudo_rwl
    x_data <- trs_pseudo_rwl(
      n_series = 3,
      series_length = 50,
      end_date = 2020,
      common_signal = 0.4,
      seed = 123
    )
    y_data <- trs_pseudo_rwl(
      n_series = 2,
      series_length = 40,
      end_date = 2015,
      common_signal = 0.3,
      seed = 456
    )
    list(x = x_data, y = y_data)
  }

  test_data <- setup_test_data()
  x <- test_data$x

  result <- trs_tbp_transform(x)

  # Check structure
  expect_true(is.data.frame(result))
  expect_equal(dim(result), dim(x))
  expect_equal(rownames(result), rownames(x))
  expect_equal(colnames(result), colnames(x))

  # Check that result contains finite values in middle portion
  # (edges may be NA due to moving average)
  middle_rows <- 6:(nrow(x) - 5)
  expect_true(any(is.finite(as.matrix(result[middle_rows, ]))))
})

test_that("trs_tbp_transform does not depend on the other series in the data frame", {
  alone <- trs_pseudo_rwl(n_series = 1, series_length = 40, end_date = 1980, seed = 1)
  years <- as.character(1920:2000)
  wide <- data.frame(
    short = alone[years, 1],
    long = trs_pseudo_rwl(n_series = 1, series_length = 81, end_date = 2000, seed = 2)[[1]],
    row.names = years
  )

  expect_equal(
    trs_tbp_transform(wide)[rownames(alone), "short"],
    trs_tbp_transform(alone)[[1]]
  )
})

test_that("trs_tbp_transform mirrors the edges of each series", {
  x <- data.frame(a = c(NA, NA, NA, 2, 4, 3, 5, 6, 4, NA), row.names = 2001:2010)

  result <- trs_tbp_transform(x)

  # first ring of the series: window is mirrored around the ring itself
  expect_equal(result["2004", "a"], log(100 * 2 / mean(c(3, 4, 2, 4, 3))))
  expect_equal(result["2009", "a"], log(100 * 4 / mean(c(5, 6, 4, 6, 5))))
  expect_equal(which(is.na(result$a)), c(1, 2, 3, 10))
})

test_that("trs_tbp_transform handles NA values", {
  setup_test_data <- function() {
    x_data <- trs_pseudo_rwl(
      n_series = 2,
      series_length = 30,
      end_date = 2020,
      common_signal = 0.3,
      seed = 789
    )
    list(x = x_data)
  }

  test_data <- setup_test_data()
  x <- test_data$x

  # Introduce some NA values
  x[5:8, 1] <- NA
  x[15:18, 2] <- NA

  result <- trs_tbp_transform(x)

  # Should not throw error
  expect_true(is.data.frame(result))
  expect_equal(dim(result), dim(x))

  # Check that some values are still computed despite NAs
  expect_true(any(is.finite(as.matrix(result))))
})

test_that("trs_tbp_transform treats rings of zero width as missing", {
  zero <- data.frame(a = c(0, 2, 4, 3, 0, 6, 4, 5), row.names = 2001:2008)
  missing <- data.frame(a = c(NA, 2, 4, 3, NA, 6, 4, 5), row.names = 2001:2008)

  result <- trs_tbp_transform(zero)

  expect_equal(which(is.na(result$a)), c(1, 5))
  expect_equal(result, trs_tbp_transform(missing))
})

test_that("trs_tbp_transform input validation", {
  # Non-data.frame input
  expect_error(trs_tbp_transform(c(1, 2, 3)))
  expect_error(trs_tbp_transform(matrix(1:6, nrow = 2)))

  # Non-numeric columns
  x_bad <- data.frame(series1 = c("a", "b", "c"))
  expect_error(trs_tbp_transform(x_bad))

  # Mixed types
  x_mixed <- data.frame(
    series1 = c(1.0, 1.2, 1.5),
    series2 = c("a", "b", "c")
  )
  expect_error(trs_tbp_transform(x_mixed))
})

test_that("trs_crossdate basic functionality", {
  # Use package function to create minimal test data
  x <- trs_pseudo_rwl(n_series = 1, series_length = 6, end_date = 1995)
  y <- trs_pseudo_rwl(n_series = 1, series_length = 8, end_date = 1995)

  result <- trs_crossdate(x, y, min_overlap = 3, sliding = FALSE, pb = FALSE)

  expect_s3_class(result, "data.frame")
  expect_true(nrow(result) >= 0)
  expect_equal(ncol(result), 17)

  # Check required columns exist
  expected_cols <- c(
    "series",
    "length",
    "first",
    "last",
    "reference",
    "ref_first",
    "ref_last",
    "overlap",
    "r_pearson",
    "t_St",
    "t_BP",
    "t_Ho",
    "sgc",
    "ssgc",
    "sgc_p",
    "glk",
    "glk_p"
  )
  expect_true(all(expected_cols %in% names(result)))
})

test_that("trs_crossdate returns no rows when no position reaches min_overlap", {
  short <- trs_pseudo_rwl(n_series = 1, series_length = 20, end_date = 20, seed = 1)
  undated <- trs_pseudo_rwl(n_series = 1, series_length = 60, end_date = 60, seed = 1)
  ref <- trs_pseudo_rwl(n_series = 1, series_length = 100, end_date = 2000, seed = 2)

  expect_warning(
    result <- trs_crossdate(short, ref, min_overlap = 30, pb = FALSE),
    "min_overlap"
  )
  expect_equal(nrow(result), 0)
  expect_warning(
    result <- trs_crossdate(undated, ref, sliding = FALSE, pb = FALSE),
    "min_overlap"
  )
  expect_equal(nrow(result), 0)
  expect_named(result, names(trs_crossdate(ref, ref, sliding = FALSE, pb = FALSE)))
})

test_that("trs_crossdate progress bar works when a position is skipped", {
  short <- trs_pseudo_rwl(n_series = 1, series_length = 20, end_date = 20, seed = 1)
  ref <- trs_pseudo_rwl(n_series = 1, series_length = 100, end_date = 2000, seed = 2)

  capture.output(
    result <- suppressWarnings(trs_crossdate(short, ref, min_overlap = 30, pb = TRUE))
  )
  expect_equal(nrow(result), 0)
})

test_that("trs_crossdate sliding window", {
  # Use package function to create realistic test data
  x <- trs_pseudo_rwl(n_series = 2, series_length = 50, end_date = 2000)
  y <- trs_pseudo_rwl(n_series = 3, series_length = 100, end_date = 2000)

  result_sliding <- trs_crossdate(
    x,
    y,
    sliding = TRUE,
    pb = FALSE,
    min_overlap = 10
  )
  result_fixed <- trs_crossdate(
    x,
    y,
    sliding = FALSE,
    pb = FALSE,
    min_overlap = 10
  )

  expect_true(nrow(result_sliding) >= nrow(result_fixed))
})

test_that("trs_crossdate accepts the documented minimum of min_overlap = 3", {
  x <- trs_pseudo_rwl(n_series = 1, series_length = 12, end_date = 12, seed = 1)
  y <- trs_pseudo_rwl(n_series = 1, series_length = 20, end_date = 2000, seed = 2)

  expect_no_warning(result <- trs_crossdate(x, y, min_overlap = 3, pb = FALSE))

  expect_equal(nrow(result), 12 + 20 - 1 - 2 * 2)
  expect_equal(min(result$overlap), 3)
})

test_that("trs_crossdate ranking and filtering", {
  # Use package function to create test data
  x <- trs_pseudo_rwl(n_series = 2, series_length = 30, end_date = 2000)
  y <- trs_pseudo_rwl(n_series = 5, series_length = 50, end_date = 2000)

  # Test ranking
  result_ranked <- trs_crossdate(
    x,
    y,
    rank_by = "t_Ho",
    pb = FALSE,
    min_overlap = 10
  )
  result_unranked <- trs_crossdate(x, y, pb = FALSE, min_overlap = 10)

  # Test top_n filtering
  result_top3 <- trs_crossdate(
    x,
    y,
    top_n = 3,
    rank_by = "t_BP",
    pb = FALSE,
    min_overlap = 10
  )

  # Should have at most 3 results per series
  if (nrow(result_top3) > 0) {
    series_counts <- table(result_top3$series)
    expect_true(all(series_counts <= 3))
  }
})

test_that("trs_crossdate reports the number of common years for series with gaps", {
  x <- trs_pseudo_rwl(n_series = 1, series_length = 60, end_date = 2000, seed = 1)
  y <- trs_pseudo_rwl(n_series = 1, series_length = 80, end_date = 2000, seed = 2)
  x[c(20, 40), 1] <- NA
  # a reference with 5 rings: too few for a t-value, but no reason for a warning
  y$short <- c(rep(NA, 75), 1:5)

  expect_no_warning(result <- trs_crossdate(x, y, sliding = FALSE, pb = FALSE))

  expect_equal(result$overlap, 58)
})

test_that("trs_crossdate applies min_overlap to the number of common years", {
  x <- trs_pseudo_rwl(n_series = 1, series_length = 60, end_date = 2000, seed = 1)
  y <- trs_pseudo_rwl(n_series = 1, series_length = 80, end_date = 2000, seed = 2)
  x[c(10, 20, 30, 40, 50), 1] <- NA

  result <- trs_crossdate(x, y, min_overlap = 55, pb = FALSE)

  # 55 rings, compared at the 21 positions where all of them fall within y
  expect_equal(result$overlap, rep(55, 21))
  expect_false(anyNA(result))
})

test_that("trs_crossdate self-comparison", {
  # Use package function to create test data
  x <- trs_pseudo_rwl(n_series = 3, series_length = 40, end_date = 2000)

  # Self-comparison should work
  result <- trs_crossdate(x, sliding = FALSE, pb = FALSE, min_overlap = 10)
  expect_s3_class(result, "data.frame")

  # Should have diagonal matches (series with itself)
  if (nrow(result) > 0) {
    self_matches <- result[result$series == result$reference, ]
    expect_true(nrow(self_matches) > 0)
  }
})

test_that("trs_crossdate keeps references with duplicate names apart", {
  x <- trs_pseudo_rwl(n_series = 1, series_length = 60, end_date = 2000, seed = 1)
  y <- trs_pseudo_rwl(n_series = 2, series_length = 100, end_date = 2000, seed = 2)
  y[1:20, 2] <- NA
  names(y) <- c("ref", "ref")

  expect_no_warning(result <- trs_crossdate(x, y, sliding = FALSE, pb = FALSE))

  expect_setequal(result$ref_first, c(1901, 1921))
})

test_that("trs_crossdate keeps test series with duplicate names", {
  x <- trs_pseudo_rwl(n_series = 2, series_length = 40, end_date = 40, seed = 1)
  y <- trs_pseudo_rwl(n_series = 1, series_length = 60, end_date = 2000, seed = 2)
  x[1:5, 2] <- NA
  separate <- trs_crossdate(x, y, min_overlap = 30, pb = FALSE)
  names(x) <- c("a", "a")

  result <- trs_crossdate(x, y, min_overlap = 30, pb = FALSE)

  expect_equal(nrow(result), nrow(separate))
  expect_equal(sort(result$r_pearson), sort(separate$r_pearson))
  expect_equal(table(result$length), table(separate$length))
})

test_that("trs_crossdate is stable for dplR rwl-class inputs", {
  x <- trs_pseudo_rwl(n_series = 2, series_length = c(50, 60), end_date = 2000)
  y <- trs_pseudo_rwl(n_series = 2, series_length = c(75, 90), end_date = 2000)

  result_rwl <- expect_no_warning(
    trs_crossdate(x, y, min_overlap = 30, sliding = TRUE, pb = FALSE)
  )
  result_data_frame <- trs_crossdate(
    as.data.frame(x),
    as.data.frame(y),
    min_overlap = 30,
    sliding = TRUE,
    pb = FALSE
  )

  expect_equal(result_rwl, result_data_frame)
})

test_that("trs_crossdate ignores series without measurements", {
  x <- trs_pseudo_rwl(n_series = 1, series_length = 60, end_date = 2000, seed = 1)
  y <- trs_pseudo_rwl(n_series = 1, series_length = 80, end_date = 2000, seed = 2)
  expected <- trs_crossdate(x, y, pb = FALSE)
  x$empty <- NA_real_
  y$empty <- NA_real_

  expect_no_warning(result <- trs_crossdate(x, y, pb = FALSE))

  expect_equal(result, expected)

  # the names of the other series do not change, also when they are the same
  same <- cbind(x[1], x[1], x["empty"])
  names(same) <- c("a", "a", "empty")
  expect_setequal(trs_crossdate(same, y, pb = FALSE)$series, "a")
})

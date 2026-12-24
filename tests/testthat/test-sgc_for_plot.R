rising <- data.frame(a = 1:6, row.names = 2001:2006)

test_that("sgc_for_plot marks the first year as not evaluated", {
  result <- sgc_for_plot(rising, rising)

  expect_equal(result$sgc_logi, c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE))
  expect_equal(result$ssgc_logi, rep(FALSE, 6))
})

test_that("sgc_for_plot marks years without a comparison as FALSE", {
  gap <- rising
  gap$a[3] <- NA
  expect_equal(sgc_for_plot(gap, rising)$sgc_logi, c(FALSE, TRUE, FALSE, FALSE, TRUE, TRUE))

  open_end <- rising
  open_end$a[6] <- NA
  expect_equal(sgc_for_plot(open_end, rising)$sgc_logi, c(FALSE, TRUE, TRUE, TRUE, TRUE, FALSE))
})

test_that("sgc_for_plot separates synchronous and semi-synchronous changes", {
  flat <- data.frame(b = c(1, 2, 2, 1, 2, 3), row.names = 2001:2006)

  result <- sgc_for_plot(rising, flat)

  expect_equal(result$sgc_logi, c(FALSE, TRUE, FALSE, FALSE, TRUE, TRUE))
  expect_equal(result$ssgc_logi, c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE))
})

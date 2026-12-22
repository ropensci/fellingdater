# Helper function to create test data
create_test_rwl <- function() {
  set.seed(123)
  years <- 1990:2020
  data.frame(
    series1 = rnorm(length(years), mean = 100, sd = 6),
    series2 = rnorm(length(years), mean = 95, sd = 5),
    series3 = rnorm(length(years), mean = 110, sd = 7),
    row.names = years
  )
}

# Test basic functionality
test_that("trs_plot_rwl creates ggplot object", {
  rwl_data <- create_test_rwl()

  # Test basic plot creation
  p <- trs_plot_rwl(rwl_data)
  expect_s3_class(p, "ggplot")

  # Test with zscore
  p_zscore <- trs_plot_rwl(rwl_data, zscore = TRUE)
  expect_s3_class(p_zscore, "ggplot")

  # Test without zscore
  p_raw <- trs_plot_rwl(rwl_data, zscore = FALSE)
  expect_s3_class(p_raw, "ggplot")
})

test_that("trs_plot_rwl handles faceting correctly", {
  rwl_data <- create_test_rwl()

  # Test faceted plot
  p_facet <- trs_plot_rwl(rwl_data, facet = TRUE)
  expect_s3_class(p_facet, "ggplot")

  # Test with custom ncol
  p_facet_ncol <- trs_plot_rwl(rwl_data, facet = TRUE, ncol = 2)
  expect_s3_class(p_facet_ncol, "ggplot")
})

test_that("trs_plot_rwl handles colors correctly", {
  rwl_data <- create_test_rwl()

  # Test single color
  p_single <- trs_plot_rwl(rwl_data, color = "red")
  expect_s3_class(p_single, "ggplot")

  # Test color vector
  colors <- c("red", "blue", "green")
  p_vector <- trs_plot_rwl(rwl_data, color = colors)
  expect_s3_class(p_vector, "ggplot")

  # Test wrong length color vector
  expect_error(
    trs_plot_rwl(rwl_data, color = c("red", "blue")),
    "Length of color vector"
  )
})

test_that("trs_plot_rwl validates input correctly", {
  # Test non-dataframe input
  expect_error(
    trs_plot_rwl(c(1, 2, 3)),
    "rwl must be a data.frame"
  )

  # Test empty dataframe
  empty_df <- data.frame()
  expect_error(
    trs_plot_rwl(empty_df),
    "rwl must have at least one column"
  )

  zero_row_df <- data.frame(series = numeric())
  expect_error(
    trs_plot_rwl(zero_row_df),
    "rwl must have at least one row"
  )

  nonnumeric_df <- create_test_rwl()
  nonnumeric_df$series1 <- as.character(nonnumeric_df$series1)
  expect_error(
    trs_plot_rwl(nonnumeric_df),
    "All tree-ring series in 'x' must be numeric"
  )
})

test_that("trs_plot_rwl validates plotting parameters", {
  rwl_data <- create_test_rwl()

  expect_error(trs_plot_rwl(rwl_data, zscore = 1), "`zscore` must be")
  expect_error(trs_plot_rwl(rwl_data, facet = NA), "`facet` must be")
  expect_error(
    trs_plot_rwl(rwl_data, facet = TRUE, ncol = 1.5),
    "`ncol` must be a single positive integer"
  )
  expect_error(trs_plot_rwl(rwl_data, alpha = 1.1), "`alpha` must be")
  expect_error(trs_plot_rwl(rwl_data, linewidth = 0), "`linewidth` must be")
  expect_error(trs_plot_rwl(rwl_data, scale_y = "invalid"), "`scale_y` must be")
  expect_error(trs_plot_rwl(rwl_data, highlight = 1), "`highlight` must be")
  expect_error(
    trs_plot_rwl(rwl_data, highlight_color = c("red", "blue")),
    "`highlight_color` must be"
  )
  expect_error(
    trs_plot_rwl(rwl_data, highlight_linewidth = Inf),
    "`highlight_linewidth` must be"
  )
  expect_error(trs_plot_rwl(rwl_data, color = character()), "`color` must be")
})

test_that("trs_plot_rwl handles scale_y parameter", {
  rwl_data <- create_test_rwl()

  # Test different scale_y options
  scales <- c("fixed", "free", "free_x", "free_y")

  for (scale in scales) {
    p <- trs_plot_rwl(rwl_data, facet = TRUE, scale_y = scale)
    expect_s3_class(p, "ggplot")
  }
})

test_that("trs_plot_rwl handles NA values", {
  rwl_data <- create_test_rwl()

  # Introduce some NA values
  rwl_data$series1[1:3] <- NA
  rwl_data$series2[28:31] <- NA

  p <- trs_plot_rwl(rwl_data)
  expect_s3_class(p, "ggplot")

  # Check that plot data excludes NAs
  plot_data <- ggplot2::ggplot_build(p)$data[[1]]
  expect_false(any(is.na(plot_data$y)))
})

test_that("trs_plot_rwl treats color = NULL as a flat grey30 (no per-series colors)", {
  rwl_data <- create_test_rwl()

  p_null <- trs_plot_rwl(rwl_data, zscore = FALSE)

  # No colour aesthetic/scale should be created when there is nothing to
  # highlight: a NULL color is a single flat color, not "each series gets a
  # different color".
  expect_null(p_null$layers[[1]]$mapping$colour)
  expect_false(p_null$scales$has_scale("colour"))

  built_null <- ggplot2::ggplot_build(p_null)
  rendered_colors <- unique(built_null$data[[1]]$colour)
  expect_length(rendered_colors, 1)
  expect_equal(rendered_colors, "grey30")

  # NULL must render identically to an explicit color = "grey30"
  p_grey <- trs_plot_rwl(rwl_data, zscore = FALSE, color = "grey30")
  built_grey <- ggplot2::ggplot_build(p_grey)
  expect_identical(built_null$data[[1]]$colour, built_grey$data[[1]]$colour)
})

test_that("trs_plot_rwl color = NULL with highlight matches explicit grey30", {
  rwl_data <- create_test_rwl()

  p_null_hl <- trs_plot_rwl(
    rwl_data,
    zscore = FALSE,
    highlight = "series2",
    highlight_color = "red"
  )
  p_grey_hl <- trs_plot_rwl(
    rwl_data,
    zscore = FALSE,
    color = "grey30",
    highlight = "series2",
    highlight_color = "red"
  )

  built_null_hl <- ggplot2::ggplot_build(p_null_hl)
  built_grey_hl <- ggplot2::ggplot_build(p_grey_hl)

  # Same rendered colors for both the "other" and highlighted layers
  expect_identical(
    built_null_hl$data[[1]]$colour,
    built_grey_hl$data[[1]]$colour
  )
  expect_identical(
    built_null_hl$data[[2]]$colour,
    built_grey_hl$data[[2]]$colour
  )

  # Non-highlighted series stay grey30, highlighted series is red
  expect_equal(unique(built_null_hl$data[[1]]$colour), "grey30")
  expect_equal(unique(built_null_hl$data[[2]]$colour), "red")
})

test_that("trs_plot_rwl legend positioning", {
  rwl_data <- create_test_rwl()

  # Non-faceted should have legend on right
  p_overlay <- trs_plot_rwl(rwl_data, facet = FALSE)
  legend_pos <- p_overlay$theme$legend.position
  expect_equal(legend_pos, "right")

  # Faceted should have no legend
  p_facet <- trs_plot_rwl(rwl_data, facet = TRUE)
  legend_pos_facet <- p_facet$theme$legend.position
  expect_equal(legend_pos_facet, "none")
})

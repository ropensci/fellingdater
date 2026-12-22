# Plot all series in a tree-ring width dataframe

Creates a line plot of all tree-ring series in an rwl-style dataframe,
with optional z-score standardization, faceting, and highlighting of a
specific series.

## Usage

``` r
trs_plot_rwl(
  x,
  zscore = TRUE,
  facet = FALSE,
  ncol = 1,
  color = NULL,
  alpha = 1,
  linewidth = 0.5,
  scale_y = "fixed",
  highlight = NULL,
  highlight_color = "red",
  highlight_linewidth = 1
)
```

## Arguments

- x:

  A `data.frame` with tree-ring series in numeric columns. Row names
  must be numeric and represent calendar years.

- zscore:

  Logical. If `TRUE`, the ring-width series are standardized to z-scores
  before plotting. Defaults to `TRUE`.

- facet:

  Logical. If `TRUE`, creates a faceted plot with each series in a
  separate panel. If `FALSE`, plots all series overlaid on the same
  plot. Defaults to `FALSE`.

- ncol:

  Numeric. Number of columns for faceted plots (only used when
  `facet = TRUE`). Defaults to `1`.

- color:

  Character string or vector specifying line color(s). `NULL` (the
  default) is equivalent to specifying a single `"grey30"` color: all
  lines use that color, except a highlighted series (see `highlight`).
  When a vector of colors is provided, each series gets the
  corresponding color; its length must match the number of series in the
  data.

- alpha:

  Numeric between 0 and 1. Opacity of the (non-highlighted) lines.
  Defaults to `1`.

- linewidth:

  Numeric. Line width of the (non-highlighted) lines. Defaults to `0.5`.

- scale_y:

  Character string specifying y-axis scaling for faceted plots. Options
  are "fixed", "free", "free_x", or "free_y". Defaults to `"fixed"`.

- highlight:

  Character string or vector with the name(s) of one or more series
  (matching column names in `x`) to draw emphasized, using
  `highlight_color` and `highlight_linewidth`. Names that don't match
  any series in `x` are ignored. Defaults to `NULL` (no highlighting).

- highlight_color:

  Character string. Color used for the highlighted series. Defaults to
  `"red"`.

- highlight_linewidth:

  Numeric. Line width of the highlighted series. Defaults to `1`.

## Value

A `ggplot` object showing the plotted time series.

## Details

The function assumes that the rwl dataframe is already calendar-dated
with years as row names. When `facet = FALSE`, all series are plotted on
the same axes. When `facet = TRUE`, each series gets its own panel for
easier individual inspection. When providing a vector of colors, the
length must match the number of series in the data. When `highlight` is
used together with a `color` vector or a single `color`, every series
(including the highlighted one) gets its own entry in the plot legend,
colored to match what is actually drawn. Required helper functions
include:
[`trs_trim`](https://ropensci.github.io/fellingdater/reference/trs_trim.md)
and
[`trs_zscore`](https://ropensci.github.io/fellingdater/reference/trs_zscore.md).

Required packages: **ggplot2**, **plyr**, **tidyr**, **dplyr**

## Examples

``` r
rwl_data <- trs_pseudo_rwl(n_series = 5, series_length = c(75, 100), end_date = c(2000, 2025))

# Overlaid plot with z-scores
trs_plot_rwl(rwl_data, zscore = TRUE, facet = FALSE)


# Faceted plot with raw values
trs_plot_rwl(rwl_data, zscore = FALSE, facet = TRUE, ncol = 1)


# Custom colors for each series
col_vec <- c("#0fa3b1", "#07beb8", "#3dccc7", "#68d8d6", "#9ceaef")
trs_plot_rwl(rwl_data, color = c("tomato3", "navyblue", "forestgreen", "purple", "orange"))

trs_plot_rwl(rwl_data, color = col_vec, zscore = FALSE)


# Highlight a single series, fading the rest with alpha
trs_plot_rwl(rwl_data, alpha = 0.3, highlight = colnames(rwl_data)[2])

```

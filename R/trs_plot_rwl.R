#' Plot all series in a tree-ring width dataframe
#'
#' Creates a line plot of all tree-ring series in an rwl-style dataframe,
#' with optional z-score standardization, faceting, and highlighting of a
#' specific series.
#'
#' @param x A `data.frame` with tree-ring series in numeric columns.
#'   Row names must be numeric and represent calendar years.
#' @param zscore Logical. If `TRUE`, the ring-width series are standardized to z-scores before plotting.
#'   Defaults to `TRUE`.
#' @param facet Logical. If `TRUE`, creates a faceted plot with each series in a separate panel.
#'   If `FALSE`, plots all series overlaid on the same plot. Defaults to `FALSE`.
#' @param ncol Numeric. Number of columns for faceted plots (only used when `facet = TRUE`).
#'   Defaults to `1`.
#' @param color Character string or vector specifying line color(s). `NULL` (the default) is
#'   equivalent to specifying a single `"grey30"` color: all lines use that color, except a
#'   highlighted series (see `highlight`). When a vector of colors is provided, each series gets
#'   the corresponding color; its length must match the number of series in the data.
#' @param alpha Numeric between 0 and 1. Opacity of the (non-highlighted) lines. Defaults to `1`.
#' @param linewidth Numeric. Line width of the (non-highlighted) lines. Defaults to `0.5`.
#' @param scale_y Character string specifying y-axis scaling for faceted plots.
#'   Options are "fixed", "free", "free_x", or "free_y". Defaults to `"fixed"`.
#' @param highlight Character string or vector with the name(s) of one or more series (matching
#'   column names in `x`) to draw emphasized, using `highlight_color` and `highlight_linewidth`.
#'   Names that don't match any series in `x` are ignored. Defaults to `NULL` (no highlighting).
#' @param highlight_color Character string. Color used for the highlighted series. Defaults to
#'   `"red"`.
#' @param highlight_linewidth Numeric. Line width of the highlighted series. Defaults to `1`.
#'
#' @return A `ggplot` object showing the plotted time series.
#'
#' @details
#' The function assumes that the rwl dataframe is already calendar-dated with years as row names.
#' When `facet = FALSE`, all series are plotted on the same axes.
#' When `facet = TRUE`, each series gets its own panel for easier individual inspection.
#' When providing a vector of colors, the length must match the number of series in the data.
#' When `highlight` is used together with a `color` vector or a single `color`, every series
#' (including the highlighted one) gets its own entry in the plot legend, colored to match what
#' is actually drawn.
#' Required helper functions include: \code{\link{trs_trim}} and \code{\link{trs_zscore}}.
#'
#' Required packages: **ggplot2**, **plyr**, **tidyr**, **dplyr**
#'
#' @import ggplot2
#' @importFrom plyr round_any
#' @importFrom tidyr pivot_longer
#' @importFrom dplyr group_by summarise n left_join mutate
#'
#' @export
#'
#' @examples
#' rwl_data <- trs_pseudo_rwl(n_series = 5, series_length = c(75, 100), end_date = c(2000, 2025))
#'
#' # Overlaid plot with z-scores
#' trs_plot_rwl(rwl_data, zscore = TRUE, facet = FALSE)
#'
#' # Faceted plot with raw values
#' trs_plot_rwl(rwl_data, zscore = FALSE, facet = TRUE, ncol = 1)
#'
#' # Custom colors for each series
#' col_vec <- c("#0fa3b1", "#07beb8", "#3dccc7", "#68d8d6", "#9ceaef")
#' trs_plot_rwl(rwl_data, color = c("tomato3", "navyblue", "forestgreen", "purple", "orange"))
#' trs_plot_rwl(rwl_data, color = col_vec, zscore = FALSE)
#'
#' # Highlight a single series, fading the rest with alpha
#' trs_plot_rwl(rwl_data, alpha = 0.3, highlight = colnames(rwl_data)[2])
#'
trs_plot_rwl <- function(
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
) {
  .data <- series <- value <- year <- series_label <- length_series <- year_first <- year_last <- NULL
  if (!is.data.frame(x)) {
    stop("rwl must be a data.frame")
  }

  if (ncol(x) == 0) {
    stop("rwl must have at least one column")
  }
  if (nrow(x) == 0) {
    stop("rwl must have at least one row")
  }
  if (!all(vapply(x, is.numeric, logical(1)))) {
    stop("All tree-ring series in 'x' must be numeric")
  }
  check_consecutive(x)

  # Remove class 'rwl' and therefore bypass dplR's
  # `[.rwl`/`subset.rwl` methods (dplR >= 1.8.0)
  class(x) <- "data.frame"

  if (!is.logical(zscore) || length(zscore) != 1 || is.na(zscore)) {
    stop("`zscore` must be a single non-missing logical value")
  }
  if (!is.logical(facet) || length(facet) != 1 || is.na(facet)) {
    stop("`facet` must be a single non-missing logical value")
  }
  if (
    facet &&
      (!is.numeric(ncol) ||
        length(ncol) != 1 ||
        !is.finite(ncol) ||
        ncol < 1 ||
        ncol != floor(ncol) ||
        ncol > .Machine$integer.max)
  ) {
    stop("`ncol` must be a single positive integer when `facet = TRUE`")
  }
  if (
    !is.null(color) &&
      (!is.character(color) ||
        length(color) == 0 ||
        anyNA(color) ||
        any(!nzchar(color)))
  ) {
    stop("`color` must be NULL or a non-empty character vector")
  }
  if (
    !is.numeric(alpha) ||
      length(alpha) != 1 ||
      !is.finite(alpha) ||
      alpha < 0 ||
      alpha > 1
  ) {
    stop("`alpha` must be a single finite number between 0 and 1")
  }
  if (
    !is.numeric(linewidth) ||
      length(linewidth) != 1 ||
      !is.finite(linewidth) ||
      linewidth <= 0
  ) {
    stop("`linewidth` must be a single positive finite number")
  }
  if (
    !is.character(scale_y) ||
      length(scale_y) != 1 ||
      is.na(scale_y) ||
      !scale_y %in% c("fixed", "free", "free_x", "free_y")
  ) {
    stop("`scale_y` must be one of 'fixed', 'free', 'free_x', or 'free_y'")
  }
  if (
    !is.null(highlight) &&
      (!is.character(highlight) ||
        length(highlight) == 0 ||
        anyNA(highlight) ||
        any(!nzchar(highlight)))
  ) {
    stop("`highlight` must be NULL or a non-empty character vector")
  }
  if (
    !is.character(highlight_color) ||
      length(highlight_color) != 1 ||
      is.na(highlight_color) ||
      !nzchar(highlight_color)
  ) {
    stop("`highlight_color` must be a single non-empty character value")
  }
  if (
    !is.numeric(highlight_linewidth) ||
      length(highlight_linewidth) != 1 ||
      !is.finite(highlight_linewidth) ||
      highlight_linewidth <= 0
  ) {
    stop("`highlight_linewidth` must be a single positive finite number")
  }

  # A NULL color defaults to a flat grey30, and is otherwise handled
  # identically to an explicit single color value from here on.
  if (is.null(color)) {
    color <- "grey30"
  }

  # Prepare the data
  rwl_plot <- trs_trim(x, rownames_to_years = TRUE)
  # Apply z-score transformation if requested
  if (zscore) {
    # Apply z-score to each series column (excluding year column)
    series_cols <- names(rwl_plot)[names(rwl_plot) != "year"]
    for (col in series_cols) {
      # Use `[.data.frame` for extra safety: if rwl_plot would carry class 'rwl', and
      # dplR (>= 1.8.0) registers a `[.rwl` method that auto-trims NA-only
      # edge rows on column-only selection, which would silently shorten
      # this single-column data.frame relative to rwl_plot.
      col_df <- `[.data.frame`(rwl_plot, col)
      rwl_plot[[col]] <- trs_zscore(col_df)[[1]]
    }
  }
  # Convert to long format for ggplot
  rwl_long <- tidyr::pivot_longer(
    rwl_plot,
    cols = -year,
    names_to = "series",
    values_to = "value"
  )
  # Remove NA values
  rwl_long <- rwl_long[!is.na(rwl_long$value), ]
  # Check color vector length if provided
  n_series <- length(unique(rwl_long$series))
  if (length(color) > 1) {
    if (length(color) != n_series) {
      stop(paste0(
        "Length of color vector (",
        length(color),
        ") must match number of series (",
        n_series,
        ")"
      ))
    }
  }
  # Create enhanced series labels for facets if needed
  if (facet) {
    series_info <- rwl_long |>
      dplyr::group_by(series) |>
      dplyr::summarise(
        year_first = min(year, na.rm = TRUE),
        year_last = max(year, na.rm = TRUE),
        length_series = dplyr::n(),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        series_label = paste0(
          series,
          ": ",
          year_first,
          " - ",
          year_last,
          " (n = ",
          length_series,
          ")"
        )
      )
    # Add the enhanced labels to the main data
    rwl_long <- rwl_long |>
      dplyr::left_join(
        series_info[, c("series", "series_label")],
        by = "series"
      )
  }
  # Calculate year range for x-axis
  years_min <- min(rwl_long$year, na.rm = TRUE)
  years_max <- max(rwl_long$year, na.rm = TRUE)
  # Create base plot
  plot <- ggplot2::ggplot(
    rwl_long,
    ggplot2::aes(x = year, y = value)
  )
  # Only build a separate "highlighted" layer if there is actually a
  # matching series to highlight.
  has_highlight <- !is.null(highlight) && any(rwl_long$series %in% highlight)
  other_data <- if (has_highlight) {
    subset(rwl_long, !series %in% highlight)
  } else {
    rwl_long
  }
  highlight_data <- if (has_highlight) {
    subset(rwl_long, series %in% highlight)
  } else {
    NULL
  }
  has_color_legend <- FALSE
  # Add lines based on faceting option and highlighting
  if (facet) {
    # For faceted plots, determine colors
    if (length(color) == 1) {
      # Single color specified for all facets, except highlighted series
      plot <- plot +
        ggplot2::geom_line(
          data = other_data,
          color = color,
          alpha = alpha,
          linewidth = linewidth
        )
      if (has_highlight) {
        plot <- plot +
          ggplot2::geom_line(
            data = highlight_data,
            color = highlight_color,
            linewidth = highlight_linewidth
          )
      }
      plot <- plot +
        ggplot2::facet_wrap(~series_label, ncol = ncol, scales = scale_y)
    } else {
      # Vector of colors - different color per facet, except highlighted series
      plot <- plot +
        ggplot2::geom_line(
          data = other_data,
          ggplot2::aes(color = series),
          alpha = alpha,
          linewidth = linewidth
        )
      if (has_highlight) {
        plot <- plot +
          ggplot2::geom_line(
            data = highlight_data,
            color = highlight_color,
            linewidth = highlight_linewidth
          )
      }
      plot <- plot +
        ggplot2::facet_wrap(~series_label, ncol = ncol, scales = scale_y) +
        ggplot2::scale_color_manual(values = color)
      has_color_legend <- TRUE
    }
  } else {
    # For overlaid plots
    if (length(color) == 1 && !has_highlight) {
      # Single color for all series, no highlighting: flat color, no legend
      # (matches the pre-existing behaviour for this case).
      plot <- plot +
        ggplot2::geom_line(
          data = other_data,
          ggplot2::aes(group = series),
          color = color,
          alpha = alpha,
          linewidth = linewidth
        )
    } else {
      # A vector of per-series colors, or a single color combined with a
      # highlight.
      color_vec <- if (length(color) == 1) rep(color, n_series) else color
      all_levels <- sort(unique(rwl_long$series))
      values <- stats::setNames(color_vec, all_levels)
      if (has_highlight) {
        values[names(values) %in% highlight] <- highlight_color
      }
      plot <- plot +
        ggplot2::geom_line(
          data = other_data,
          ggplot2::aes(color = series),
          alpha = alpha,
          linewidth = linewidth
        )
      if (has_highlight) {
        plot <- plot +
          ggplot2::geom_line(
            data = highlight_data,
            ggplot2::aes(color = series),
            linewidth = highlight_linewidth
          )
      }
      plot <- plot + ggplot2::scale_color_manual(values = values)
      has_color_legend <- TRUE
    }
  }
  # Apply theme and formatting
  plot <- plot +
    ggplot2::theme_minimal() +
    ggplot2::scale_x_continuous(
      breaks = seq(
        plyr::round_any(years_min, 10, f = floor),
        plyr::round_any(years_max, 10, f = ceiling),
        by = 10
      )
    ) +
    ggplot2::ylab(if (zscore) "z-score\n" else "ring width\n") +
    ggplot2::xlab("year") +
    ggplot2::theme(strip.text.x = ggplot2::element_text(hjust = 0)) +
    ggplot2::theme(legend.position = "none")
  if (has_color_legend) {
    plot <- plot + ggplot2::labs(color = "")
  }
  # Adjust legend position for non-faceted plots
  if (!facet) {
    plot <- plot + ggplot2::theme(legend.position = "right")
  }
  return(plot)
}

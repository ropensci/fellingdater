#' Remove series from a data frame of tree-ring series
#'
#' Removes one or more tree-ring series (columns) from a data frame. The `"rwl"`
#' class is optional.
#'
#' @param x A `data.frame` with tree-ring series in numeric columns. Row names
#'   must be numeric and represent calendar years. The `"rwl"` class is optional.
#' @param series A non-empty character vector specifying the names of the series
#'   (columns) to remove.
#' @param trim Logical. If `TRUE`, leading and trailing all-NA rows are removed using `trs_trim()`.
#'
#' @return A `data.frame` with the specified series removed. If `trim = TRUE`,
#'   leading and trailing all-NA rows are removed. Removing all series is an error.
#'
#' @examples
#' rwl <- trs_pseudo_rwl(n_series = 3, series_length = 60, end_date = 2000)
#' trs_remove(rwl, series = "trs_1", trim = TRUE)
#' trs_remove(rwl, series = c("trs_1", "trs_3"))
#'
#' @export
trs_remove <- function(x, series, trim = FALSE) {
     # Input validation
     if (!is.data.frame(x)) {
          stop("Input must be a data.frame.")
     }

     if (!is.character(series) || length(series) == 0) {
          stop("`series` must be a non-empty character vector.")
     }

     if (!is.logical(trim) || length(trim) != 1) {
          stop("`trim` must be a single logical value.")
     }

     # Check if all requested series exist
     missing_series <- series[!series %in% names(x)]
     if (length(missing_series) > 0) {
          if (length(missing_series) == 1) {
               stop(paste(
                    "Series",
                    shQuote(missing_series),
                    "not found in dataframe."
               ))
          } else {
               stop(paste(
                    "Series",
                    paste(shQuote(missing_series), collapse = ", "),
                    "not found in dataframe."
               ))
          }
     }

     # Check if removing all columns
     remaining_cols <- setdiff(names(x), series)
     if (length(remaining_cols) == 0) {
          stop("This would create an empty data.frame.")
     }

     original_class <- class(x)
     if (inherits(x, "rwl")) {
          # Bypass dplR's `[.rwl` method (dplR >= 1.8.0).
          class(x) <- setdiff(class(x), "rwl")
     }

     # Remove specified series
     z <- x[, !names(x) %in% series, drop = FALSE]

     # Trim remaining series if requested
     if (trim) {
          z <- trs_trim(z)
     }

     class(z) <- original_class
     return(z)
}

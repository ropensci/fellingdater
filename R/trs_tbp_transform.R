#' Pre-transform tree-ring series using Baillie & Pilcher method
#'
#' Applies a 5-year centered moving average and computes the log index:
#' \code{log(100 * value / MA5)}. Two rings are mirrored at both ends of each
#' series to maintain a constant window size and avoid NA values.
#'
#' @param x A rwl-style data frame.
#'
#' @return A data frame of log-transformed index values.
#'
#' @details
#' Missing rings recorded as zero are treated as NA: they have no defined
#' logarithm and are left out of the moving average.
#'
#' @examples
#' # Create sample data,
#' trs <- trs_pseudo_rwl(n_series = 5, series_length = 100, end_date = c(2020, 2025))
#' transformed <- trs_tbp_transform(trs)
#' head(transformed, 10)
#'
#' @export
trs_tbp_transform <- function(x) {
     stopifnot(is.data.frame(x), all(sapply(x, is.numeric)))

     mov_av_tbp <- function(series, w = 5) {
          # Restrict to the span of the series itself, so that the result does not
          # depend on the span of the other series in the data frame
          measured <- which(!is.na(series))
          result <- rep(NA_real_, length(series))
          if (length(measured) < 3) {
               return(result)
          } # Handle very short series
          span <- min(measured):max(measured)
          x <- series[span]
          n <- length(x)

          # Mirror padding: reflect 2 values at each edge
          # For a 5-point window, we need 2 extra points on each side
          pad_size <- floor(w / 2)

          # Create mirrored series
          # Left mirror: reverse order of first pad_size+1 values, exclude the boundary
          left_mirror <- rev(x[2:(pad_size + 1)])
          # Right mirror: reverse order of last pad_size+1 values, exclude the boundary
          right_mirror <- rev(x[(n - pad_size):(n - 1)])

          # Combine: mirrored_left + original + mirrored_right
          x_padded <- c(left_mirror, x, right_mirror)

          # Apply standard 5-point moving average to padded series
          k <- rep(1, w)
          not_na <- as.numeric(!is.na(x_padded))
          x_filled <- x_padded
          x_filled[is.na(x_padded)] <- 0
          sum_x <- as.numeric(stats::filter(x_filled, k, sides = 2))
          count_x <- as.numeric(stats::filter(not_na, k, sides = 2))
          result_padded <- sum_x / count_x
          result_padded[count_x == 0] <- NA

          # Extract the original length portion (remove padding)
          result[span] <- result_padded[(pad_size + 1):(pad_size + n)]

          return(result)
     }

     widths <- as.matrix(x)
     widths[widths <= 0] <- NA
     ma <- apply(widths, 2, mov_av_tbp)
     log_trans <- log(100 * widths / ma)
     rownames(log_trans) <- rownames(x)
     return(data.frame(log_trans))
}

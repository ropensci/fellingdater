# Internal functions behind trs_crossdate(): slide one test series along all
# references, and turn the resulting counts and correlations into crossdating
# statistics. The statistics follow trs_tSt(), trs_tbp(), trs_tho() and trs_pv(),
# which work on one position at a time; the tests compare both.

#' Matrices needed for crossdating: ring widths, both transformations, and the
#' sign of the year-to-year change
#' @noRd
crossdate_input <- function(df) {
     widths <- as.matrix(df)
     sets <- list(
          raw = widths,
          tbp = as.matrix(trs_tbp_transform(df)),
          tho = as.matrix(trs_tho_transform(df)),
          sign = rbind(NA_real_, sign(diff(widths)))
     )
     lapply(sets, function(set) {
          storage.mode(set) <- "double"
          unname(set)
     })
}

#' Crossdating statistics from the counts and correlations of slide_series()
#' @noRd
crossdate_statistics <- function(win) {
     # Student's t; (nearly) perfect correlations give an infinite t-value
     t_value <- function(r, df, perfect) {
          t <- rep(NA_real_, length(r))
          ok <- !is.na(r) & df > 0
          t[ok] <- round(r[ok] * sqrt(df[ok]) / sqrt(1 - r[ok]^2), 2)
          infinite <- ok & abs(r) >= perfect
          t[infinite] <- sign(r[infinite]) * Inf
          t
     }
     # For t_BP and t_Ho, negative and undefined correlations are set to zero
     no_negative <- function(r) {
          r[is.na(r) | r < 0] <- 0
          r
     }
     # Gaps can leave too few year-to-year changes for GLK and SGC
     n_sign <- ifelse(win$n_sign >= 2, win$n_sign, NA)
     p_value <- function(agreement) {
          s <- 1 / (2 * sqrt(n_sign + 1))
          pmin(1, 2 * (1 - stats::pnorm((agreement - 0.5) / s)))
     }

     sgc <- win$n_same / n_sign
     ssgc <- win$n_semi / n_sign
     n_opposite <- n_sign - win$n_same - win$n_semi
     glk <- 1 - (win$n_semi + 2 * n_opposite) / (2 * n_sign)

     data.frame(
          r_pearson = win$r_raw,
          t_St = t_value(win$r_raw, win$overlap - 2, 0.99999),
          t_BP = t_value(no_negative(win$r_tbp), win$n_tbp - 4 - 2, 0.99999),
          # n_tho counts growth ratios: one fewer than the number of years
          t_Ho = t_value(no_negative(win$r_tho), win$n_tho + 1 - 3, 0.999999),
          sgc = round(sgc * 100, 1),
          ssgc = round(ssgc * 100, 1),
          sgc_p = p_value(sgc),
          glk = round(glk * 100, 1),
          glk_p = p_value(glk)
     )
}

#' Slide one test series along all references
#'
#' @param x List with the `raw`, `tbp`, `tho` and `sign` vectors of one series.
#' @param y List with the matching matrices of the references.
#' @param shifts First and last shift to test; ring p of x is compared with ring
#'   p + shift of y.
#' @param min_overlap Minimum number of common years.
#'
#' @return A list of vectors with one element per reference and shift that reach
#'   `min_overlap`: number of common values and correlation per type of data, and
#'   the number of (semi-)synchronous growth changes.
#' @noRd
slide_series <- function(x, y, shifts, min_overlap) {
     measured <- which(!is.na(x$raw))
     if (length(measured) < min_overlap) {
          return(empty_windows())
     }
     from <- min(measured)
     to <- max(measured)
     n_years <- nrow(y$raw)

     # Correlations follow from sums of products. Those are matrix products once
     # missing values are set to zero and counted in a separate 0/1 matrix.
     prepare <- function(set) {
          present <- !is.na(set)
          # centring does not affect correlations but limits rounding errors; the
          # median is not affected by a single extreme value
          centre <- apply(set, 2, stats::median, na.rm = TRUE)
          centre[!is.finite(centre)] <- 0
          value <- sweep(set, 2, centre)
          value[!present] <- 0
          list(present = present + 0, value = value, square = value^2)
     }
     types <- c("raw", "tbp", "tho")
     x_prep <- lapply(x[types], function(v) prepare(matrix(v[from:to])))
     y_prep <- lapply(y[types], prepare)
     x_sign <- sign_products(matrix(x$sign[from:to]))
     y_sign <- sign_products(y$sign)

     shift_range <- c(
          max(shifts[1], min_overlap - to),
          min(shifts[2], n_years - min_overlap + 1 - from)
     )
     if (shift_range[1] > shift_range[2]) {
          return(empty_windows())
     }

     y_present <- !is.na(y$raw)
     y_from <- max.col(t(y_present), "first")
     y_to <- n_years + 1 - max.col(t(y_present[n_years:1, , drop = FALSE]), "first")

     per_shift <- lapply(shift_range[1]:shift_range[2], function(shift) {
          rows_y <- max(1, from + shift):min(n_years, to + shift)
          rows_x <- rows_y - shift - from + 1

          # skip references whose span does not reach the minimum overlap
          span <- pmin(y_to, to + shift) - pmax(y_from, from + shift) + 1
          near <- which(span >= min_overlap)
          if (length(near) == 0) {
               return(NULL)
          }
          common <- crossprod(
               x_prep$raw$present[rows_x, , drop = FALSE],
               y_prep$raw$present[rows_y, near, drop = FALSE]
          )
          keep <- near[common >= min_overlap]
          if (length(keep) == 0) {
               return(NULL)
          }
          sgn <- count_signs(x_sign, y_sign, rows_x, rows_y, keep)
          cors <- lapply(types, function(type) {
               correlate(x_prep[[type]], y_prep[[type]], rows_x, rows_y, keep)
          })
          list(
               ref = keep,
               shift = rep(shift, length(keep)),
               overlap = cors[[1]]$n,
               r_raw = cors[[1]]$r,
               n_tbp = cors[[2]]$n,
               r_tbp = cors[[2]]$r,
               n_tho = cors[[3]]$n,
               r_tho = cors[[3]]$r,
               n_sign = sgn$n,
               n_same = sgn$same,
               n_semi = sgn$semi
          )
     })
     lapply(
          stats::setNames(nm = names(empty_windows())),
          function(column) unlist(lapply(per_shift, `[[`, column))
     )
}

#' @noRd
empty_windows <- function() {
     list(
          ref = integer(), shift = integer(), overlap = integer(),
          r_raw = numeric(), n_tbp = integer(), r_tbp = numeric(),
          n_tho = integer(), r_tho = numeric(), n_sign = integer(),
          n_same = integer(), n_semi = integer()
     )
}

#' Pearson correlation of one series with columns `keep` of y, over a window
#' @noRd
correlate <- function(x, y, rows_x, rows_y, keep) {
     xp <- x$present[rows_x, 1]
     xv <- x$value[rows_x, 1]
     xs <- x$square[rows_x, 1]
     yp <- y$present[rows_y, keep, drop = FALSE]
     yv <- y$value[rows_y, keep, drop = FALSE]

     n <- drop(xp %*% yp)
     sum_x <- drop(xv %*% yp)
     sum_y <- drop(xp %*% yv)
     sum_xx <- drop(xs %*% yp)
     sum_yy <- drop(xp %*% y$square[rows_y, keep, drop = FALSE])
     ss_x <- sum_xx - sum_x^2 / n
     ss_y <- sum_yy - sum_y^2 / n
     # no variation: what remains of the sum of squares is rounding error
     ss_x[ss_x <= 1e-12 * sum_xx] <- NA
     ss_y[ss_y <= 1e-12 * sum_yy] <- NA
     r <- (drop(xv %*% yv) - sum_x * sum_y / n) / sqrt(ss_x * ss_y)
     list(n = as.integer(n), r = pmin(1, pmax(-1, r)))
}

#' 0/1 matrices of rising, falling and equal growth
#' @noRd
sign_products <- function(sgn) {
     is_true <- function(m) (!is.na(m) & m) + 0
     list(up = is_true(sgn > 0), down = is_true(sgn < 0), flat = is_true(sgn == 0))
}

#' Number of (semi-)synchronous growth changes with columns `keep` of y, over a
#' window
#' @noRd
count_signs <- function(x, y, rows_x, rows_y, keep) {
     x <- vapply(x, function(m) m[rows_x, 1], numeric(length(rows_x)))
     dim(x) <- c(length(rows_x), 3)
     up <- crossprod(x, y$up[rows_y, keep, drop = FALSE])
     down <- crossprod(x, y$down[rows_y, keep, drop = FALSE])
     flat <- crossprod(x, y$flat[rows_y, keep, drop = FALSE])
     list(
          n = as.integer(colSums(up + down + flat)),
          same = as.integer(up[1, ] + down[2, ] + flat[3, ]),
          semi = as.integer(up[3, ] + down[3, ] + flat[1, ] + flat[2, ])
     )
}

#' Sliding window crossdating analysis using multiple statistical methods
#'
#' This function performs crossdating analysis using a sliding window with
#' multiple statistical methods: Parallel Variation (GLK/SGC), Baillie & Pilcher
#' t-values, Hollstein t-values, and standard Pearson correlation t-values. It tests series
#' at different temporal lags to find a potential date positions.
#'
#' @param x A data frame of test tree-ring series in `rwl` format (years as rownames,
#'   series as columns). All columns must be numeric.
#' @param y A data frame of reference tree-ring series in `rwl` format. If `NULL`,
#'   uses `x` for self-comparison. Default is `NULL`.
#' @param min_overlap Integer. Minimum number of overlapping years required between
#'   series pairs to compute statistics. Must be >= 3. Default is 30.
#' @param sliding Logical. If `TRUE`, performs sliding window analysis testing
#'   multiple temporal lags. If `FALSE`, tests only at lag 0 (contemporary positioning).
#'   Default is `TRUE`.
#' @param top_n Integer or NULL. If specified, returns only the top `n` matches
#'   per test series, ranked by the statistic given in `rank_by`. Requires
#'   `rank_by` to be specified. Default is `NULL`.
#' @param rank_by Character or NULL. Statistic to rank by when sorting results per
#'   test series. If `NULL`, no additional sorting is applied beyond default ordering.
#'   Options are "r_pearson", "t_St", "t_BP", "t_Ho", "sgc", "ssgc", "glk".
#'   Default is `NULL`.
#' @param pb Logical. If `TRUE` (default), displays a progress bar that advances
#'   per test series.
#'   Set to `FALSE` to suppress progress bar output, useful when calling the function
#'   programmatically or in non-interactive sessions.
#'
#' @return A data frame with crossdating results containing the following columns:
#' \describe{
#'   \item{series}{Name of the test series from x}
#'   \item{length}{Length of the test series}
#'   \item{first}{Date of the first ring at the particular lag position}
#'   \item{last}{Date of the last ring at the particular lag position}
#'   \item{reference}{Name of the reference series}
#'   \item{ref_first}{Date of the first ring in the reference series}
#'   \item{ref_last}{Date of the last ring in the reference series}
#'   \item{overlap}{Number of overlapping years between series and reference}
#'   \item{r_pearson}{Pearson correlation coefficient}
#'   \item{t_St}{Student's t-statistic}
#'   \item{t_BP}{Baillie & Pilcher t-statistic}
#'   \item{t_Ho}{Hollstein t-statistic}
#'   \item{sgc}{Synchronous Growth Change (SGC) statistic}
#'   \item{ssgc}{Semi-SGC statistic}
#'   \item{sgc_p}{SGC p-value}
#'   \item{glk}{Gleichläufigkeit (GLK) statistic}
#'   \item{glk_p}{GLK p-value}
#' }
#' If no position reaches `min_overlap`, a data frame without rows is returned, with
#' a warning.
#'
#' @details
#' This function implements sliding window crossdating, a fundamental technique in
#' dendrochronology for dating wood samples of unknown age. The process involves:
#'
#' \enumerate{
#'   \item Determining the range of possible lags based on series overlap
#'   \item For each lag, shifting the test series temporally
#'   \item Computing all crossdating statistics
#'   \item Returning results for each tested position
#' }
#'
#' The sliding window approach allows identification of the temporal position where
#' test and reference series show maximum similarity, which indicates the most
#' likely dating for the test series.
#'
#' **Statistical Methods:**
#' \itemize{
#'   \item t_BP: t-values according to the Baillie & Pilcher (1973) algorithm
#'   \item t_Ho: t-values according to the Hollstein (1980) algorithm
#'   \item sgc, sgc_p: synchronous growth change and associated significance level (Visser 2020)
#'   \item ssgc: semi-synchronous growth change (Visser 2020)
#'   \item glk, glk_p: 'Gleichläufigkeit' or 'percentage of parallel variation'
#'   (Buras & Wilmking 2015; Eckstein & Bauch 1969; Huber 1942), and
#'   significance level (p-value) associated with the glk-value (Jansma 1995)
#'   \item r_pearson: the Pearson's correlation coefficient
#'   \item t_St: Student's t-value
#' }
#'
#' **Sorting and Filtering:**
#' \itemize{
#'   \item If `rank_by = NULL`: Results are returned with default ordering (series, reference, first)
#'   \item If `rank_by` is specified: Results are sorted per test series by the chosen statistic (high to low)
#'   \item If `top_n` is specified: Only the top n matches per test series are returned (after optional sorting)
#' }
#'
#' @examples
#' \dontrun{
#' # Create sample data
#' rwl_test <- trs_pseudo_rwl(n_series = 2, series_length = 80, end_date = 1950)
#' rwl_ref <- trs_pseudo_rwl(n_series = 3, series_length = 150, end_date = 2000)
#'
#' # Full sliding window analysis with default ordering
#' result <- trs_crossdate(rwl_test, rwl_ref, min_overlap = 30)
#'
#' # Sort by Hollstein t-values
#' result_sorted <- trs_crossdate(rwl_test, rwl_ref, min_overlap = 30, rank_by = "t_Ho")
#'
#' # Contemporary positioning only
#' contemp <- trs_crossdate(rwl_test, rwl_ref, sliding = FALSE)
#'
#' # Self-comparison for quality control
#' self_check <- trs_crossdate(rwl_ref, sliding = FALSE)
#'
#' # Get top 3 matches per series ranked by Hollstein t-values
#' top_matches <- trs_crossdate(rwl_test, rwl_ref, top_n = 3, rank_by = "t_Ho")
#' }
#'
#' @references
#'   - Baillie, M.G.L., Pilcher, J.R. (1973) A simple crossdating program for
#' tree-ring research. _Tree-Ring Bulletin_ **33**, 7–14.
#' <http://hdl.handle.net/10150/260029>
#'
#'   - Buras, A. and Wilmking, M. (2015) Correcting the calculation of
#' Gleichläufigkeit, _Dendrochronologia_ **34**, 29-30.
#' <https://doi.org/10.1016/j.dendro.2015.03.003>
#'
#'   - Eckstein, D. and Bauch, J. (1969) Beitrag zur Rationalisierung eines
#' dendrochronologischen Verfahrens und zur Analyse seiner Aussagesicherheit.
#' _Forstwissenschaftliches Centralblatt_, **88**(1), 230-250.
#'
#'   - Huber, B. (1943) Über die Sicherheit jahrringchronologischer Datierung.
#' _Holz als Roh- und Werkstoff_ **6**, 263-268.
#' <https://doi.org/10.1007/BF02603303>
#'
#'   - Hollstein E. (1980) Mitteleuropäische Eichenchronologie. Trierer
#' dendrochronologische Forschungen zur Archäologie und Kunstgeschichte, Trierer
#' Grabungen und Forschungen **11**, Mainz am Rhein.
#'
#'   - Jansma, E. (1995) RemembeRINGs; The development and application of local
#' and regional tree-ring chronologies of oak for the purposes of archaeological
#' and historical research in the Netherlands, Nederlandse Archeologische
#' Rapporten **19**, Rijksdienst voor het Oudheidkundig Bodemonderzoek,
#' Amersfoort. <https://dspace.library.uu.nl/handle/1874/45149>
#'
#'   - Schweingruber, F. H. (1988) Tree rings: basics and applications of
#' dendrochronology, Kluwer Academic Publishers, Dordrecht, Netherlands, 276 p.
#'
#'   - Visser, R.M. (2020) On the similarity of tree-ring patterns: Assessing
#' the influence of semi-synchronous growth changes on the Gleichläufigkeit for
#' big tree-ring data sets, _Archaeometry_ **63**, 204-215.
#' <https://doi.org/10.1111/arcm.12600>
#'
#' @seealso \code{\link{trs_pv}}, \code{\link{trs_tbp}}, \code{\link{trs_tho}}
#'
#' @importFrom utils txtProgressBar setTxtProgressBar head
#'
#' @export
trs_crossdate <- function(
     x,
     y = NULL,
     min_overlap = 30,
     sliding = TRUE,
     top_n = NULL,
     rank_by = NULL,
     pb = TRUE
) {
     # Input validation
     stopifnot(is.data.frame(x))
     if (is.null(y)) {
          y <- x
     }
     stopifnot(is.data.frame(y))
     if (nrow(x) == 0 || ncol(x) == 0) {
          stop("'x' cannot be empty")
     }
     if (!all(sapply(x, is.numeric))) {
          stop("All columns in 'x' must be numeric")
     }

     x <- trs_trim(x)
     y <- trs_trim(y)

     # Series without measurements have no position to report
     x[colSums(!is.na(x)) == 0] <- NULL
     y[colSums(!is.na(y)) == 0] <- NULL

     # Ensure row names are interpretable as years and in consecutive order
     check_consecutive(x)
     check_consecutive(y)

     if (!is.numeric(min_overlap) || min_overlap < 3 || min_overlap %% 1 != 0) {
          stop("'min_overlap' should be a single integer >= 3")
     }

     if (!is.logical(sliding)) {
          stop("'sliding' must be a logical value (TRUE/FALSE)")
     }

     if (!is.null(top_n) && !is.numeric(top_n)) {
          stop("'top_n' must be a positive integer")
     }
     if (!is.null(top_n) && (top_n < 1 || top_n != as.integer(top_n))) {
          stop("'top_n' must be a positive integer")
     }
     if (!is.null(top_n) && is.null(rank_by)) {
          stop("'top_n' requires 'rank_by' to be specified")
     }

     # Validate rank_by parameter
     valid_rank_by <- c(
          "r_pearson",
          "t_St",
          "t_BP",
          "t_Ho",
          "sgc",
          "ssgc",
          "glk"
     )
     if (!is.null(rank_by) && !rank_by %in% valid_rank_by) {
          stop(
               "'rank_by' must be NULL or one of: ",
               paste(valid_rank_by, collapse = ", ")
          )
     }

     x_years <- as.integer(rownames(x))
     y_years <- as.integer(rownames(y))

     # Length, first and last measured year per series, by column position because
     # series names are not necessarily unique
     series_span <- function(df, years) {
          ring_years <- lapply(df, function(series) years[!is.na(series)])
          list(
               length = lengths(ring_years, use.names = FALSE),
               first = vapply(ring_years, min, integer(1), USE.NAMES = FALSE),
               last = vapply(ring_years, max, integer(1), USE.NAMES = FALSE)
          )
     }
     x_stats <- series_span(x, x_years)
     y_stats <- series_span(y, y_years)

     # Pre-transform full series, so that values at the edge of an overlap can use
     # rings outside that overlap
     x_sets <- crossdate_input(x)
     y_sets <- crossdate_input(y)

     # A lag is the number of years added to x. In matrix terms, ring p of x is
     # compared with ring p + shift of y.
     shift_at_lag_0 <- x_years[1] - y_years[1]
     shifts <- if (sliding) {
          c(-nrow(x), nrow(y))
     } else {
          c(shift_at_lag_0, shift_at_lag_0)
     }

     if (pb) {
          pbar <- utils::txtProgressBar(max = ncol(x), style = 3, char = "=")
     }

     # Slide each test series along all references
     windows <- lapply(seq_len(ncol(x)), function(i) {
          win <- slide_series(
               lapply(x_sets, function(set) set[, i]),
               y_sets,
               shifts = shifts,
               min_overlap = min_overlap
          )
          win$series <- rep(i, length(win$ref))
          if (pb) {
               utils::setTxtProgressBar(pbar, i)
          }
          win
     })
     windows <- lapply(
          stats::setNames(nm = names(windows[[1]])),
          function(column) unlist(lapply(windows, `[[`, column))
     )

     if (pb) {
          close(pbar)
          cat("\nProcessing crossdate results...\n")
     }

     if (length(windows$ref) > 0) {
          i <- windows$series
          j <- windows$ref
          lag <- windows$shift - shift_at_lag_0

          results_df <- data.frame(
               series = colnames(x)[i],
               length = x_stats$length[i],
               first = x_stats$first[i] + lag,
               last = x_stats$last[i] + lag,
               reference = colnames(y)[j],
               ref_first = y_stats$first[j],
               ref_last = y_stats$last[j],
               overlap = windows$overlap,
               crossdate_statistics(windows),
               stringsAsFactors = FALSE
          )

          # Apply default sorting (by series, reference, first)
          # (sorting factors is much faster than sorting character vectors; lag, j
          # and i order the rows of series that share a name)
          ord_idx <- with(
               results_df,
               order(factor(series), factor(reference), first, lag, j, i)
          )
          results_df <- results_df[ord_idx, ]
          rownames(results_df) <- NULL

          # Apply optional sorting by rank_by
          if (!is.null(rank_by)) {
               results_df <- do.call(
                    rbind,
                    lapply(
                         split(results_df, results_df$series),
                         function(group) {
                              valid_rows <- !is.na(group[[rank_by]])
                              if (sum(valid_rows) == 0) {
                                   return(group)
                              }

                              group_valid <- group[valid_rows, , drop = FALSE]
                              group_invalid <- group[
                                   !valid_rows,
                                   ,
                                   drop = FALSE
                              ]
                              ord <- order(-group_valid[[rank_by]])
                              rbind(
                                   group_valid[ord, , drop = FALSE],
                                   group_invalid
                              )
                         }
                    )
               )
               rownames(results_df) <- NULL
          }

          # Apply top_n filtering independently of rank_by
          if (!is.null(top_n)) {
               results_df <- do.call(
                    rbind,
                    lapply(
                         split(results_df, results_df$series),
                         function(group) {
                              utils::head(group, n = top_n)
                         }
                    )
               )
               rownames(results_df) <- NULL
          }
     } else {
          warning(
               "No series in 'x' overlaps a reference in 'y' by at least `min_overlap` years."
          )
          results_df <- data.frame(
               series = character(),
               length = integer(),
               first = integer(),
               last = integer(),
               reference = character(),
               ref_first = integer(),
               ref_last = integer(),
               overlap = integer(),
               r_pearson = numeric(),
               t_St = numeric(),
               t_BP = numeric(),
               t_Ho = numeric(),
               sgc = numeric(),
               ssgc = numeric(),
               sgc_p = numeric(),
               glk = numeric(),
               glk_p = numeric()
          )
     }

     return(results_df)
}

#' Plot function for the output of [sw_interval()]
#'
#' Returns a ggplot-style graph of the probability density function for the
#' felling date range, as computed by [sw_interval()].
#'
#' @param x Output of [sw_interval()] with `hdi = FALSE`.
#' @param area_fill Fill color for the area under fitted distribution.
#' @param line_color Line color for the fitted distribution.
#' @param alpha A `numeric` between 0 and 1, controlling the transparency of
#'   the shaded areas under the curve (default = 0.3).
#'
#' @return  A ggplot-style graph, with calendar years on the X-axis and the
#' probability (p) on the Y-axis. The highest posterior density interval
#' (HDI) is shown as a shaded area and a horizontal segment along the X-axis,
#' with the median of the felling date distribution marked as a point.
#' @examples
#' tmp <- sw_interval(
#'      n_sapwood = 10,
#'      last = 1000,
#'      hdi = FALSE,
#'      cred_mass = .95,
#'      sw_data = "Hollstein_1980",
#'      densfun = "lognormal",
#'      plot = FALSE
#' )
#' sw_interval_plot(tmp, area_fill = "forestgreen", line_color = "forestgreen")
#'
#' @export
#'
sw_interval_plot <-
     function(x, area_fill = "tomato3", line_color = "tomato3", alpha = 0.3) {
          # input validation
          if (
               !is.data.frame(x) ||
                    !all(c("year", "n_sapwood", "p") %in% names(x))
          ) {
               stop(
                    "Input must be a data.frame as returned by sw_interval(hdi = FALSE)"
               )
          }
          # to avoid notes in CMD check
          year <- NULL

          # extract attributes
          sw_data_p <- attributes(x)$sapwood_data
          densfun_p <- attributes(x)$model
          hdi_p <- attributes(x)$hdi
          cred_mass_p <- attributes(x)$cred_mass

          p_model <- sw_model(
               sw_data = sw_data_p,
               densfun = densfun_p,
               cred_mass = cred_mass_p,
               plot = FALSE
          )$sapwood_model

          # Merge: only preserve year from observed data (x)
          df <- merge(p_model, x, by = "n_sapwood", all = TRUE)
          colnames(df)[colnames(df) == "p.x"] <- "p_model"
          colnames(df)[colnames(df) == "p.y"] <- "p_obs"

          # Recover or recompute year column if necessary
          if (!"year" %in% colnames(df) || any(is.na(df$year))) {
               last_year <- max(x$year, na.rm = TRUE)
               df$year <- seq(last_year - nrow(df) + 1, last_year, by = 1)
          }

          max_p <- max(df$p_model, na.rm = TRUE)
          lower_hdi <- hdi_p[[1]]
          upper_hdi <- hdi_p[[2]]
          median_year <- attributes(x)$median_year

          # Prepare subset of data for HDI fill
          df_hdi <- df[df$year >= lower_hdi & df$year <= upper_hdi, ]

          last_ring <- min(x$year, na.rm = TRUE)
          ns <- min(x$n_sapwood)
          # filter NA values to avoid warnings
          df <- df[!is.na(df$p_model) & !is.na(df$year), ]
          df_from_last <- df[df$year >= min(x$year, na.rm = TRUE), ]
          df_to_last <- df[df$year <= min(x$year, na.rm = TRUE), ]

          p <- ggplot2::ggplot(data = df) +
               ggplot2::geom_line(
                    ggplot2::aes(x = year, y = p_model),
                    color = "grey60",
                    linewidth = 0.5
               ) +
               ggplot2::geom_area(
                    data = df_hdi,
                    ggplot2::aes(
                         x = year,
                         y = p_model
                    ),
                    fill = area_fill,
                    color = line_color,
                    alpha = alpha,
                    linewidth = 1
               ) +
               ggplot2::geom_area(
                    data = df_to_last,
                    ggplot2::aes(x = year, y = p_model),
                    fill = "grey85",
                    alpha = alpha
               ) +
               ggplot2::geom_line(
                    data = df_from_last,
                    ggplot2::aes(x = year, y = p_model),
                    color = line_color,
                    linewidth = 1
               ) +
               ggplot2::annotate(
                    "segment",
                    x = lower_hdi,
                    xend = upper_hdi,
                    y = 0,
                    yend = 0,
                    linewidth = 0.8
               ) +
               ggplot2::annotate(
                    #sapwood rings
                    "segment",
                    x = last_ring - ns + 1,
                    xend = last_ring,
                    y = 0,
                    yend = 0,
                    linewidth = 1,
                    color = "grey70"
               ) +
               ggplot2::annotate(
                    # median
                    "point",
                    x = median_year,
                    y = 0,
                    shape = 16,
                    size = 2
               ) +
               ggplot2::annotate(
                    # last ring
                    "point",
                    x = min(x$year, na.rm = TRUE),
                    y = -0.01 * max_p,
                    shape = 25,
                    size = 2,
                    color = "black",
                    fill = "black"
               ) +
               ggplot2::annotate(
                    "text",
                    x = max(df$year, na.rm = TRUE),
                    y = max_p,
                    label = paste0(
                         "date last ring: ",
                         min(x$year, na.rm = TRUE),
                         "\nsapwood rings: ",
                         min(x$n_sapwood),
                         "\nmodel: ",
                         sw_data_p,
                         "\nfit: ",
                         densfun_p,
                         "\nmedian: ",
                         median_year,
                         "\nhdi (",
                         round(100 * cred_mass_p),
                         "%): [",
                         lower_hdi,
                         " : ",
                         upper_hdi,
                         "]"
                    ),
                    hjust = 1,
                    vjust = 1
               ) +
               ggplot2::theme_minimal() +
               ggplot2::scale_x_continuous(
                    limits = c(
                         floor(min(df$year, na.rm = TRUE) / 10) * 10,
                         ceiling(max(df$year, na.rm = TRUE) / 10) * 10
                    ),
                    breaks = seq(
                         floor(min(df$year, na.rm = TRUE) / 10) * 10,
                         ceiling(max(df$year, na.rm = TRUE) / 10) * 10,
                         10
                    )
               ) +
               ggplot2::scale_y_continuous(
                    limits = c(-0.03 * max_p, 1.05 * max_p),
                    expand = c(0, 0)
               ) +
               ggplot2::ylab("p") +
               ggplot2::xlab("calendar year")

          if (exists("theme_fdr", mode = "function")) {
               p <- p + theme_fdr()
          }

          suppressWarnings(p)
     }

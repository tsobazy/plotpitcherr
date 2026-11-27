#' Plot pitch locations over the strike zone
#'
#' Draws pitch locations with the rulebook zone as a dashed box and home plate
#' beneath it, from the catcher's perspective.
#'
#' @param data A data frame of pitches.
#' @param x,y Bare column names for plate location. Default `PlateLocSide` and
#'   `PlateLocHeight`.
#' @param colour Bare column name to colour by, typically pitch type.
#' @param density Draw a density surface instead of points.
#' @param throws `"Left"`, `"Right"`, or `NULL` to read `PitcherThrows` from
#'   the data. Sets the x axis label: arm side and glove side swap with the
#'   hand, and an unknown hand is labelled by the bases instead.
#' @param title,subtitle Plot labels.
#' @return A ggplot object.
#' @export
#' @examples
#' set.seed(1)
#' d <- data.frame(
#'   PlateLocSide = rnorm(200, 0, 0.7),
#'   PlateLocHeight = rnorm(200, 2.4, 0.8)
#' )
#' plot_strikezone(d)
plot_strikezone <- function(data,
                            x = PlateLocSide,
                            y = PlateLocHeight,
                            colour = NULL,
                            density = FALSE,
                            throws = NULL,
                            title = NULL,
                            subtitle = NULL) {
  colour_q <- rlang::enquo(colour)
  throws <- resolve_throws(throws, data)

  p <- ggplot2::ggplot(data, ggplot2::aes({{ x }}, {{ y }}))

  if (density) {
    p <- p +
      ggplot2::stat_density_2d(
        ggplot2::aes(fill = ggplot2::after_stat(.data$ndensity)),
        geom = "raster", contour = FALSE, n = 200
      ) +
      ggplot2::scale_fill_gradientn(
        colours = c("transparent", "#c6dbef", "#6baed6", "#2171b5", "#cb181d", "#67000d"),
        values = c(0, 0.05, 0.20, 0.45, 0.75, 1),
        na.value = "transparent", name = "Density"
      )
  } else if (rlang::quo_is_null(colour_q)) {
    p <- p + ggplot2::geom_point(alpha = 0.7, size = 2, colour = "#154734")
  } else {
    p <- p +
      ggplot2::geom_point(ggplot2::aes(colour = {{ colour }}), alpha = 0.7, size = 2) +
      scale_color_pitch()
  }

  p <- p +
    ggplot2::annotate(
      "rect",
      xmin = sz_bounds[["left"]], xmax = sz_bounds[["right"]],
      ymin = sz_bounds[["bottom"]], ymax = sz_bounds[["top"]],
      fill = NA, colour = "black", linewidth = 0.8, linetype = "dashed"
    ) +
    ggplot2::annotate(
      "polygon", x = home_plate$x, y = home_plate$y,
      fill = "grey80", colour = "grey40", linewidth = 0.5
    ) +
    ggplot2::scale_x_reverse(limits = c(2.5, -2.5), breaks = seq(2, -2, -1)) +
    ggplot2::scale_y_continuous(limits = c(-0.5, 5), breaks = seq(0, 5, 1)) +
    ggplot2::coord_cartesian(xlim = c(2.5, -2.5), ylim = c(-0.5, 5)) +
    ggplot2::labs(
      title = title, subtitle = subtitle,
      x = arm_side_label(throws), y = "Height (ft)"
    ) +
    theme_pitch()

  if (density) p <- p + ggplot2::theme(legend.position = "right")
  p
}

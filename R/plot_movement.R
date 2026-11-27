# Shared by plot_movement() and plot_release(): points coloured by pitch, a
# one-sigma ellipse per pitch, fixed aspect so distances read the same on both
# axes.
pitch_scatter <- function(data, x_col, y_col, colour_col,
                          level = 0.68, ellipse = FALSE,
                          label_means = FALSE, origin = FALSE,
                          mean_marker = FALSE, limits = NULL) {
  keep <- !is.na(data[[x_col]]) & !is.na(data[[y_col]]) & !is.na(data[[colour_col]])
  data <- data[keep, , drop = FALSE]
  if (nrow(data) == 0) stop("No rows left after dropping missing values.", call. = FALSE)

  p <- ggplot2::ggplot(
    data,
    ggplot2::aes(.data[[x_col]], .data[[y_col]], colour = .data[[colour_col]])
  )

  if (origin) {
    p <- p +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed",
                          colour = "grey50", linewidth = 0.4) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed",
                          colour = "grey50", linewidth = 0.4)
  }

  p <- p + ggplot2::geom_point(alpha = 0.4, size = 2)

  if (ellipse) {
    big <- names(which(table(data[[colour_col]]) >= 3))
    if (length(big) > 0) {
      p <- p + ggplot2::stat_ellipse(
        data = data[data[[colour_col]] %in% big, , drop = FALSE],
        level = level, linewidth = 0.7
      )
    }
  }

  if (mean_marker || label_means) {
    g <- data[[colour_col]]
    cen0 <- data.frame(
      g  = names(tapply(data[[x_col]], g, mean)),
      mx = as.numeric(tapply(data[[x_col]], g, mean)),
      my = as.numeric(tapply(data[[y_col]], g, mean))
    )
    cen0 <- cen0[!is.na(cen0$mx), , drop = FALSE]
    names(cen0) <- c(colour_col, x_col, y_col)

    if (mean_marker) {
      p <- p + ggplot2::geom_point(
        data = cen0,
        mapping = ggplot2::aes(fill = .data[[colour_col]]),
        shape = 21, size = 5, colour = "#151a18", stroke = 1.1,
        show.legend = FALSE
      ) + scale_fill_pitch(guide = "none")
    }

    if (label_means) {
      p <- p + ggplot2::geom_text(
        data = cen0, mapping = ggplot2::aes(label = .data[[colour_col]]),
        fontface = "bold", size = 3.5, vjust = -1.4, show.legend = FALSE
      )
    }
  }

  coord <- if (is.null(limits)) {
    ggplot2::coord_fixed()
  } else {
    ggplot2::coord_fixed(xlim = limits, ylim = limits)
  }

  p + coord + scale_color_pitch() + theme_pitch()
}

#' Plot a pitcher's movement profile
#'
#' Horizontal break against induced vertical break, with a one-sigma ellipse
#' per pitch type. Overlapping ellipses mean two pitches that move alike, and
#' so look alike to a hitter.
#'
#' @param data A data frame of pitches.
#' @param x,y Bare column names for break, in inches. Default `HorzBreak` and
#'   `InducedVertBreak`.
#' @param colour Bare column name for pitch type. Default `pitch`.
#' @param ellipse Draw a per-pitch ellipse. Off by default: with only a
#'   handful of a given pitch the ellipse is wide enough to mislead.
#' @param level Ellipse level. `0.68` is roughly one standard deviation.
#' @param mean_marker Draw a filled marker at each pitch's average break, so
#'   the centre of each cloud reads at a glance.
#' @param label_means Label each pitch at its centroid instead of in the legend.
#' @param limits Axis limits in inches, applied to both axes, or `NULL` to fit
#'   the data. Fixed by default so two pitchers can be compared by eye without
#'   the scale silently changing underneath.
#' @param throws `"Left"`, `"Right"`, or `NULL` to read `PitcherThrows`. Only
#'   used to label the axis when `mirror = TRUE`.
#' @param mirror Flip left-handers' horizontal break, so a staff of both hands
#'   shares one axis. Off for a single pitcher: his break is his, and its sign
#'   is the direction the ball actually went. On for a pooled staff, where the
#'   raw mean is a pitch nobody threw -- righties' fastballs run one way and
#'   lefties' the other, so the pooled mean lands near zero.
#' @param title,subtitle Plot labels.
#' @return A ggplot object.
#' @export
#' @examples
#' set.seed(1)
#' d <- data.frame(
#'   HorzBreak = c(rnorm(40, -13, 4), rnorm(40, 7, 2)),
#'   InducedVertBreak = c(rnorm(40, 14, 3), rnorm(40, 3, 4)),
#'   pitch = rep(c("fastball", "slider"), each = 40)
#' )
#' plot_movement(d)
plot_movement <- function(data,
                          x = HorzBreak,
                          y = InducedVertBreak,
                          colour = pitch,
                          ellipse = FALSE,
                          level = 0.68,
                          mean_marker = TRUE,
                          label_means = FALSE,
                          limits = c(-24, 24),
                          throws = NULL,
                          mirror = FALSE,
                          title = NULL,
                          subtitle = NULL) {
  x_col <- rlang::as_name(rlang::enquo(x))

  if (mirror) {
    hit <- intersect(c("PitcherThrows", "pitcherthrows", "throws"), names(data))
    if (length(hit) == 0) {
      stop("mirror = TRUE needs a PitcherThrows column.", call. = FALSE)
    }
    if (!is.numeric(data[[x_col]])) {
      stop("mirror = TRUE needs a numeric `", x_col, "`.", call. = FALSE)
    }
    lefty <- !is.na(data[[hit[1]]]) & data[[hit[1]]] == "Left"
    data[[x_col]] <- ifelse(lefty, -data[[x_col]], data[[x_col]])
  }

  x_lab <- if (mirror) {
    "\u2190 Glove Side      Arm Side \u2192"
  } else {
    "Horizontal Break (in)"
  }

  pitch_scatter(
    data,
    x_col,
    rlang::as_name(rlang::enquo(y)),
    rlang::as_name(rlang::enquo(colour)),
    level = level, ellipse = ellipse, label_means = label_means,
    mean_marker = mean_marker, limits = limits, origin = TRUE
  ) +
    ggplot2::labs(
      title = title, subtitle = subtitle,
      x = x_lab, y = "Induced Vertical Break (in)"
    )
}

#' Plot a pitcher's release points
#'
#' Horizontal against vertical release, with a one-sigma ellipse per pitch
#' type. Tight overlap is what tunneling depends on: a pitch whose ellipse
#' sits apart from the rest is one a hitter can identify out of the hand.
#'
#' @inheritParams plot_movement
#' @param x,y Bare column names for release, in feet. Default `RelSide` and
#'   `RelHeight`.
#' @param label_means Label each pitch at its centroid.
#' @param limits Axis limits in feet, or `NULL` to fit the data. `NULL` here,
#'   since release points occupy a small patch that differs by pitcher.
#' @return A ggplot object.
#' @export
#' @examples
#' set.seed(1)
#' d <- data.frame(
#'   RelSide = rnorm(60, -2.5, 0.2),
#'   RelHeight = rnorm(60, 6, 0.1),
#'   pitch = rep(c("fastball", "slider"), each = 30)
#' )
#' plot_release(d)
plot_release <- function(data,
                         x = RelSide,
                         y = RelHeight,
                         colour = pitch,
                         ellipse = FALSE,
                         level = 0.68,
                         mean_marker = TRUE,
                         label_means = FALSE,
                         limits = NULL,
                         title = NULL,
                         subtitle = NULL) {
  pitch_scatter(
    data,
    rlang::as_name(rlang::enquo(x)),
    rlang::as_name(rlang::enquo(y)),
    rlang::as_name(rlang::enquo(colour)),
    level = level, ellipse = ellipse, label_means = label_means,
    mean_marker = mean_marker, limits = limits, origin = FALSE
  ) +
    ggplot2::labs(
      title = title, subtitle = subtitle,
      x = "Horizontal Release (ft)", y = "Vertical Release (ft)"
    )
}

#' Plot pitch mix by batter handedness
#'
#' A butterfly chart: pitch names down the middle, usage against left-handed
#' hitters growing left and against right-handed hitters growing right. Reading
#' the two sides against each other shows how a pitcher changes his plan by
#' handedness, which a single usage bar hides.
#'
#' Usage is a share of the pitches thrown to that side, so each side sums to
#' 100%. A pitch never thrown to a side gets no bar there; an empty half-row
#' says that better than a 0%.
#'
#' @param data A data frame of pitches, as read from a TrackMan CSV.
#' @param pitch Bare column name for pitch type. Default `pitch`. Run it
#'   through [clean_pitch()] first.
#' @param side Bare column name for batter handedness. Default `BatterSide`,
#'   whose values are `"Left"` and `"Right"`.
#' @param min_pct Hide a pitch when its usage is below this share on *both*
#'   sides. Default `0.5`, which drops pitches he never really threw without
#'   hiding one he saves for a single handedness.
#' @param title,subtitle Plot labels.
#' @return A ggplot object.
#' @export
#' @examples
#' d <- data.frame(
#'   pitch = clean_pitch(rep(c("FF", "SL", "CH"), times = c(60, 25, 15))),
#'   BatterSide = rep(c("Left", "Right"), length.out = 100)
#' )
#' plot_arsenal(d)
plot_arsenal <- function(data,
                         pitch = pitch,
                         side = BatterSide,
                         min_pct = 0.5,
                         title = NULL,
                         subtitle = NULL) {
  pitch_col <- rlang::as_name(rlang::enquo(pitch))
  side_col  <- rlang::as_name(rlang::enquo(side))

  keep <- !is.na(data[[pitch_col]]) & data[[side_col]] %in% c("Left", "Right")
  data <- data[keep, , drop = FALSE]
  if (nrow(data) == 0) stop("No pitches with a known batter side.", call. = FALSE)

  tab <- table(as.character(data[[pitch_col]]), data[[side_col]])
  pct <- 100 * sweep(tab, 2, colSums(tab), "/")

  d <- data.frame(
    pitch_name = rownames(pct),
    pct_lhh = if ("Left"  %in% colnames(pct)) as.numeric(pct[, "Left"])  else 0,
    pct_rhh = if ("Right" %in% colnames(pct)) as.numeric(pct[, "Right"]) else 0,
    stringsAsFactors = FALSE
  )
  d <- d[d$pct_lhh >= min_pct | d$pct_rhh >= min_pct, , drop = FALSE]
  if (nrow(d) == 0) {
    stop("No pitch clears min_pct = ", min_pct, ".", call. = FALSE)
  }
  d <- d[order(d$pct_lhh + d$pct_rhh), , drop = FALSE]
  d$y <- seq_len(nrow(d))
  d$fill <- unname(pitch_colors[d$pitch_name])
  d$fill[is.na(d$fill)] <- pitch_colors[["other"]]

  gutter <- 13
  span   <- max(10, d$pct_lhh, d$pct_rhh)
  limit  <- gutter + span * 1.3
  pad    <- span * 0.05

  bars <- rbind(
    data.frame(y = d$y, fill = d$fill, pct = d$pct_lhh, s = -1,
               xmin = -(gutter + d$pct_lhh), xmax = -gutter),
    data.frame(y = d$y, fill = d$fill, pct = d$pct_rhh, s = 1,
               xmin = gutter, xmax = gutter + d$pct_rhh)
  )
  bars <- bars[bars$pct > 0, , drop = FALSE]
  bars$lab <- sprintf("%.0f%%", bars$pct)
  bars$lab_x <- ifelse(bars$s < 0, bars$xmin - pad, bars$xmax + pad)
  bars$lab_h <- ifelse(bars$s < 0, 1, 0)

  top <- max(d$y)

  ggplot2::ggplot() +
    ggplot2::geom_rect(
      data = bars,
      ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax,
                   ymin = .data$y - 0.44, ymax = .data$y + 0.44,
                   fill = .data$fill)
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::geom_text(
      data = bars,
      ggplot2::aes(x = .data$lab_x, y = .data$y, label = .data$lab,
                   hjust = .data$lab_h),
      fontface = "bold", size = 3.6, colour = "grey15"
    ) +
    # The baselines the bars grow from. Without a fixed edge, a short bar and
    # a long one look more alike than they are.
    ggplot2::annotate("segment", x = -gutter, xend = -gutter,
                      y = 0.45, yend = top + 0.52,
                      colour = "grey15", linewidth = 0.7) +
    ggplot2::annotate("segment", x = gutter, xend = gutter,
                      y = 0.45, yend = top + 0.52,
                      colour = "grey15", linewidth = 0.7) +
    ggplot2::geom_text(
      data = d,
      ggplot2::aes(x = 0, y = .data$y, label = .data$pitch_name),
      fontface = "bold", size = 3.4, colour = "grey15"
    ) +
    ggplot2::annotate("text", x = -gutter, y = top + 0.9, label = "vs LHH",
                      hjust = 1, fontface = "bold", size = 3.6,
                      colour = cp_colors_green()) +
    ggplot2::annotate("text", x = gutter, y = top + 0.9, label = "vs RHH",
                      hjust = 0, fontface = "bold", size = 3.6,
                      colour = cp_colors_green()) +
    ggplot2::scale_x_continuous(limits = c(-limit, limit), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(0.45, top + 1.35), expand = c(0, 0)) +
    ggplot2::labs(title = title, subtitle = subtitle, x = NULL, y = NULL) +
    ggplot2::coord_cartesian(clip = "off") +
    theme_pitch() +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      # theme_pitch() sets panel.grid.major by name, so a blanket panel.grid
      # does not clear it.
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "none",
      plot.margin = ggplot2::margin(6, 14, 6, 14)
    )
}

cp_colors_green <- function() "#154734"

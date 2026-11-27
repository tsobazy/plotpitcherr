#' Pitch type colour and fill scales
#'
#' Binds each pitch to a fixed colour from [pitch_colors] by name, so a pitch
#' keeps its colour regardless of which others appear in the data.
#'
#' Pitches not in [pitch_colors] are drawn in `na.value` rather than causing
#' an error, so an untagged pitch does not take the whole plot down.
#'
#' @param ... Passed to [ggplot2::scale_colour_manual()] or
#'   [ggplot2::scale_fill_manual()].
#' @param na.value Colour for pitches not in [pitch_colors].
#' @return A ggplot2 scale.
#' @export
#' @examples
#' library(ggplot2)
#' d <- data.frame(x = 1:3, y = 1:3, pitch = c("fastball", "slider", "changeup"))
#' ggplot(d, aes(x, y, colour = pitch)) + geom_point(size = 4) + scale_color_pitch()
scale_color_pitch <- function(..., na.value = pitch_colors[["other"]]) {
  ggplot2::scale_colour_manual(
    values = pitch_colors, na.value = na.value,
    limits = known_pitches, name = "Pitch", ...
  )
}

#' @rdname scale_color_pitch
#' @export
scale_fill_pitch <- function(..., na.value = pitch_colors[["other"]]) {
  ggplot2::scale_fill_manual(
    values = pitch_colors, na.value = na.value,
    limits = known_pitches, name = "Pitch", ...
  )
}

# Keep the observed pitches we have a colour for, in palette order. Drops
# unused pitches from the legend; anything unknown falls through to na.value
# instead of erroring on the count.
known_pitches <- function(observed) {
  intersect(names(pitch_colors), observed)
}

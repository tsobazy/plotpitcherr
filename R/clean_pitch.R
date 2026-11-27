#' Pitch type aliases
#'
#' Maps the spellings TrackMan and the coaches use onto the nine names in
#' [pitch_colors]. Keys are lower case with punctuation stripped, which is
#' the form [clean_pitch()] reduces its input to.
#'
#' @format A named character vector.
#' @export
#' @examples
#' pitch_aliases[["fourseamfastball"]]
pitch_aliases <- c(
  fastball         = "fastball",
  fourseamfastball = "fastball",
  fourseam         = "fastball",
  `4sm`            = "fastball",
  `4fb`            = "fastball",
  ff               = "fastball",
  fb               = "fastball",
  sinker           = "sinker",
  twoseamfastball  = "sinker",
  twoseam          = "sinker",
  si               = "sinker",
  snk              = "sinker",
  cutter           = "cutter",
  cut              = "cutter",
  ct               = "cutter",
  slider           = "slider",
  sl               = "slider",
  sweeper          = "sweeper",
  sw               = "sweeper",
  curveball        = "curveball",
  cb               = "curveball",
  cu               = "curveball",
  kc               = "curveball",
  changeup         = "changeup",
  ch               = "changeup",
  splitter         = "splitter",
  splitfinger      = "splitter",
  spl              = "splitter",
  fs               = "splitter"
)

#' Clean up pitch type labels
#'
#' Collapses the many spellings of a pitch onto one name. The same four-seamer
#' appears in TrackMan data as `Fastball`, `Four-Seam`, `FourSeamFastBall` and
#' `4SM`; without this they plot as four separate pitches, and a data set with
#' more than nine distinct labels used to break [scale_color_pitch()].
#'
#' Case, spaces, hyphens and underscores are ignored, so `"Four-Seam"` and
#' `"fourseam"` match alike. Digits survive, so the coaches' `4SM` shorthand
#' still resolves. Anything unrecognised becomes `"other"` rather than `NA`,
#' so a mistagged pitch stays visible on a plot instead of disappearing.
#'
#' Pass the tagged column, not TrackMan's `AutoPitchType`. Its guesses
#' disagree with the tags often enough to matter, for example reading four-seamers
#' as sinkers or changeups.
#'
#' @param x A character vector or factor of pitch labels, typically
#'   `TaggedPitchType`.
#' @return A factor with levels in [pitch_colors] order.
#' @export
#' @examples
#' clean_pitch(c("Fastball", "Four-Seam", "FourSeamFastBall", "4SM"))
#' clean_pitch(c("TwoSeamFastBall", "CH", "Knuckleball", NA))
clean_pitch <- function(x) {
  key <- tolower(gsub("[^A-Za-z0-9]", "", as.character(x)))
  out <- unname(pitch_aliases[key])
  out[is.na(out)] <- "other"
  factor(out, levels = names(pitch_colors))
}

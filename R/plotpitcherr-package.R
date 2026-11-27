#' @keywords internal
"_PACKAGE"

#' @importFrom rlang .data
#' @importFrom MASS kde2d
#' @importFrom utils globalVariables
NULL

# default column names in plot_strikezone()
utils::globalVariables(c(
  "PlateLocSide", "PlateLocHeight",
  "HorzBreak", "InducedVertBreak", "RelSide", "RelHeight", "pitch",
  "PitchCall", "PitchofPA", "BatterSide"
))

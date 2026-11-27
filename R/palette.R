#' Pitch type colors
#'
#' A fixed color for each pitch type. pitch_colors vector-will allow users to type a specific pitch name and retrieves its corresponding color. All pitch type names are in lowercase for consistency.
#'
#' @format A named character vector of hex colors.
#' @export
#' @examples
#' pitch_colors[['changeup']]
pitch_colors <- c(
  fastball  = "#CC0000",
  sinker    = "#E06666",
  cutter    = "#674EA7",
  slider    = "#38761D",
  sweeper   = "#F1C232",
  curveball = "#E69138",
  changeup  = "#3D85C6",
  splitter  = "#45818E",
  other     = "#999999"
)

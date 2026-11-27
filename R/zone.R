#' Strike zone boundaries
#'
#' Rulebook strike zone in feet.
#'
#' @format A named numeric vector: `left`, `right`, `bottom`, `top`.
#' @export
#' @examples
#' sz_bounds[["top"]]
sz_bounds <- c(left = -0.708333, right = 0.708333, bottom = 1.755, top = 3.775)

#' Home plate outline
#'
#' Vertices of the home plate pentagon in feet, catcher's perspective.
#'
#' @format A data frame with five rows and columns `x` and `y`.
#' @export
#' @examples
#' nrow(home_plate)
home_plate <- data.frame(
  x = c(-0.7083, 0.7083, 0.7083, 0.0000, -0.7083),
  y = c(0.1000, 0.1000, -0.1500, -0.3500, -0.1500)
)

#' Empirical called strike zone
#'
#' The boundary where umpires call a strike half the time, measured from
#' 16,025 called pitches in Big West 2026 TrackMan data. Wider and lower than
#' [sz_bounds]: umpires call strikes further off the plate than the rulebook
#' zone, and rarely at the top of it.
#'
#' Use [sz_bounds] to draw a zone and this to decide whether a pitch was in
#' one, for example when computing chase rate.
#'
#' @format A named numeric vector: `left`, `right`, `bottom`, `top`.
#' @source Big West 2026 TrackMan, called strikes and balls, de-duplicated on
#'   `Date`/`Time`/`Pitcher`/`PitchNo`. One export in that archive repeats
#'   pitches already present in the per-game files.
#' @export
#' @examples
#' sz_bounds_called[["right"]] - sz_bounds[["right"]]
sz_bounds_called <- c(left = -1.113, right = 1.072, bottom = 1.408, top = 3.419)

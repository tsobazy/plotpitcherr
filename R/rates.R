#' Pitch call groupings
#'
#' TrackMan `PitchCall` values that count as a swing or as a strike. Exported
#' so a caller can see what the rate functions count, and override if their
#' data uses different labels.
#'
#' @format Character vectors.
#' @export
swing_calls <- c("StrikeSwinging", "FoulBallNotFieldable",
                 "FoulBallFieldable", "InPlay")

#' @rdname swing_calls
#' @export
strike_calls <- c("StrikeCalled", swing_calls)

#' @rdname swing_calls
#' @export
fcsw_calls <- c("StrikeCalled", "StrikeSwinging",
                "FoulBallNotFieldable", "FoulBallFieldable")

#' @rdname swing_calls
#' @export
bip_types <- c("GroundBall", "FlyBall", "LineDrive", "Popup")

#' Which pitches were swung at
#'
#' @param calls A character vector of `PitchCall` values.
#' @return A logical vector.
#' @export
#' @examples
#' is_swing(c("StrikeSwinging", "BallCalled", "InPlay"))
is_swing <- function(calls) calls %in% swing_calls

#' Pitch outcome rates
#'
#' `whiff_pct()` is swinging strikes over swings. `csw_pct()` is called strikes
#' plus swinging strikes over all pitches. `strike_pct()` is strikes over all
#' pitches. `chase_pct()` is swings at pitches outside the zone over pitches
#' outside the zone.
#'
#' All return `NA` rather than `NaN` when the denominator is zero.
#'
#' @param calls A character vector of `PitchCall` values.
#' @param side,height Numeric plate location in feet.
#' @param zone A named numeric vector with `left`, `right`, `bottom`, `top`.
#'   Defaults to [sz_bounds_called], the zone umpires actually call, rather
#'   than the rulebook zone.
#' @return A single numeric proportion, or `NA`.
#' @export
#' @examples
#' calls <- c("StrikeSwinging", "InPlay", "BallCalled", "StrikeCalled")
#' whiff_pct(calls)
#' csw_pct(calls)
whiff_pct <- function(calls) {
  sw <- sum(is_swing(calls), na.rm = TRUE)
  if (sw == 0) return(NA_real_)
  sum(calls == "StrikeSwinging", na.rm = TRUE) / sw
}

#' @rdname whiff_pct
#' @export
csw_pct <- function(calls) {
  n <- sum(!is.na(calls))
  if (n == 0) return(NA_real_)
  sum(calls %in% c("StrikeCalled", "StrikeSwinging"), na.rm = TRUE) / n
}

#' @rdname whiff_pct
#' @export
strike_pct <- function(calls) {
  n <- sum(!is.na(calls))
  if (n == 0) return(NA_real_)
  sum(calls %in% strike_calls, na.rm = TRUE) / n
}

#' @rdname whiff_pct
#' @export
chase_pct <- function(side, height, calls, zone = sz_bounds_called) {
  check_lengths(side = side, height = height, calls = calls)
  side <- as_num(side, "side")
  height <- as_num(height, "height")

  outside <- !is.na(side) & !is.na(height) &
    (side < zone[["left"]] | side > zone[["right"]] |
     height < zone[["bottom"]] | height > zone[["top"]])
  n <- sum(outside)
  if (n == 0) return(NA_real_)
  sum(outside & is_swing(calls), na.rm = TRUE) / n
}

#' Batted ball quality rates
#'
#' `hard_hit_pct()` is the share of batted balls at or above `threshold`.
#' `barrel_pct()` is the share that are barrels. `gb_pct()` is ground balls
#' over batted balls.
#'
#' Defaults follow MLB Statcast and hold up in Big West play: 95 mph flags 34%
#' of batted balls and barrels hit .766 with a 2.553 slugging, comfortably past
#' the .500 / 1.500 bar that defines a barrel. Lower `threshold` for wood-bat
#' leagues, where 95 flags almost nobody.
#'
#' @param ev Exit velocity in mph.
#' @param la Launch angle in degrees.
#' @param threshold,ev_min Exit velocity cutoff in mph.
#' @param hit_type A character vector of `TaggedHitType` values. Bunts are not
#'   counted as batted balls.
#' @return A single numeric proportion, or `NA`.
#' @export
#' @examples
#' hard_hit_pct(c(99, 88, 101))
#' hard_hit_pct(c(99, 88, 101), threshold = 85)
#' gb_pct(c("GroundBall", "FlyBall", "Bunt"))
hard_hit_pct <- function(ev, threshold = 95) {
  ev <- as_num(ev, "ev")
  ev <- ev[!is.na(ev)]
  if (length(ev) == 0) return(NA_real_)
  mean(ev >= threshold)
}

#' Which batted balls are barrels
#'
#' A barrel is a batted ball whose exit velocity and launch angle together
#' have historically produced at least a .500 average and a 1.500 slugging.
#' The launch angle window widens with exit velocity: 26-30 degrees at 98 mph,
#' opening to 8-50 degrees by 116 mph. A fixed window would only capture the
#' 98 mph slice and miss most hard contact.
#'
#' @param ev Exit velocity in mph.
#' @param la Launch angle in degrees.
#' @param ev_min Exit velocity floor in mph.
#' @return A logical vector.
#' @export
#' @examples
#' is_barrel(c(99, 108, 99), c(28, 45, 45))
is_barrel <- function(ev, la, ev_min = 98) {
  check_lengths(ev = ev, la = la)
  ev <- as_num(ev, "ev")
  la <- as_num(la, "la")

  k  <- pmax(0, pmin(ev, 116) - ev_min)
  span <- max(116 - ev_min, 1)
  lo <- 26 - k * (26 - 8) / span
  hi <- 30 + k * (50 - 30) / span
  !is.na(ev) & !is.na(la) & ev >= ev_min & la >= lo & la <= hi
}

#' @rdname hard_hit_pct
#' @export
barrel_pct <- function(ev, la, ev_min = 98) {
  check_lengths(ev = ev, la = la)
  ev <- as_num(ev, "ev")
  la <- as_num(la, "la")

  ok <- !is.na(ev) & !is.na(la)
  if (sum(ok) == 0) return(NA_real_)
  mean(is_barrel(ev[ok], la[ok], ev_min = ev_min))
}

#' @rdname hard_hit_pct
#' @export
gb_pct <- function(hit_type) {
  bip <- hit_type[hit_type %in% bip_types]
  if (length(bip) == 0) return(NA_real_)
  sum(bip == "GroundBall") / length(bip)
}

#' Add outcome flags to a TrackMan data frame
#'
#' Turns `PitchCall` into logical columns, so rates can be grouped by anything
#' in the data without writing a new function each time. The rate functions
#' above give one number for a whole set of pitches; these give one row per
#' pitch, which aggregates.
#'
#' Adds `is_strike`, `is_swing`, `is_whiff`, `is_fcsw`, `is_bbip` and
#' `is_first_pitch`. `is_fcsw` is foul plus called plus swinging strike, a
#' wider net than CSW.
#'
#' @param data A data frame with a `PitchCall` column, as read from a TrackMan
#'   CSV.
#' @param call,pa_pitch Bare column names. Default `PitchCall` and
#'   `PitchofPA`. `is_first_pitch` is skipped if `pa_pitch` is absent.
#' @return `data` with six logical columns added.
#' @export
#' @examples
#' d <- data.frame(
#'   PitchCall = c("StrikeSwinging", "BallCalled", "InPlay", "StrikeCalled"),
#'   PitchofPA = c(1, 2, 1, 3),
#'   Pitcher = c("A", "A", "B", "B")
#' )
#' d <- add_pitch_flags(d)
#' aggregate(is_whiff ~ Pitcher, d, mean)
add_pitch_flags <- function(data, call = PitchCall, pa_pitch = PitchofPA) {
  call_col <- rlang::as_name(rlang::enquo(call))
  if (!call_col %in% names(data)) {
    stop("Column not found: ", call_col, call. = FALSE)
  }
  pc <- data[[call_col]]

  added <- c("is_strike", "is_swing", "is_whiff", "is_fcsw", "is_bbip",
             "is_first_pitch")
  clash <- intersect(added, names(data))
  if (length(clash) > 0) {
    warning("Overwriting existing column(s): ", paste(clash, collapse = ", "),
            call. = FALSE)
  }

  data$is_strike <- pc %in% strike_calls
  data$is_swing  <- is_swing(pc)
  data$is_whiff  <- pc %in% "StrikeSwinging"
  data$is_fcsw   <- pc %in% fcsw_calls
  data$is_bbip   <- pc %in% "InPlay"

  pa_col <- rlang::as_name(rlang::enquo(pa_pitch))
  if (pa_col %in% names(data)) {
    n <- suppressWarnings(as.numeric(data[[pa_col]]))
    data$is_first_pitch <- !is.na(n) & n == 1
  }

  data
}

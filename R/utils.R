
# The x axis is reversed for the catcher's view, so third base draws on the
# left. A righty's arm side is toward third, a lefty's toward first, so the
# ends of the label swap with the hand. An unknown hand gets the bases rather
# than a guess.
arm_side_label <- function(throws) {
  if (identical(throws, "Left"))  return("\u2190 Glove Side      Arm Side \u2192")
  if (identical(throws, "Right")) return("\u2190 Arm Side      Glove Side \u2192")
  "\u2190 3B      1B \u2192"
}

# Resolve a handedness argument: a literal "Left"/"Right", or NULL meaning
# "read PitcherThrows if the data has one and every row agrees".
resolve_throws <- function(throws, data) {
  if (!is.null(throws)) return(throws)
  hit <- intersect(c("PitcherThrows", "pitcherthrows", "throws"), names(data))
  if (length(hit) == 0) return(NULL)
  v <- unique(as.character(data[[hit[1]]]))
  v <- v[!is.na(v) & v %in% c("Left", "Right")]
  if (length(v) == 1) v else NULL
}

# TrackMan columns arrive as character whenever the export carries a stray
# value. Comparing those as strings is silently wrong -- "101" >= "95" is
# FALSE -- so coerce and say so rather than returning a plausible number.
as_num <- function(x, arg) {
  if (is.numeric(x)) return(x)
  out <- suppressWarnings(as.numeric(as.character(x)))
  bad <- is.na(out) & !is.na(x)
  if (any(bad)) {
    warning(sprintf("`%s` was not numeric; %d value(s) became NA.", arg, sum(bad)),
            call. = FALSE)
  }
  out
}

# Rates take parallel vectors, and R would recycle a short one into a
# plausible wrong answer.
check_lengths <- function(...) {
  v <- list(...)
  n <- vapply(v, length, integer(1))
  if (length(unique(n)) > 1) {
    stop("Arguments must be the same length; got ",
         paste(sprintf("%s = %d", names(v), n), collapse = ", "), ".",
         call. = FALSE)
  }
  invisible(TRUE)
}

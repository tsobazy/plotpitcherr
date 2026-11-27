sample_pitches <- function() {
  set.seed(1)
  data.frame(
    HorzBreak = c(rnorm(40, -13, 4), rnorm(40, 7, 2)),
    InducedVertBreak = c(rnorm(40, 14, 3), rnorm(40, 3, 4)),
    RelSide = rnorm(80, -2.5, 0.2),
    RelHeight = rnorm(80, 6, 0.1),
    pitch = rep(c("fastball", "slider"), each = 40)
  )
}

test_that("both plots build and label their axes", {
  d <- sample_pitches()
  expect_s3_class(plot_movement(d), "ggplot")
  expect_match(plot_movement(d)$labels$x, "Horizontal Break")
  expect_match(plot_release(d)$labels$y, "Vertical Release")
})

test_that("a group with fewer than three pitches does not break the ellipse", {
  d <- sample_pitches()
  d <- rbind(d[1:30, ], d[41:42, ])
  expect_no_error(ggplot2::ggplot_build(plot_movement(d)))
})

test_that("label_means puts one label per pitch", {
  d <- sample_pitches()
  p <- plot_movement(d, label_means = TRUE)
  labs <- unlist(lapply(ggplot2::ggplot_build(p)$data, function(l) {
    if ("label" %in% names(l)) as.character(l$label) else NULL
  }))
  expect_setequal(labs, unique(d$pitch))
})

test_that("all-missing input errors", {
  d <- sample_pitches()
  d$HorzBreak <- NA_real_
  expect_error(plot_movement(d), "No rows left")
})

test_that("mirror flips lefties onto the righty frame", {
  d <- data.frame(
    HorzBreak = c(10, -10),
    InducedVertBreak = c(12, 12),
    pitch = clean_pitch(c("FF", "FF")),
    PitcherThrows = c("Right", "Left")
  )
  p <- plot_movement(d, mirror = TRUE, limits = NULL)
  expect_equal(p$data$HorzBreak, c(10, 10))
  expect_match(p$labels$x, "Arm Side")

  q <- plot_movement(d, limits = NULL)
  expect_equal(q$data$HorzBreak, c(10, -10))
  expect_match(q$labels$x, "Horizontal Break")
})

test_that("mirror without a handedness column is an informative error", {
  d <- data.frame(HorzBreak = 1, InducedVertBreak = 1, pitch = clean_pitch("FF"))
  expect_error(plot_movement(d, mirror = TRUE), "PitcherThrows")
})

test_that("mirror on a non-numeric break column is an informative error", {
  d <- data.frame(HorzBreak = c("10", "-10"), InducedVertBreak = c(12, 12),
                  pitch = clean_pitch(c("FF", "FF")),
                  PitcherThrows = c("Right", "Left"))
  expect_error(plot_movement(d, mirror = TRUE), "numeric")
})

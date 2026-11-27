test_that("every spelling of a four-seamer collapses to fastball", {
  v <- c("Fastball", "Four-Seam", "FourSeam", "FourSeamFastBall", "4SM", "FF", "fb")
  expect_equal(as.character(clean_pitch(v)), rep("fastball", length(v)))
})

test_that("two-seamers resolve to sinker", {
  expect_equal(as.character(clean_pitch(c("TwoSeamFastBall", "Two-Seam", "SI"))),
               rep("sinker", 3))
})

test_that("unrecognised and missing labels become other, never NA", {
  out <- clean_pitch(c("Knuckleball", NA, "", "Undefined"))
  expect_equal(as.character(out), rep("other", 4))
  expect_false(anyNA(out))
})

test_that("levels follow the palette, so legends keep one order", {
  expect_equal(levels(clean_pitch("FF")), names(pitch_colors))
})

test_that("every alias target is a colour we have", {
  expect_true(all(pitch_aliases %in% names(pitch_colors)))
})

test_that("normalising fixes the scale failure on messy labels", {
  messy <- c("Fastball", "FourSeamFastBall", "TwoSeamFastBall", "Four-Seam",
             "ChangeUp", "Slider", "Cutter", "Curveball", "Splitter",
             "Sinker", "Sweeper", "Undefined", "OneSeamFastBall")
  expect_gt(length(unique(messy)), length(pitch_colors))
  expect_lte(length(unique(as.character(clean_pitch(messy)))), length(pitch_colors))

  d <- data.frame(x = seq_along(messy), y = 1, pitch = clean_pitch(messy))
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, colour = pitch)) +
    ggplot2::geom_point() + scale_color_pitch()
  expect_no_error(ggplot2::ggplot_build(p))
})

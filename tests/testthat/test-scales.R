test_that("a pitch keeps its colour regardless of the others present", {
  fill <- function(pitches) {
    d <- data.frame(x = seq_along(pitches), y = 1, pitch = pitches)
    p <- ggplot2::ggplot(d, ggplot2::aes(x, y, colour = pitch)) +
      ggplot2::geom_point() + scale_color_pitch()
    stats::setNames(ggplot2::ggplot_build(p)$data[[1]]$colour, pitches)
  }
  a <- fill(c("changeup", "curveball", "cutter", "fastball"))
  b <- fill(c("changeup", "fastball", "sinker", "slider"))

  expect_equal(unname(a[["fastball"]]), unname(b[["fastball"]]))
  expect_equal(unname(a[["fastball"]]), unname(pitch_colors[["fastball"]]))
})

test_that("an unknown pitch does not break the plot", {
  d <- data.frame(x = 1:3, y = 1, pitch = c("fastball", "fourseamfastball", "nonsense"))
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, colour = pitch)) +
    ggplot2::geom_point() + scale_color_pitch()
  expect_no_error(ggplot2::ggplot_build(p))

  cols <- ggplot2::ggplot_build(p)$data[[1]]$colour
  expect_equal(cols[1], unname(pitch_colors[["fastball"]]))
  expect_equal(cols[2], unname(pitch_colors[["other"]]))
  expect_equal(cols[3], unname(pitch_colors[["other"]]))
})

test_that("the legend only lists pitches present in the data", {
  d <- data.frame(x = 1:2, y = 1, pitch = c("fastball", "slider"))
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, colour = pitch)) +
    ggplot2::geom_point() + scale_color_pitch()
  expect_equal(ggplot2::ggplot_build(p)$plot$scales$scales[[1]]$get_limits(),
               c("fastball", "slider"))
})

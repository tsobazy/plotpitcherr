test_that("plot_strikezone returns a ggplot in both modes", {
  d <- data.frame(
    PlateLocSide = stats::rnorm(100, 0, 0.7),
    PlateLocHeight = stats::rnorm(100, 2.4, 0.8)
  )
  expect_s3_class(plot_strikezone(d), "ggplot")
  expect_s3_class(plot_strikezone(d, density = TRUE), "ggplot")
})

test_that("the axis label follows the pitching hand", {
  d <- data.frame(
    PlateLocSide = stats::rnorm(50, 0, 0.7),
    PlateLocHeight = stats::rnorm(50, 2.4, 0.8)
  )
  expect_match(plot_strikezone(d, throws = "Right")$labels$x, "Arm Side      Glove Side")
  expect_match(plot_strikezone(d, throws = "Left")$labels$x,  "Glove Side      Arm Side")
  expect_match(plot_strikezone(d)$labels$x, "3B")
})

test_that("PitcherThrows is read from the data when unambiguous", {
  d <- data.frame(
    PlateLocSide = stats::rnorm(50, 0, 0.7),
    PlateLocHeight = stats::rnorm(50, 2.4, 0.8),
    PitcherThrows = "Left"
  )
  expect_match(plot_strikezone(d)$labels$x, "Glove Side      Arm Side")

  d$PitcherThrows <- rep(c("Left", "Right"), 25)
  expect_match(plot_strikezone(d)$labels$x, "3B")
})

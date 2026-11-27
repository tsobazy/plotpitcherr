sample_arsenal <- function() {
  data.frame(
    pitch = clean_pitch(rep(c("FF", "SL", "CH", "CT"),
                            times = c(60, 20, 18, 2))),
    BatterSide = rep(c("Left", "Right"), length.out = 100),
    stringsAsFactors = FALSE
  )
}

test_that("plot_arsenal builds from raw pitch rows", {
  expect_s3_class(plot_arsenal(sample_arsenal()), "ggplot")
})

test_that("each side's usage sums to 100%", {
  d <- sample_arsenal()
  p <- plot_arsenal(d, min_pct = 0)
  bars <- ggplot2::ggplot_build(p)$data[[1]]
  left  <- sum(abs(bars$xmax - bars$xmin)[bars$xmax <= 0])
  right <- sum(abs(bars$xmax - bars$xmin)[bars$xmin >= 0])
  expect_equal(left, 100, tolerance = 1e-6)
  expect_equal(right, 100, tolerance = 1e-6)
})

test_that("min_pct drops a pitch only when both sides are below it", {
  d <- sample_arsenal()
  all_rows  <- nrow(plot_arsenal(d, min_pct = 0)$plot_env$d)
  few_rows  <- nrow(plot_arsenal(d, min_pct = 5)$plot_env$d)
  expect_lt(few_rows, all_rows)
})

test_that("a one-sided pitch survives min_pct", {
  d <- rbind(
    data.frame(pitch = clean_pitch(rep("FF", 90)),
               BatterSide = rep(c("Left", "Right"), 45)),
    data.frame(pitch = clean_pitch(rep("CT", 10)), BatterSide = "Right")
  )
  p <- plot_arsenal(d, min_pct = 5)
  expect_true("cutter" %in% p$plot_env$d$pitch_name)
})

test_that("no gridlines survive", {
  p <- plot_arsenal(sample_arsenal())
  expect_s3_class(p$theme$panel.grid.major, "element_blank")
})

test_that("unusable input errors", {
  d <- sample_arsenal(); d$BatterSide <- "Unknown"
  expect_error(plot_arsenal(d), "known batter side")
  expect_error(plot_arsenal(sample_arsenal(), min_pct = 99), "clears min_pct")
})

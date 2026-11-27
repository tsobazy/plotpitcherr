calls <- c("StrikeSwinging", "StrikeSwinging", "InPlay", "FoulBallNotFieldable",
           "StrikeCalled", "BallCalled", "BallCalled", "HitByPitch")

test_that("whiff_pct is swinging strikes over swings", {
  expect_equal(whiff_pct(calls), 2 / 4)
})

test_that("csw_pct and strike_pct count the right calls", {
  expect_equal(csw_pct(calls), 3 / 8)
  expect_equal(strike_pct(calls), 5 / 8)
})

test_that("rates return NA rather than NaN on an empty denominator", {
  expect_true(is.na(whiff_pct(c("BallCalled", "BallCalled"))))
  expect_true(is.na(csw_pct(character(0))))
  expect_true(is.na(hard_hit_pct(numeric(0))))
  expect_true(is.na(gb_pct(c("Bunt", "Bunt"))))
})

test_that("chase_pct uses the zone it is given", {
  side   <- c(0, 2, 2, 0)
  height <- c(2.5, 2.5, 2.5, 2.5)
  cl     <- c("StrikeSwinging", "StrikeSwinging", "BallCalled", "BallCalled")
  expect_equal(chase_pct(side, height, cl), 1 / 2)

  wide <- c(left = -5, right = 5, bottom = 0, top = 10)
  expect_true(is.na(chase_pct(side, height, cl, zone = wide)))
})

test_that("thresholds are arguments, not baked in", {
  ev <- c(99, 88, 101)
  expect_equal(hard_hit_pct(ev), 2 / 3)
  expect_equal(hard_hit_pct(ev, threshold = 85), 1)
})

test_that("the barrel window widens with exit velocity", {
  # 35 degrees is outside the window at 99 mph but inside it at 112
  expect_false(is_barrel(99, 35))
  expect_true(is_barrel(112, 35))
  expect_true(is_barrel(99, 28))
  expect_false(is_barrel(90, 28))
})

test_that("barrel_pct counts barrels", {
  expect_equal(barrel_pct(c(99, 112, 90), c(28, 35, 28)), 2 / 3)
})

test_that("gb_pct ignores bunts", {
  expect_equal(gb_pct(c("GroundBall", "FlyBall", "Bunt")), 1 / 2)
})

# Regression tests for bugs found reviewing the package.

test_that("character exit velocity is coerced, not compared as text", {
  # "101" >= "95" is FALSE as strings, so a 101 mph ball silently stopped
  # counting as hard hit.
  expect_equal(hard_hit_pct(c("99", "88", "101")), 2 / 3)
  expect_equal(hard_hit_pct(c("99", "88", "101")),
               hard_hit_pct(c(99, 88, 101)))
})

test_that("unparseable values become NA with a warning, not an error", {
  expect_warning(v <- hard_hit_pct(c("99", "n/a", "101")), "1 value")
  expect_equal(v, 1)
})

test_that("mismatched vector lengths error instead of recycling", {
  expect_error(chase_pct(rnorm(10), rnorm(10), c("InPlay", "BallCalled")),
               "same length")
  expect_error(barrel_pct(c(99, 100), 28), "same length")
})

test_that("add_pitch_flags warns before overwriting a column", {
  d <- data.frame(PitchCall = "InPlay", is_swing = "mine",
                  stringsAsFactors = FALSE)
  expect_warning(out <- add_pitch_flags(d), "Overwriting")
  expect_true(out$is_swing)
})

test_that("factor input works throughout", {
  f <- factor(c("StrikeSwinging", "InPlay", "BallCalled"))
  expect_equal(whiff_pct(f), 0.5)
  expect_equal(gb_pct(factor(c("GroundBall", "FlyBall"))), 0.5)
  expect_equal(is_swing(f), c(TRUE, TRUE, FALSE))
})

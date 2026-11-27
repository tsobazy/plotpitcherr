d <- data.frame(
  PitchCall = c("StrikeSwinging", "BallCalled", "InPlay", "StrikeCalled",
                "FoulBallNotFieldable", "HitByPitch"),
  PitchofPA = c(1, 2, 1, 3, 1, 2),
  Pitcher = c("A", "A", "B", "B", "A", "B"),
  stringsAsFactors = FALSE
)

test_that("six flag columns are added", {
  out <- add_pitch_flags(d)
  expect_true(all(c("is_strike", "is_swing", "is_whiff", "is_fcsw",
                    "is_bbip", "is_first_pitch") %in% names(out)))
  expect_equal(nrow(out), nrow(d))
})

test_that("flags agree with the rate functions", {
  out <- add_pitch_flags(d)
  expect_equal(mean(out$is_strike), strike_pct(d$PitchCall))
  expect_equal(sum(out$is_whiff) / sum(out$is_swing), whiff_pct(d$PitchCall))
})

test_that("is_fcsw is wider than CSW", {
  out <- add_pitch_flags(d)
  expect_gt(sum(out$is_fcsw), sum(out$PitchCall %in% c("StrikeCalled", "StrikeSwinging")))
})

test_that("flags aggregate by any grouping", {
  out <- add_pitch_flags(d)
  by_p <- aggregate(is_whiff ~ Pitcher, out, mean)
  expect_equal(nrow(by_p), 2)
  expect_equal(by_p$is_whiff[by_p$Pitcher == "A"], 1 / 3)
})

test_that("is_first_pitch is skipped when the column is absent", {
  out <- add_pitch_flags(d[, c("PitchCall", "Pitcher")])
  expect_false("is_first_pitch" %in% names(out))
  expect_true("is_swing" %in% names(out))
})

test_that("a missing call column is an informative error", {
  expect_error(add_pitch_flags(data.frame(a = 1)), "Column not found")
})

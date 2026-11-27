test_that("the called zone is wider and lower than the rulebook zone", {
  expect_gt(sz_bounds_called[["right"]], sz_bounds[["right"]])
  expect_lt(sz_bounds_called[["left"]], sz_bounds[["left"]])
  expect_lt(sz_bounds_called[["top"]], sz_bounds[["top"]])
  expect_lt(sz_bounds_called[["bottom"]], sz_bounds[["bottom"]])
})

test_that("both zones have the same four names", {
  expect_equal(names(sz_bounds), names(sz_bounds_called))
})

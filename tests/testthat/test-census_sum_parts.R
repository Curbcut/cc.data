test_that("an area with every vector suppressed stays NA", {
  parts <- data.frame(walk = c(NA, NA), bike = c(NA, NA))
  expect_equal(census_sum_parts(parts), c(NA_real_, NA_real_))
})

test_that("an area with every vector known is their sum, zeros included", {
  parts <- data.frame(walk = c(10, 0), bike = c(5, 0))
  expect_equal(census_sum_parts(parts), c(15, 0))
})

test_that("an area with some vectors suppressed adds the known ones", {
  parts <- data.frame(walk = c(10, NA), bike = c(NA, 0), other = c(NA, 3))
  expect_equal(census_sum_parts(parts), c(10, 3))
})

test_that("a variable with one vector keeps its NA", {
  expect_equal(census_sum_parts(data.frame(a = c(NA, 4))), c(NA_real_, 4))
})

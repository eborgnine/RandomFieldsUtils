test_that("dbinorm matches independent bivariate normal density", {
  # Example form: observations in rows, coordinates in two columns.
  pts <- cbind(c(0, 1, 0), c(0, 0, 1)) + 0.0
  S <- diag(c(1, 4))
  got <- dbinorm(pts, S)

  expected <- dnorm(pts[, 1], sd = 1) * dnorm(pts[, 2], sd = 2)
  expect_equal(got, expected, tolerance = 1e-10)
})

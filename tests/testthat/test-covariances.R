test_that("gauss matches exp(-x^2)", {
  x <- c(0, 0.5, 1, 2, 3)
  expect_equal(gauss(0), 1)
  expect_equal(gauss(x), exp(-x^2), tolerance = 1e-12)
})

test_that("matern and whittle are 1 at the origin", {
  for (nu in c(0.5, 1.5, 2.5)) {
    expect_equal(matern(0, nu), 1, tolerance = 1e-10)
    expect_equal(whittle(0, nu), 1, tolerance = 1e-10)
  }
})

test_that("matern with matern scaling matches whittle with matern scale", {
  x <- seq(0, 2, length.out = 11)
  nu <- 1.5
  expect_equal(
    matern(x, nu, scaling = "matern"),
    whittle(x, nu, scaling = "matern"),
    tolerance = 1e-12
  )
})

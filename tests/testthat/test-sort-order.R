test_that("sortx matches base::sort", {
  set.seed(6)
  x <- runif(200)
  expect_equal(sortx(x), sort(x))
  expect_equal(sortx(x, from = 5, to = 15), sort(x)[5:15])
  expect_equal(sortx(x, decreasing = TRUE), sort(x, decreasing = TRUE))
})

test_that("orderx matches base::order", {
  set.seed(7)
  x <- runif(100)
  expect_equal(orderx(x), order(x))
  expect_equal(orderx(x, from = 3, to = 10), order(x)[3:10])
})

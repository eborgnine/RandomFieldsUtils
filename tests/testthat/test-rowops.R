test_that("rowMeansx, colMax, and rowProd match base R", {
  set.seed(8)
  X <- matrix(rnorm(30), 5, 6)

  expect_equal(rowMeansx(X), rowMeans(X), tolerance = 1e-12)
  expect_equal(colMax(X), apply(X, 2L, max), tolerance = 1e-12)
  expect_equal(rowProd(X), apply(X, 1L, prod), tolerance = 1e-12)
})

test_that("uses.simd.instruction returns a named logical vector", {
  got <- uses.simd.instruction()
  expect_type(got, "logical")
  expect_true(length(got) >= 1)
  expect_true(!is.null(names(got)))
})

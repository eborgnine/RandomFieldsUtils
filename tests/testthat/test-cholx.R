test_that("cholx factor reconstructs the matrix", {
  old <- RFoptions()
  on.exit(RFoptions(list_ = old), add = TRUE)

  set.seed(4)
  n <- 20
  A <- matrix(runif(n * n), n, n)
  M <- tcrossprod(A) + diag(n)

  RFoptions(pivot = PIVOT_NONE, la_mode = LA_INTERN, printlevel = 0)
  C <- cholx(M)
  expect_lt(max(abs(crossprod(C) - M)), 1e-10)
})

test_that("chol2mv and tcholRHS agree for one draw", {
  old <- RFoptions()
  on.exit(RFoptions(list_ = old), add = TRUE)

  set.seed(5)
  n <- 12
  A <- matrix(runif(n * n), n, n)
  M <- tcrossprod(A) + diag(n)
  C <- cholx(M)

  set.seed(0)
  v1 <- chol2mv(C, 1)
  set.seed(0)
  v2 <- tcholRHS(C, rnorm(n))
  expect_equal(v1, v2)
  expect_equal(length(v1), n)
})

test_that("solvex matches base::solve for SPD matrices under LA_R", {
  old <- RFoptions()
  on.exit(RFoptions(list_ = old), add = TRUE)

  set.seed(1)
  n <- 30
  x <- seq_len(n)
  M <- exp(-as.matrix(dist(x) / n))
  b <- M %*% matrix(runif(n * 3), n, 3) + runif(n)

  RFoptions(pivot = PIVOT_NONE, la_mode = LA_R, printlevel = 0)
  z <- solvex(M, b)
  expect_equal(z, unname(solve(M, b)), ignore_attr = TRUE)
})

test_that("solvex LA_INTERN residual is small for full-rank SPD", {
  old <- RFoptions()
  on.exit(RFoptions(list_ = old), add = TRUE)

  set.seed(2)
  n <- 40
  x <- seq_len(n)
  M <- exp(-as.matrix(dist(x) / n))
  b <- M %*% runif(n) + runif(n)

  RFoptions(pivot = PIVOT_NONE, la_mode = LA_INTERN, printlevel = 0)
  z <- solvex(M, b)
  expect_lt(max(abs(b - M %*% z)), 5e-11)

  RFoptions(pivot = PIVOT_DO, la_mode = LA_INTERN, printlevel = 0)
  z_piv <- solvex(M, b)
  expect_lt(max(abs(b - M %*% z_piv)), 5e-11)
})

test_that("solvex returns inverse and logdeterminant", {
  old <- RFoptions()
  on.exit(RFoptions(list_ = old), add = TRUE)

  set.seed(3)
  n <- 15
  A <- matrix(rnorm(n * n), n, n)
  M <- crossprod(A) + diag(n)

  RFoptions(pivot = PIVOT_NONE, la_mode = LA_INTERN, printlevel = 0)
  Minv <- solvex(M)
  expect_equal(dim(Minv), c(n, n))
  expect_lt(max(abs(M %*% Minv - diag(n))), 1e-8)

  out <- solvex(M, logdeterminant = TRUE)
  expect_true(is.list(out))
  expect_true(is.finite(out$logdet))
  expect_equal(dim(out$inv), c(n, n))
})

test_that("solvex handles sparse-looking SPD matrices when spam is available", {
  skip_if_not_installed("spam")

  old <- RFoptions()
  on.exit(RFoptions(list_ = old), add = TRUE)

  set.seed(9)
  n <- 40
  M <- diag(n) * 2
  for (i in seq_len(n - 1L)) {
    M[i, i + 1L] <- M[i + 1L, i] <- -0.25
  }
  b <- runif(n)

  RFoptions(printlevel = 0)
  z <- solvex(M, b)
  expect_lt(max(abs(M %*% z - b)), 1e-10)
})

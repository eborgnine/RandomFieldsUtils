test_that("RFoptions get/set/restore via list_", {
  old <- RFoptions()
  on.exit(RFoptions(list_ = old), add = TRUE)

  RFoptions(printlevel = 0)
  expect_equal(RFoptions(no.class = TRUE)$basic$printlevel, 0)

  RFoptions(list_ = old)
  expect_equal(
    RFoptions(no.class = TRUE)$basic$printlevel,
    old$basic$printlevel
  )
})

test_that("empty gpuDevices does not crash", {
  old <- RFoptions()
  on.exit(RFoptions(list_ = old), add = TRUE)

  expect_silent(RFoptions(gpuDevices = integer(0)))
  expect_equal(RFoptions(no.class = TRUE)$installNrun$gpuDevices, integer(0))
})

test_that("pivot and LA constants are exported", {
  expect_true(is.numeric(PIVOT_NONE) || is.integer(PIVOT_NONE))
  expect_true(is.numeric(PIVOT_DO) || is.integer(PIVOT_DO))
  expect_true(is.numeric(PIVOT_AUTO) || is.integer(PIVOT_AUTO))
  expect_true(is.numeric(LA_R) || is.integer(LA_R))
  expect_true(is.numeric(LA_INTERN) || is.integer(LA_INTERN))
  expect_true(is.numeric(LA_AUTO) || is.integer(LA_AUTO))
})

test_that("mbadtools_conflicts produces structure of conflicts", {
  #a structure of conflicts
  z = mbadtools_conflicts()
  expect_s3_class(z, "mbadtools_conflicts")
})
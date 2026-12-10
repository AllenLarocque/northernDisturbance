test_that("the package loads and declares its version", {
  expect_true(requireNamespace("data.table", quietly = TRUE))
  expect_true(requireNamespace("terra", quietly = TRUE))
  expect_gte(utils::packageVersion("northernDisturbance"), "0.0.1")
})

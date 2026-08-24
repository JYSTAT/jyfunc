test_that("cv computes sd divided by mean", {
  x <- c(10, 12, 14, 11, 13)
  expect_equal(cv(x), stats::sd(x) / mean(x))
})
test_that("cv returns NA when x has missing values and na.rm = FALSE", {
  expect_true(is.na(cv(c(10, 12, NA, 11))))
})
test_that("cv ignores missing values when na.rm = TRUE", {
  expect_equal(cv(c(10, 12, NA, 11), na.rm = TRUE),
               cv(c(10, 12, 11)))
})
test_that("cv rejects non-numeric input", {
  expect_error(cv(letters), "numeric")
})
test_that("cv rejects vectors that are too short", {
  expect_error(cv(1), "at least 2")
})
test_that("cv errors when the mean is zero", {
  expect_error(cv(c(-1, 1)), "mean is 0|undefined")
})

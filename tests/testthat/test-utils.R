test_that("whole numbers allow for floating-point error", {
  x <- c(3, 0.1 * 3 * 10, 3.0001, 1577836800 + 1e-7, 1577836800 + 1e-5, Inf, NA)
  expect_equal(is_whole_ulp(x), c(TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, NA))
  expect_identical(round_ulp(x[1:5]), c(3, 3, 3.0001, 1577836800, 1577836800 + 1e-5))
  expect_identical(floor_ulp(c(3 - 1e-15, 2.9999)), c(3, 2))

  expect_identical(whole_to_integer(c(3 - 1e-15, NA)), c(3L, NA))
  expect_identical(whole_to_integer(c(1, 1.5)), c(1, 1.5))
  expect_identical(whole_to_integer(c(1, Inf)), c(1, Inf))
  expect_identical(whole_to_integer(3e9), 3e9)
})

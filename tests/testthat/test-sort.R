test_that("sort()/xtfrm() align discrete spans to their midpoint by default (#mixtime-order)", {
  x <- c(yearmonth("2020 Jan"), date("2020-01-15"), yearmonth("2020 Feb"))

  # January's midpoint (~Jan 16) is after the 15th
  expect_equal(as.character(sort(x)), c("2020-01-15", "2020 Jan", "2020 Feb"))

  # aligning to the start of the span puts the whole month before the 15th
  expect_equal(as.character(sort(x, align_discrete = 0)), c("2020 Jan", "2020-01-15", "2020 Feb"))
  # aligning to the end of the span puts the whole month after the 15th
  expect_equal(as.character(sort(x, align_discrete = 1)), c("2020-01-15", "2020 Jan", "2020 Feb"))
})

test_that("sort() on a mixtime vector respects decreasing/na.last", {
  x <- yearmonth(c(0L, NA_integer_, -1L))

  expect_equal(as.character(sort(x)), c("1969 Dec", "1970 Jan"))
  expect_equal(as.character(sort(x, decreasing = TRUE)), c("1970 Jan", "1969 Dec"))
  expect_equal(as.character(sort(x, na.last = TRUE)), c("1969 Dec", "1970 Jan", "NA"))
})

test_that("align_discrete has no effect when every value shares a chronon", {
  x <- yearmonth(c(2L, 0L, 1L))
  expect_equal(sort(x, align_discrete = 0), sort(x, align_discrete = 1))
})

test_that("is.unsorted() checks the order of time", {
  expect_false(is.unsorted(yearmonth(1:3)))
  expect_true(is.unsorted(yearmonth(c(1L, 3L, 2L))))
  expect_false(is.unsorted(yearmonth(c(1.2, 1.5), discrete = FALSE)))
  expect_true(is.unsorted(yearmonth(c(1.5, 1.2), discrete = FALSE)))
  expect_false(is.unsorted(yearmonth(1L)))
  expect_false(is.unsorted(yearmonth(integer())))

  # Cyclical time and durations
  expect_false(is.unsorted(month_of_year(1:3)))
  expect_true(is.unsorted(month_of_year(c(3L, 1L))))
  expect_false(is.unsorted(months(1:3)))
  expect_true(is.unsorted(months(3:1)))

  # Hours repeated as daylight saving ends
  start <- as.POSIXct("2020-04-04 15:00", tz = "Australia/Melbourne")
  x <- mixtime(start, cal_gregorian$hour(1L)) + 0:3
  expect_false(is.unsorted(x, strictly = TRUE))
  expect_true(is.unsorted(rev(x)))
})

test_that("is.unsorted() finds repeated time with strictly = TRUE", {
  x <- yearmonth(c(1L, 1L, 2L))
  expect_false(is.unsorted(x))
  expect_true(is.unsorted(x, strictly = TRUE))
  expect_false(is.unsorted(yearmonth(1:3), strictly = TRUE))
})

test_that("is.unsorted() is NA with missing values, unless they're removed", {
  expect_identical(is.unsorted(yearmonth(c(1L, NA, 2L))), NA)
  expect_false(is.unsorted(yearmonth(c(1L, NA, 2L)), na.rm = TRUE))
  expect_true(is.unsorted(yearmonth(c(3L, NA, 2L)), na.rm = TRUE))
  expect_true(is.unsorted(yearmonth(c(2L, NA, 2L)), na.rm = TRUE, strictly = TRUE))
})

test_that("is.unsorted() orders mixed chronons like sort()", {
  x <- c(date("2020-02-03"), year(2019L), yearmonth("2020 Jan"))
  expect_true(is.unsorted(x))
  expect_true(is.unsorted(x, strictly = TRUE))
  expect_true(is.unsorted(c(x, NA), na.rm = TRUE))
  expect_false(is.unsorted(sort(x)))
  expect_false(is.unsorted(sort(x), strictly = TRUE))

  x <- c(yearmonth("2020 Jan"), date("2020-01-15"), yearmonth("2020 Feb"))
  expect_true(is.unsorted(x))
  expect_false(is.unsorted(sort(x)))
})

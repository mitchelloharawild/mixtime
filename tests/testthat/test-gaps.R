# Every time point in the gaps
expand_gaps <- function(gaps) {
  rep(gaps$from, gaps$n) + sequence(gaps$n) - 1L
}

test_that("time_gaps() finds the ends and size of each gap", {
  gaps <- time_gaps(yearmonth("2020 Jan") + c(0L, 1L, 4L, 6L))
  expect_named(gaps, c("from", "to", "n"))
  expect_equal(format(gaps$from), c("2020 Mar", "2020 Jun"))
  expect_equal(format(gaps$to), c("2020 Apr", "2020 Jun"))
  expect_identical(gaps$n, c(2L, 1L))
  expect_equal(format(expand_gaps(gaps)), c("2020 Mar", "2020 Apr", "2020 Jun"))
})

test_that("range includes time outside of x", {
  x <- yearmonth(c(3L, 4L, 6L))
  gaps <- time_gaps(x, range = yearmonth(c(1L, 7L)))
  expect_equal(as.integer(gaps$from), c(1L, 5L, 7L))
  expect_equal(as.integer(gaps$to), c(2L, 5L, 7L))
  expect_identical(gaps$n, c(2L, 1L, 1L))

  # One end, the range of x, and the range of other data
  expect_equal(as.integer(time_gaps(x, c(min(x), yearmonth(8L)))$from), c(5L, 7L))
  expect_equal(time_gaps(x, range(x)), time_gaps(x))
  expect_equal(as.integer(time_gaps(x, range = range(yearmonth(9:2)))$n), c(1L, 1L, 3L))

  expect_error(time_gaps(x, yearmonth(c(4L, 6L))), "must include all")
  expect_error(time_gaps(x, yearmonth(c(3L, 5L))), "must include all")
  expect_error(time_gaps(x, yearmonth(c(7L, 1L))), "in order")
  expect_error(time_gaps(x, yearmonth(1L)), "first and last")
  expect_error(time_gaps(x, yearmonth(c(NA, 7L))), "missing values")
  expect_error(time_gaps(x, date(c("1970-01-01", "2020-01-01"))), "same chronon")
})

test_that("time_gaps() matches comparing every time point", {
  set.seed(20201)
  tz <- "Australia/Melbourne"
  origins <- list(
    yearquarter("2020 Q1"),
    date("2020-02-20"),
    # Daylight saving ends, and starts
    mixtime(as.POSIXct("2020-04-04 15:00", tz = tz), cal_gregorian$hour(1L)),
    mixtime(as.POSIXct("2020-10-03 15:00", tz = tz), cal_gregorian$hour(1L)),
    mixtime(as.POSIXct("2020-10-03 15:00", tz = tz), cal_gregorian$minute(30L)),
    mixtime(as.POSIXct("2020-04-04 15:00", tz = "Australia/Lord_Howe"), cal_gregorian$hour(1L)),
    mixtime(as.POSIXct("2020-01-01", tz = "UTC"), cal_gregorian$hour(3L))
  )
  for (origin in origins) {
    i <- sort(sample(0:30, 12L))
    x <- origin + i

    gaps <- time_gaps(x)
    expect_equal(format(expand_gaps(gaps)), format(origin + setdiff(min(i):max(i), i)))
    expect_equal(as.integer(gaps$to), as.integer(gaps$from) + gaps$n - 1L)

    gaps <- time_gaps(x, range = origin + c(-2L, 33L))
    expect_equal(format(expand_gaps(gaps)), format(origin + setdiff(-2:33, i)))
  }
})

test_that("time with no gaps gives no rows", {
  gaps <- time_gaps(yearmonth(1:3))
  expect_equal(nrow(gaps), 0L)
  expect_s7_class(gaps$from, class_mixtime)
  expect_equal(nrow(time_gaps(yearmonth(1L))), 0L)
})

test_that("all of the range is missing from empty time", {
  for (empty in list(yearmonth(integer()), new_mixtime_parts())) {
    expect_no_warning(gaps <- time_gaps(empty))
    expect_equal(nrow(gaps), 0L)
    expect_s7_class(gaps$from, class_mixtime)

    gaps <- time_gaps(empty, range = yearmonth(c(1L, 3L)))
    expect_equal(as.integer(gaps$from), 1L)
    expect_equal(as.integer(gaps$to), 3L)
    expect_identical(gaps$n, 3L)
  }
})

test_that("time without countable gaps is an error", {
  expect_error(time_gaps(yearmonth(c(2L, 1L))), "strictly increasing")
  expect_error(time_gaps(yearmonth(c(1L, 1L))), "strictly increasing")
  expect_error(time_gaps(yearmonth(c(1L, NA))), "missing values")
  expect_error(time_gaps(yearmonth(c(1.5, 3), discrete = FALSE)), "discrete")
  expect_error(time_gaps(month_of_year(date("2020-01-01") + 0:1)), "linear time")
  expect_error(time_gaps(month_of_year(1:3)), "linear time")
  expect_error(time_gaps(months(1:3)), "linear time")
  expect_error(time_gaps(c(yearmonth(1L), year(1L))), "single chronon")
})

test_that("counts don't overflow", {
  max <- .Machine$integer.max
  s <- cal_time_civil$second(1L, tz = "UTC")
  expect_error(time_gaps(linear_time(c(-max, max - 1L), s)), "too many")
  gaps <- time_gaps(linear_time(c(-max, 0L, max), s))
  expect_identical(gaps$n, c(max - 1L, max - 1L))
})

test_that("time_is_ordered() checks for strictly increasing time", {
  expect_true(time_is_ordered(yearmonth(c(1L, 3L, 4L))))
  expect_false(time_is_ordered(yearmonth(c(1L, 3L, 2L))))
  expect_false(time_is_ordered(yearmonth(c(1L, 1L))))
  expect_true(time_is_ordered(yearmonth(1L)))
  expect_true(time_is_ordered(yearmonth(integer())))
  expect_true(time_is_ordered(new_mixtime_parts()))

  # Continuous time and mixed chronons can be ordered
  expect_true(time_is_ordered(yearmonth(c(1.2, 1.5), discrete = FALSE)))
  expect_false(time_is_ordered(yearmonth(c(1.5, 1.2), discrete = FALSE)))
  mixed <- c(year(2019L), yearmonth("2020 Jan"), date("2020-02-03"))
  expect_true(time_is_ordered(mixed))
  expect_false(time_is_ordered(mixed[c(1, 3, 2)]))
  expect_false(time_is_ordered(c(date("2020-02-03"), year(2019L))))

  expect_error(time_is_ordered(yearmonth(c(1L, NA))), "missing values")
  expect_error(time_is_ordered(month_of_year(1:3)), "linear time")
})

test_that("only time_is_ordered() accepts other time classes", {
  # These dates would have a 2 day chronon, and so no gaps
  x <- as.Date("2020-01-01") + c(0, 2)
  expect_error(time_gaps(x), "must be a <mixtime> vector")
  expect_error(time_gaps(date(x), range = x), "must be a <mixtime> vector")
  expect_equal(format(time_gaps(date(x))$from), "2020-01-02")
  expect_true(time_is_ordered(x))
})

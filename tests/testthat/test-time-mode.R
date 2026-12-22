test_that("time_mode() identifies the mode of time", {
  d <- as.Date("2020-03-01")
  expect_identical(time_mode(d), mt_linear)
  expect_identical(time_mode(as.POSIXct(d)), mt_linear)
  expect_identical(time_mode(as.POSIXlt(d)), mt_linear)
  expect_identical(time_mode(yearmonth(d)), mt_linear)
  expect_identical(time_mode(month_of_year(d)), mt_cyclical)
  expect_identical(time_mode(month_of_year(3)), mt_cyclical_free)
  expect_identical(time_mode(months(3L)), mt_duration)
  expect_identical(time_mode(as.difftime(1, units = "hours")), mt_duration)

  # Several parts of the same mode
  expect_identical(time_mode(c(yearmonth(d), year(d))), mt_linear)
  expect_identical(time_mode(1), mt_time)
  expect_identical(time_mode("2020-01-01"), mt_time)
})

test_that("time_mode() has methods for hms and lubridate", {
  skip_if_not_installed("hms")
  skip_if_not_installed("lubridate")
  expect_identical(time_mode(hms::hms()), mt_cyclical_free)
  expect_identical(time_mode(hms::hms(c(0, 86399, NA))), mt_cyclical_free)
  expect_identical(time_mode(hms::hms(c(0, 86400))), mt_duration)
  expect_identical(time_mode(hms::hms(-1)), mt_duration)
  expect_identical(time_mode(lubridate::hours(1)), mt_duration)
  expect_equal(duration(hms::hms(3723)), seconds(3723L))
})

test_that("time_is_*() use the mode of other time classes", {
  expect_equal(time_is_linear(as.Date(c("2020-01-01", NA))), c(TRUE, TRUE))
  expect_false(time_is_linear(1))
  expect_false(time_is_linear("2020-01-01"))
})

test_that("mixtime() uses time_mode() methods for new classes", {
  # The method is found by its class, without mixtime() knowing about it
  skip_if_not_installed("hms")
  new_tod <- function(x) structure(x, class = "test_tod")
  registerS3method("[", "test_tod", function(x, i) new_tod(unclass(x)[i]))
  method(time_mode, S7::new_S3_class("test_tod")) <- function(x) mt_cyclical_free
  method(time_chronon, S7::new_S3_class("test_tod")) <- function(x) time_chronon(hms::hms(unclass(x)))
  method(time_cycle, S7::new_S3_class("test_tod")) <- function(x) time_cycle(hms::hms(unclass(x)))
  expect_equal(mixtime(new_tod(3723)), time_of_day(3723L))
})

test_that("mixtime() keeps underspecified cyclical time", {
  x <- month_of_year(c(3L, NA, 12L))
  expect_equal(mixtime(x), x)
  expect_equal(month_of_year(x), x)
  expect_equal(mixtime(x@x[[1L]]), x)

  tod <- time_of_day(3723L)
  expect_equal(format(mixtime(tod, chronon = cal_gregorian$minute(1L))), "01:02")
  sub <- mixtime(tod, cycle = cal_gregorian$hour(1L))
  expect_true(time_is_cyclical_free(sub))
  expect_equal(as.numeric(sub), 123)
  expect_equal(as.numeric(mixtime(x, cycle = cal_gregorian$quarter(1L))), c(2, NA, 2))
})

test_that("underspecified time can't convert to positions that depend on its cycle", {
  err <- "mixtime_error_free_cyclical"
  expect_error(mixtime(time_of_day(1L), cycle = cal_gregorian$year(1L)), class = err)
  expect_error(mixtime(day_of_year(60L), chronon = cal_gregorian$month(1L)), class = err)
  expect_error(mixtime(day_of_year(60L), cycle = cal_gregorian$month(1L)), class = err)
  expect_error(mixtime(month_of_year(3L), chronon = cal_gregorian$day(1L)), class = "mixtime_error_indeterminate")
})

test_that("underspecified time can't convert to linear time", {
  err <- "mixtime_error_free_cyclical"
  expect_error(yearmonth(month_of_year(3L)), class = err)
  expect_error(mixtime(month_of_year(3L), cycle = NULL), class = err)
  d <- as.Date("2020-03-01")
  expect_equal(yearmonth(month_of_year(d)), yearmonth(d))

  skip_if_not_installed("hms")
  expect_error(linear_time(hms::hms(3600)), class = err)
  expect_error(mixtime(hms::hms(3600), cycle = NULL), class = err)
})

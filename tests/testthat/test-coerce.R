test_that("as.POSIXct() keeps the local time of naive time", {
  x <- date("2020-07-01") + 0:2
  expect_identical(as.POSIXct(x), as.POSIXct(as.Date(x), tz = "UTC"))
  tz <- "Australia/Melbourne"
  expect_equal(as.POSIXct(x, tz = tz), as.POSIXct(c("2020-07-01", "2020-07-02", "2020-07-03"), tz = tz))
  expect_equal(as.POSIXct(yearquarter(as.Date("2020-05-05"))), as.POSIXct("2020-04-01", tz = "UTC"))
  expect_equal(is.na(as.POSIXct(date(c(1L, NA)))), c(FALSE, TRUE))

  # 02:30 is skipped when daylight saving starts, and repeated when it ends
  gap <- datetime("2024-10-06 02:30:00", tz = NA)
  expect_equal(format(as.POSIXct(gap), "%F %T"), "2024-10-06 02:30:00")
  expect_false(is.na(as.POSIXct(gap, tz = tz)))
  repeated <- as.POSIXct(datetime("2024-04-07 02:30:00", tz = NA), tz = tz)
  expect_equal(format(repeated, "%F %T %Z"), "2024-04-07 02:30:00 AEDT")
})

test_that("lubridate accessors match those of base classes", {
  skip_if_not_installed("lubridate")
  accessors <- list(
    lubridate::year, lubridate::month, lubridate::day, lubridate::wday, lubridate::yday,
    lubridate::quarter, lubridate::isoweek, lubridate::hour, lubridate::minute, lubridate::tz
  )
  d <- as.Date("2020-01-01") + c(0, 45, 200, 365)
  times <- as.POSIXct("2024-04-06 23:30:00", tz = "Australia/Melbourne") + 3600 * (0:6)
  for (f in accessors) {
    for (fn in list(date, yearmonth, yearquarter, yearweek)) {
      expect_no_warning(res <- f(fn(d)))
      expect_equal(res, f(as.POSIXct(as.Date(fn(d)), tz = "UTC")))
    }
    expect_equal(f(datetime(times)), f(times))
  }
  expect_error(as.POSIXlt(days(1L)))
  expect_error(as.POSIXlt(day_of_week(date(d))))
})

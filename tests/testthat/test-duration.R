# ---------------------------------------------------------------------------
# Integer (discrete) durations
# ---------------------------------------------------------------------------

test_that("integer duration of 1 is singular", {
  expect_equal(format(minutes(1L)), "1 minute")
  expect_equal(format(seconds(1L)), "1 second")
  expect_equal(format(hours(1L)),   "1 hour")
  expect_equal(format(days(1L)),    "1 day")
  expect_equal(format(months(1L)),  "1 month")
  expect_equal(format(years(1L)),   "1 year")
})

test_that("integer duration > 1 is plural", {
  expect_equal(format(minutes(2L)),  "2 minutes")
  expect_equal(format(seconds(30L)), "30 seconds")
  expect_equal(format(hours(12L)),   "12 hours")
  expect_equal(format(days(7L)),     "7 days")
  expect_equal(format(months(6L)),   "6 months")
  expect_equal(format(years(3L)),    "3 years")
})

test_that("integer duration of 0 is plural", {
  expect_equal(format(minutes(0L)), "0 minutes")
})

test_that("durations of sized chronons show the chronon's size", {
  h3 <- cal_gregorian$hour(3L)
  expect_equal(format(duration(1L, h3)), "3 hours")
  expect_equal(format(duration(1:3, h3)), c("3 hours", "6 hours", "9 hours"))
  expect_equal(format(duration(0L, h3)), "0 hours")
  expect_equal(format(duration(1L, cal_gregorian$month(3L))), "3 months")
  # A double size doesn't make a discrete duration continuous
  expect_equal(format(duration(2L, cal_gregorian$hour(3))), "6 hours")
  # Continuous durations are scaled too
  expect_equal(
    format(duration(c(0.5, 1.5), h3, discrete = FALSE)),
    c("1.5 hours", "4.5 hours")
  )
  # The display agrees with converting to size-1 chronons
  expect_equal(
    format(duration(duration(2L, h3), cal_gregorian$hour(1L))),
    format(duration(2L, h3))
  )
})

test_that("chronons of sized granules print with their size", {
  x <- mixtime(as.POSIXct("2024-01-01 06:00", tz = "UTC"), chronon = cal_gregorian$hour(3L))
  expect_equal(format(time_chronon(x)), "3 hours")
  expect_output(str(x), "linear<3 hours>", fixed = TRUE)
  expect_equal(format(time_chronon(mixtime(as.Date("2024-01-01")))), "1 day")
})

# ---------------------------------------------------------------------------
# Double (fractional) durations
# ---------------------------------------------------------------------------

test_that("fractional duration 1.0 shows one decimal place and is plural", {
  expect_equal(format(minutes(1.0)), "1.0 minutes")
  expect_equal(format(seconds(1.0)), "1.0 seconds")
  expect_equal(format(hours(1.0)),   "1.0 hours")
})

test_that("fractional duration with existing decimal shows at least one decimal place", {
  expect_equal(format(minutes(1.1)),  "1.1 minutes")
  expect_equal(format(minutes(2.5)),  "2.5 minutes")
  expect_equal(format(minutes(0.5)),  "0.5 minutes")
})

test_that("fractional duration with more decimals is shown up to 3 decimal places by default", {
  expect_equal(format(minutes(1.1)),    "1.1 minutes")
  expect_equal(format(minutes(1.16)),   "1.16 minutes")
  expect_equal(format(minutes(1.123)),  "1.123 minutes")
  expect_equal(format(minutes(1.1234)), "1.1234 minutes")
})


test_that("fractional duration 0.0 is plural with one decimal", {
  expect_equal(format(minutes(0.0)), "0.0 minutes")
})

# ---------------------------------------------------------------------------
# NA values
# ---------------------------------------------------------------------------

test_that("NA integer duration formats as NA", {
  expect_equal(format(minutes(NA_integer_)), "NA")
})

test_that("NA double duration formats as NA", {
  expect_equal(format(minutes(NA_real_)), "NA")
})

# ---------------------------------------------------------------------------
# Vectors mixing values and NAs
# ---------------------------------------------------------------------------

test_that("vector of integer durations formats correctly", {
  expect_equal(
    format(minutes(c(1L, 2L, NA_integer_))),
    c("1 minute", "2 minutes", "NA")
  )
})

test_that("vector of fractional durations formats correctly", {
  expect_equal(
    format(minutes(c(1.0, 1.1, NA_real_))),
    c("1.0 minutes", "1.1 minutes", "NA")
  )
})

# ---------------------------------------------------------------------------
# Converting between duration chronons
# ---------------------------------------------------------------------------

test_that("converting a duration to a coarser chronon is continuous by default for doubles", {
  expect_equal(as.numeric(duration(days(4.0), cal_isoweek$week(1L))), 4/7)
})

test_that("converting a duration to a coarser chronon is discrete by default for integers", {
  expect_identical(as.integer(duration(days(4L), cal_isoweek$week(1L))), 0L)
})

test_that("discrete = FALSE returns a fractional duration", {
  expect_equal(as.numeric(duration(days(4L), cal_isoweek$week(1L), discrete = FALSE)), 4/7)
})

test_that("discrete = TRUE truncates to whole units", {
  expect_identical(as.integer(duration(days(4), cal_isoweek$week(1L), discrete = TRUE)), 0L)
  expect_identical(as.integer(duration(days(10), cal_isoweek$week(1L), discrete = TRUE)), 1L)
})

test_that("converting a duration to a finer chronon multiplies the magnitude", {
  expect_equal(as.numeric(duration(weeks(2L), cal_gregorian$day(1L))), 14)
})

test_that("Comparison - same chronon compares magnitudes directly", {
  expect_true(days(3L) == days(3L))
  expect_true(days(3L) < days(5L))
  expect_false(days(3L) > days(5L))
  expect_true(days(3L) != days(5L))
  expect_equal(days(1:3) < days(2L), c(TRUE, FALSE, FALSE))
})

test_that("Comparison - different chronons compare in a common chronon", {
  expect_true(weeks(1L) == days(7L))
  expect_true(weeks(1L) > days(6L))
  expect_true(days(8L) > weeks(1L))
  expect_false(weeks(1L) < days(7L))
  expect_true(weeks(1L) <= days(7L))
})

test_that("Comparison - a bare number is a duration in the other chronon", {
  expect_true(days(3L) == 3)
  expect_true(3 == days(3L))
  expect_true(days(3L) < 5)
})

# ---------------------------------------------------------------------------
# Converting a bare duration granule (pulled out of a mixtime's `@x`)
# ---------------------------------------------------------------------------

test_that("converting a bare duration granule agrees with converting its mixtime", {
  d <- days(1:3)
  expect_equal(
    duration(d@x[[1L]], chronon = cal_gregorian$hour(1L), discrete = FALSE),
    duration(d, chronon = cal_gregorian$hour(1L), discrete = FALSE)
  )
  expect_equal(
    as.numeric(duration(d@x[[1L]], chronon = cal_gregorian$hour(1L), discrete = FALSE)),
    c(24, 48, 72)
  )
})

test_that("converting a bare duration granule round-trips through another chronon", {
  d <- days(1:3)
  back <- duration(
    duration(d@x[[1L]], chronon = cal_gregorian$hour(1L), discrete = FALSE)@x[[1L]],
    chronon = cal_gregorian$day(1L), discrete = FALSE
  )
  expect_equal(as.numeric(back), as.numeric(d))
})

test_that("discrete = FALSE on a bare duration granule yields a double", {
  g <- days(1:3)@x[[1L]]
  res <- duration(g, chronon = cal_gregorian$hour(1L), discrete = FALSE)
  expect_false(is.integer(vctrs::vec_data(res@x[[1L]])))
})

test_that("duration() refuses a non-duration time granule", {
  tp <- mixtime(as.Date("2023-01-01") + 0:2)
  expect_error(
    duration(tp@x[[1L]], chronon = cal_gregorian$hour(1L)),
    "isn't a duration"
  )
})

test_that("calendar-dependent duration conversion errors with a duration-specific message", {
  expect_error(
    duration(days(60), chronon = cal_gregorian$month(1L), discrete = FALSE),
    "no anchor"
  )
})

test_that("irregular duration conversions error instead of assuming a position", {
  expect_error(
    duration(duration(1L, cal_isoweek$year(1L)), cal_isoweek$week(1L)),
    "no anchor"
  )
  expect_error(
    duration(duration(1L, cal_sym454$month(1L)), cal_sym454$week(1L)),
    "no anchor"
  )
  expect_error(
    duration(duration(1L, cal_time_lunar$phase(1L)), cal_time_civil$second(1L)),
    "no anchor"
  )
})

test_that("discrete duration conversion counts whole granules towards zero", {
  expect_equal(as.numeric(duration(days(-4L), cal_isoweek$week(1L), discrete = TRUE)), 0)
  expect_equal(as.numeric(duration(days(-10L), cal_isoweek$week(1L), discrete = TRUE)), -1)
  expect_equal(as.numeric(duration(days(10L), cal_isoweek$week(1L), discrete = TRUE)), 1)
  expect_equal(
    as.numeric(vctrs::vec_cast(days(-4L)@x[[1L]], weeks(1L)@x[[1L]])),
    0
  )
  # Floating-point error doesn't lose a whole granule
  expect_equal(
    as.numeric(duration(duration(-0.3, cal_gregorian$hour(1L)), cal_gregorian$second(1L), discrete = TRUE)),
    -1080
  )
})

test_that("zero-length durations can be built and converted", {
  # The element-wise duration predicate is `NA` for a zero-length input, so
  # zero-length magnitudes must be routed by class rather than by value.
  expect_length(seconds(integer()), 0L)
  expect_length(duration(numeric(), chronon = cal_gregorian$day(1L)), 0L)

  empty <- duration(
    seconds(integer())@x[[1L]],
    chronon = cal_gregorian$hour(1L),
    discrete = FALSE
  )
  expect_length(empty, 0L)
  expect_equal(unit_name(attr(empty@x[[1L]], "chronon")), "hours")
})

test_that("mixtime() keeps durations as durations", {
  expect_equal(mixtime(days(1:3)), days(1:3))
  expect_equal(mixtime(days(1.5)), days(1.5))
  expect_equal(mixtime(c(days(1L), hours(2L))), c(days(1L), hours(2L)))
  expect_equal(mixtime(days(14L), cal_isoweek$week(1L)), weeks(2L))
  expect_equal(duration(days(1:3)), days(1:3))
})

test_that("difftime vectors are durations", {
  units <- list(secs = seconds, mins = minutes, hours = hours, days = days, weeks = weeks)
  for (unit in names(units)) {
    x <- as.difftime(c(1, 3, NA), units = unit)
    expect_equal(mixtime(x), units[[unit]](c(1L, 3L, NA)))
    expect_equal(as_mixtime(x), mixtime(x))
    expect_equal(duration(x), mixtime(x))
  }
  expect_equal(mixtime(as.difftime(1.5, units = "hours")), hours(1.5))
  expect_equal(
    duration(as.difftime(36, units = "hours"), cal_gregorian$day(1L), discrete = FALSE),
    days(1.5)
  )
  expect_equal(mixtime(as.difftime(numeric(), units = "hours")), hours(integer()))
  expect_true(time_is_duration(as.difftime(1, units = "hours")))
})

test_that("lubridate periods are durations", {
  skip_if_not_installed("lubridate")
  units <- list(
    second = seconds, minute = minutes, hour = hours, day = days, month = months, year = years
  )
  for (unit in names(units)) {
    x <- c(lubridate::period(1, unit), lubridate::period(3, unit))
    expect_equal(mixtime(x), units[[unit]](c(1L, 3L)))
    expect_equal(as_mixtime(x), mixtime(x))
    expect_equal(duration(x), mixtime(x))
  }

  # Several units are totalled in the finest
  expect_equal(mixtime(lubridate::hours(1) + lubridate::minutes(30)), minutes(90L))
  expect_equal(mixtime(lubridate::years(1) + lubridate::period(3, "month")), months(15L))
  expect_equal(mixtime(lubridate::seconds(1.5)), seconds(1.5))
  expect_error(mixtime(lubridate::period(1, "month") + lubridate::days(3)), "depends on when")

  # Each period keeps its own units
  expect_equal(
    mixtime(c(lubridate::days(1), lubridate::hours(2), lubridate::days(3))),
    c(days(1L), hours(2L), days(3L))
  )
  # Zero and missing periods have no units of their own
  expect_equal(mixtime(lubridate::days(c(0, 1, NA))), days(c(0L, 1L, NA)))
  expect_equal(length(mixtime(lubridate::days(1)[0])), 0L)
})

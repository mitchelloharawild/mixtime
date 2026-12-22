test_that("time_domain() identifies spans and instants", {
  expect_equal(time_domain(year(2020:2021)), rep("discrete", 2))
  expect_equal(time_domain(year(2020.5)), "continuous")
  expect_equal(time_domain(c(year(2020L), year(2020.5), yearmonth(1L))), c("discrete", "continuous", "discrete"))
  expect_equal(time_domain(days(1:2)), rep("discrete", 2))
  expect_equal(time_domain(month_of_year(3)), "discrete")
  expect_equal(time_domain(year(integer())), character())

  expect_equal(time_domain(1L), "discrete")
  expect_equal(time_domain(1), "continuous")
  expect_equal(time_domain(NA), "discrete")
  expect_equal(time_domain(as.Date(c("2020-01-01", NA))), rep("discrete", 2))

  t <- as.POSIXct("2020-01-01", tz = "UTC")
  expect_equal(time_domain(t + 0:1), rep("discrete", 2))
  expect_equal(time_domain(t + c(0, 0.25, NA)), rep("continuous", 3))
  expect_equal(time_domain(as.POSIXlt(t + 0.25)), "continuous")
  expect_equal(time_domain(as.difftime(1, units = "hours")), "discrete")
  expect_equal(time_domain(as.difftime(1.5, units = "hours")), "continuous")

  x <- c(year(2020L), year(2020.5))
  expect_equal(time_is_discrete(x), c(TRUE, FALSE))
  expect_equal(time_is_continuous(x), c(FALSE, TRUE))
})

test_that("time_domain() has methods for hms and lubridate", {
  skip_if_not_installed("hms")
  skip_if_not_installed("lubridate")
  expect_equal(time_domain(hms::hms(1:2)), rep("discrete", 2))
  expect_equal(time_domain(hms::hms(1.5)), "continuous")
  expect_equal(time_domain(lubridate::hours(1:2)), rep("discrete", 2))
  expect_equal(time_domain(lubridate::seconds(1.5)), "continuous")
})

test_that("the domain of the data is kept, however the chronon is given", {
  x <- as.POSIXct("2020-01-01 10:30:15.25", tz = "UTC")
  s <- cal_gregorian$second(1L)
  d <- cal_gregorian$day(1L)

  for (y in list(
    mixtime(x), mixtime(x, s), mixtime(x, time_chronon(x)), linear_time(x), linear_time(x, s),
    mixtime(mixtime(x)), linear_time(mixtime(x)), as_mixtime(x)
  )) {
    expect_equal(time_domain(y), "continuous")
    expect_equal(as.numeric(y), as.numeric(x))
  }
  expect_equal(as.numeric(mixtime(x, cycle = d)), 37815.25)
  expect_equal(as.numeric(cyclical_time(x, chronon = s, cycle = d)), 37815.25)
  expect_equal(time_domain(mixtime(x, d)), "continuous")
  expect_equal(time_domain(mixtime(trunc(x), d)), "discrete")

  # Positions in a cycle are discrete if they are whole numbers
  position <- function(x) cyclical_time(x, chronon = cal_gregorian$month(1L), cycle = cal_gregorian$year(1L))
  expect_equal(position(3), month_of_year(3))
  expect_equal(position(3.75), month_of_year(3.75, discrete = FALSE))

  # Discrete time is requested
  expect_equal(mixtime(x, d, discrete = TRUE), date(x))
  expect_equal(linear_time(mixtime(x), discrete = TRUE), datetime(x))
  expect_equal(time_domain(datetime(x)), "discrete")
})

test_that("other classes can set their time domain", {
  instants <- S7::new_S3_class("test_instants")
  S7::method(time_domain, instants) <- function(x) rep("continuous", length(x))
  x <- structure(1, class = "test_instants")
  expect_true(time_is_continuous(x))
})

test_that("data with any discrete time is discrete", {
  x <- c(year(2020L), year(2021.5))
  y <- cal_gregorian$year(1L)
  for (res in list(mixtime(x), mixtime(x, y), linear_time(x), linear_time(x, y))) {
    expect_equal(res, year(2020:2021))
    expect_equal(time_domain(res), rep("discrete", 2))
  }
  expect_equal(time_domain(mixtime(x, discrete = FALSE)), rep("continuous", 2))

  # Durations without a requested domain or chronon are unchanged
  d <- c(days(1L), hours(1.5))
  expect_equal(mixtime(d), d)
  expect_equal(time_domain(duration(d)), c("discrete", "continuous"))

  # Empty time is discrete
  expect_type(vctrs::vec_data(linear_time(as.Date(character()))@x[[1L]]), "integer")
})

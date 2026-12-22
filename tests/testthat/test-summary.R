test_that("min(), max() and range() return mixtime (tidyverts/tsibble#272)", {
  x <- yearmonth(as.Date("2020-01-01") + c(40, 0, 80))

  expect_s7_class(min(x), class_mixtime)
  expect_equal(min(x), yearmonth(as.Date("2020-01-01")))
  expect_equal(max(x), yearmonth(as.Date("2020-03-01")))
  expect_equal(range(x), yearmonth(as.Date(c("2020-01-01", "2020-03-01"))))

  # Multiple arguments, including non-mixtime time classes
  expect_equal(min(x, yearmonth(as.Date("2019-01-01"))), yearmonth(as.Date("2019-01-01")))
  expect_equal(format(min(x, as.Date("2019-06-15"))), "2019-06-15")

  # Other chronons
  expect_equal(max(date(as.Date("2020-01-01") + 0:3)), date(as.Date("2020-01-04")))
})

test_that("min(), max() and range() handle missing values", {
  x <- c(yearmonth(as.Date("2020-01-01") + c(40, 0, 80)), NA)

  expect_true(is.na(min(x)))
  expect_length(min(x), 1L)
  expect_equal(is.na(range(x)), c(TRUE, TRUE))
  expect_equal(min(x, na.rm = TRUE), yearmonth(as.Date("2020-01-01")))
  expect_equal(range(x, na.rm = TRUE), yearmonth(as.Date(c("2020-01-01", "2020-03-01"))))
})

test_that("min(), max() and range() of empty input warn and return NA", {
  x <- yearmonth(1:3)[0]
  expect_warning(res <- min(x), "No non-missing arguments")
  expect_s7_class(res, class_mixtime)
  expect_true(is.na(res))
  expect_warning(res <- range(x), "No non-missing arguments")
  expect_equal(is.na(res), c(TRUE, TRUE))
  expect_warning(res <- max(yearmonth(NA_integer_), na.rm = TRUE), "No non-missing arguments")
  expect_true(is.na(res))
})

test_that("min(), max() and range() ignore empty inputs", {
  x <- yearmonth(as.Date(c("2020-01-01", "2020-03-01")))
  expect_equal(min(x[0], x), x[1])
  expect_equal(max(x, x[0]), x[2])
  expect_equal(range(x[0], x, x[0]), x)
  expect_warning(res <- min(x[0], x[0]), "No non-missing arguments")
  expect_true(is.na(res))
})

test_that("min(), max() and range() work with mixed chronons", {
  x <- c(yearmonth(as.Date("2020-01-01") + c(0, 40, 80)), year(c(2019L, 2021L)))
  expect_equal(range(x), year(c(2019L, 2021L)))
  expect_equal(min(x[1:3], year(2021L)), yearmonth(as.Date("2020-01-01")))
  expect_equal(max(x[1:3], year(2019L)), yearmonth(as.Date("2020-03-01")))
})

test_that("Other Summary generics error meaningfully", {
  x <- yearmonth(1:3)
  expect_error(sum(x), "`sum\\(\\)` is not supported")
  expect_error(prod(x), "`prod\\(\\)` is not supported")
  expect_error(any(x), "`any\\(\\)` is not supported")
  expect_error(all(x), "`all\\(\\)` is not supported")
  expect_error(sum(x, days(1)), "`sum\\(\\)` is not supported")
})

test_that("Other Summary generics still summarise durations", {
  expect_equal(sum(days(1:3)), 6L)
  expect_equal(sum(days(1:3), days(4L)), 10L)
})

test_that("mean() is the continuous average of the time covered", {
  expect_equal(mean(year(2020L)), year(2020.5, discrete = FALSE))
  expect_equal(mean(date(as.Date("2020-01-01") + 0:2)), date(as.Date("2020-01-02") + 0.5, discrete = FALSE))
  expect_equal(mean(date(as.Date("2020-01-01") + 0:1)), date(as.Date("2020-01-02"), discrete = FALSE))

  # Spans are weighted by their duration (366 and 31 days)
  x <- c(year(2024L), yearmonth(as.Date("2025-01-01")))
  start <- as.numeric(as.Date("2024-01-01"))
  mid <- start + c(183, 366 + 15.5)
  expect_equal(
    as.numeric(as.POSIXct(mean(x))) / 86400,
    weighted.mean(mid, c(366, 31))
  )

  # A 23 hour day has less weight
  tz <- "Australia/Melbourne"
  x <- date(c("2024-10-06", "2024-10-07"), tz = tz)
  t <- as.numeric(as.POSIXct(c("2024-10-06", "2024-10-07", "2024-10-08"), tz = tz))
  expect_equal(as.numeric(as.POSIXct(mean(x))), mean(t[c(1, 3)]))
  expect_equal(tz_name(mean(x)), tz)

  # Instants are weighted equally
  t <- as.POSIXct("2020-01-01", tz = "UTC") + c(0, 0.5, 4)
  expect_equal(as.POSIXct(mean(mixtime(t))), mean(t))
  expect_error(mean(c(year(2020L), year(2021))), "spans and instants")

  expect_true(is.na(mean(yearmonth(c(1L, NA)))))
  expect_true(is.na(mean(c(yearmonth(1L), NA))))
  expect_equal(mean(c(yearmonth(1L), NA), na.rm = TRUE), mean(yearmonth(1L)))
  expect_true(is.na(mean(yearmonth(integer()))))
  expect_error(mean(day_of_week(date(1:3))), "cyclical")
})

test_that("median() and quantile() are values of the data where possible", {
  x <- yearmonth(c(3L, 1L, 5L, 2L, 4L))
  expect_equal(median(x), yearmonth(3L))
  expect_equal(median(c(x, NA), na.rm = TRUE), yearmonth(3L))
  expect_true(is.na(median(c(x, NA))))
  for (type in 1:7) {
    expect_equal(quantile(x, c(0, 1), names = FALSE, type = type), yearmonth(c(1L, 5L)))
  }
  expect_equal(names(quantile(x)), c("0%", "25%", "50%", "75%", "100%"))
  expect_equal(quantile(x, names = FALSE), yearmonth(1:5))

  # Interpolated between the midpoints of the days, as for the counts of days
  d <- as.Date("2020-01-01") + c(0, 3, 4, 10)
  p <- c(0.1, 0.5, 0.9)
  for (type in 4:9) {
    q <- quantile(date(d), p, names = FALSE, type = type)
    i <- quantile(as.numeric(d), p, names = FALSE, type = type)
    discrete <- time_is_determinate_at(q, cal_gregorian$hour(1L)) %in% FALSE
    expect_equal(as.numeric(q), ifelse(discrete, i, i + 0.5))
  }
  expect_equal(quantile(yearmonth(c(2L, 2L)), 0.3, names = FALSE), yearmonth(2L))

  expect_error(quantile(yearmonth(c(1L, NA))), "Missing values")
  expect_error(quantile(day_of_week(date(1:3))), "cyclical")
})

test_that("durations are averaged as durations", {
  expect_equal(mean(days(1:4)), days(2.5))
  expect_equal(mean(c(days(1L), hours(12L))), hours(18))
  expect_equal(median(days(1:3)), days(2L))
  expect_equal(quantile(days(1:2), 0.25, names = FALSE), days(1.25))
})

test_that("summary() works for vectors and data frames", {
  x <- yearmonth(1:5)
  s <- summary(c(x, NA))
  expect_named(s, c("Min.", "1st Qu.", "Median", "Mean", "3rd Qu.", "Max.", "NA's"))
  expect_equal(s$Min., x[1])
  expect_equal(s$Mean, mean(x))
  expect_equal(s[["NA's"]], 1L)
  expect_equal(format(s)[["Median"]], "1970 Apr")
  expect_output(print(s), "1970 Apr")

  out <- summary(data.frame(x = x, d = days(1:5), c = day_of_week(date(1:5))))
  expect_match(out[1, 1], "Min.   :1970 Feb")
  expect_match(out[1, 2], "1 day")
  expect_named(summary(yearmonth(integer())), names(s)[1:6])
})

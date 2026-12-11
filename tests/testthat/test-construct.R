test_that("new_mt_time() matches the S7 constructors", {
  mo <- cal_gregorian$month(1L)
  yr <- cal_gregorian$year(1L)
  mo_tz <- cal_gregorian$month(1L, tz = "Australia/Melbourne")

  expect_identical(new_mt_time(600L, mo), mt_linear(600L, chronon = mo))
  expect_identical(new_mt_time(c(a = 1.5), mo), mt_linear(c(a = 1.5), chronon = mo))
  expect_identical(new_mt_time(integer(), mo), mt_linear(integer(), chronon = mo))
  expect_identical(
    new_mt_time(1:3, mo, class = mt_duration),
    mt_duration(1:3, chronon = mo)
  )
  expect_identical(
    new_mt_time(1:3, mo, yr, class = mt_cyclical),
    mt_cyclical(1:3, chronon = mo, cycle = yr)
  )
  expect_identical(
    new_mt_time(1:3, mo_tz, yr, class = mt_cyclical_free),
    mt_cyclical_free(1:3, chronon = mo_tz, cycle = yr)
  )

  # An existing time vector is re-measured, not nested
  x <- mt_cyclical(1:3, chronon = mo, cycle = yr)
  expect_identical(new_mt_time(vec_data(x), mo), mt_linear(1:3, chronon = mo))
  expect_identical(new_mt_time(x, mo), mt_linear(1:3, chronon = mo))
})

test_that("new_mt_time() checks its inputs like the S7 validators", {
  mo <- cal_gregorian$month(1L)
  expect_error(new_mt_time("a", mo), "integer or double")
  expect_error(new_mt_time(1L, 1L), "time granule")
  expect_error(new_mt_time(1L, cal_gregorian$month(1:2)), "single time granule")
  expect_error(new_mt_time(1L, mo, class = mt_cyclical), "time granule")
})

test_that("new_granule() matches the unit constructors", {
  expect_identical(new_granule(mt_unit), mt_unit(1L))
  expect_identical(new_granule(cal_isoweek$week), cal_isoweek$week(1L))
  expect_identical(new_granule(cal_gregorian$month), cal_gregorian$month(1L))
  expect_identical(new_granule(cal_gregorian$month, 3), cal_gregorian$month(3L))
  expect_identical(
    new_granule(cal_gregorian$month, 1L, calendar = NULL),
    cal_gregorian$month(1L, calendar = NULL)
  )
  expect_identical(
    new_granule(cal_isoweek$week, 2L, calendar = cal_isoweek),
    cal_isoweek$week(2L, calendar = cal_isoweek)
  )
  expect_identical(
    new_granule(cal_gregorian$day, 1L, calendar = "mixtime::cal_isoweek"),
    cal_gregorian$day(1L, calendar = cal_isoweek)
  )
})

test_that("new_mixtime() matches the class_mixtime() constructor", {
  x <- mt_linear(c(600L, 601L), chronon = cal_gregorian$month(1L))
  expect_identical(new_mixtime(x), class_mixtime(list(x)))
  expect_identical(new_mixtime(), class_mixtime(list(mt_linear())))
  y <- mt_duration(1.5, chronon = cal_gregorian$day(1L))
  expect_identical(new_mixtime_parts(list(x, y)), class_mixtime(list(x, y)))
  expect_identical(
    new_mixtime_parts(list(x, y), integer()),
    class_mixtime(list(x, y), integer())
  )
})

test_that("subsetting time vectors keeps their class and properties", {
  x <- mt_cyclical(c(a = 1L, b = 2L, c = 3L), chronon = cal_gregorian$month(1L), cycle = cal_gregorian$year(1L))
  expect_identical(x[2:3], mt_cyclical(c(b = 2L, c = 3L), chronon = cal_gregorian$month(1L), cycle = cal_gregorian$year(1L)))
  expect_identical(x[[2]], mt_cyclical(2L, chronon = cal_gregorian$month(1L), cycle = cal_gregorian$year(1L)))
  expect_identical(x[0], mt_cyclical(setNames(integer(), character()), chronon = cal_gregorian$month(1L), cycle = cal_gregorian$year(1L)))
})

test_that("chronon_cardinality_fixed() returns the unit-granule constant", {
  expect_equal(chronon_cardinality_fixed(cal_time_civil$hour(1L), cal_time_civil$day(1L)), 24L)
  expect_equal(chronon_cardinality_fixed(cal_isoweek$day(1L), cal_isoweek$week(1L)), 7L)

  # Variable relationships are not registered as chronon_cardinality_fixed()
  expect_error(chronon_cardinality_fixed(cal_gregorian$day(1L), cal_gregorian$month(1L)))
})

test_that("chronon_cardinality_fixed() scales the same time unit by granule size", {
  expect_equal(chronon_cardinality_fixed(cal_gregorian$day(1L), cal_gregorian$day(10L)), 10)
  expect_equal(chronon_cardinality_fixed(cal_gregorian$day(1L), cal_gregorian$day(1L)), 1)
  expect_equal(chronon_cardinality_fixed(cal_gregorian$day(10L), cal_gregorian$day(1L)), 1 / 10)
})

test_that("chronon_cardinality_fixed() scales different time units by granule size", {
  # A direct method
  expect_equal(chronon_cardinality_fixed(cal_time_civil$minute(15L), cal_time_civil$hour(1L)), 4)
  expect_equal(chronon_cardinality_fixed(cal_gregorian$month(2L), cal_gregorian$year(3L)), 18)
  # A path of methods, in either direction
  expect_equal(chronon_cardinality_fixed(cal_time_civil$minute(15L), cal_time_civil$day(1L)), 96)
  expect_equal(chronon_cardinality_fixed(cal_time_civil$day(2L), cal_time_civil$hour(12L)), 1 / 4)

  # Methods give the unit granule ratio, regardless of the granule sizes
  tu_scale_test_a <- S7::new_class("tu_scale_test_a", parent = mt_unit)
  tu_scale_test_b <- S7::new_class("tu_scale_test_b", parent = mt_unit)
  method(chronon_cardinality_fixed, list(tu_scale_test_a, tu_scale_test_b)) <- function(x, y) 5L
  expect_equal(chronon_cardinality_fixed(tu_scale_test_a(2L), tu_scale_test_b(4L)), 10)
  expect_equal(chronon_cardinality(tu_scale_test_a(2L), tu_scale_test_b(4L)), 10)
  expect_equal(chronon_cardinality(tu_scale_test_b(4L), tu_scale_test_a(2L)), 1 / 10)
})

test_that("chronon_cardinality_fixed() traverses edges in either direction", {
  # A coarser `x` than `y` walks the graph against the fine -> coarse direction
  # its edges are registered in, giving the reciprocal.
  expect_equal(chronon_cardinality_fixed(cal_gregorian$year(1L), cal_gregorian$quarter(1L)), 1 / 4)
  expect_equal(chronon_cardinality_fixed(cal_time_civil$day(1L), cal_time_civil$hour(1L)), 1 / 24)

  # Multi-step paths mix the two directions
  expect_equal(chronon_cardinality_fixed(cal_time_civil$second(1L), cal_time_civil$day(1L)), 86400)
  expect_equal(chronon_cardinality_fixed(cal_time_civil$day(1L), cal_time_civil$second(1L)), 1 / 86400)
  expect_equal(chronon_cardinality_fixed(cal_gregorian$quarter(1L), cal_gregorian$month(1L)), 1 / 3)

  # A pair with no path of fixed relationships is still an error, not a guess
  expect_error(chronon_cardinality_fixed(cal_gregorian$month(1L), cal_gregorian$day(1L)))
})

test_that("chronon_cardinality() falls back to chronon_cardinality_fixed(), scaled by granule size", {
  expect_equal(chronon_cardinality(cal_time_civil$hour(1L), cal_time_civil$day(1L)), 24)
  expect_equal(chronon_cardinality(cal_time_civil$hour(2L), cal_time_civil$day(3L)), 24 * 3 / 2)

  # The inverse (coarser, finer) order is automatically derived
  expect_equal(chronon_cardinality(cal_gregorian$year(1L), cal_gregorian$month(1L)), 1 / 12)
})

test_that("chronon_cardinality() uses inherited fixed methods in either direction", {
  tu_fixed_parent <- new_time_unit("tu_fixed_parent")
  tu_fixed_child <- new_time_unit(
    "tu_fixed_child",
    parent = tu_fixed_parent
  )
  tu_fixed_coarse <- new_time_unit("tu_fixed_coarse")
  method(
    chronon_cardinality_fixed,
    list(tu_fixed_parent, tu_fixed_coarse)
  ) <- function(x, y) 5L

  fine <- tu_fixed_child(n = 2L)
  coarse <- tu_fixed_coarse(n = 4L)
  expect_equal(chronon_cardinality_fixed(fine, coarse), 10)
  expect_equal(chronon_cardinality(fine, coarse), 10)
  expect_equal(chronon_cardinality(coarse, fine), 1 / 10)
})

test_that("chronon_cardinality() uses inherited inverse methods", {
  tu_variable_parent <- new_time_unit("tu_variable_parent")
  tu_variable_child <- new_time_unit(
    "tu_variable_child",
    parent = tu_variable_parent
  )
  tu_variable_coarse <- new_time_unit("tu_variable_coarse")
  method(
    chronon_cardinality,
    list(tu_variable_parent, tu_variable_coarse)
  ) <- function(x, y, at = NULL) {
    5 + at
  }

  fine <- tu_variable_child(n = 1L)
  coarse <- tu_variable_coarse(n = 1L)
  expect_equal(chronon_cardinality(fine, coarse, at = 2), 7)
  expect_equal(chronon_cardinality(coarse, fine, at = 2), 1 / 7)
})

test_that("only fixed cardinality (and direct divmod) relationships form divmod graph edges", {
  tu_fixed_test_a <- S7::new_class("tu_fixed_test_a", parent = mt_unit)
  tu_fixed_test_b <- S7::new_class("tu_fixed_test_b", parent = mt_unit)
  tu_variable_test_a <- S7::new_class("tu_variable_test_a", parent = mt_unit)
  tu_variable_test_b <- S7::new_class("tu_variable_test_b", parent = mt_unit)

  method(chronon_cardinality_fixed, list(tu_fixed_test_a, tu_fixed_test_b)) <- function(x, y) 5L
  method(chronon_cardinality, list(tu_variable_test_a, tu_variable_test_b)) <- function(x, y, at = NULL) {
    if (is.null(at)) cli::cli_abort("requires `at`")
    5L
  }

  edge_exists <- function(graph, a, b) {
    ia <- vec_match(S7_class_id(a), graph$chr_classes)
    ib <- vec_match(S7_class_id(b), graph$chr_classes)
    if (is.na(ia) || is.na(ib)) return(FALSE)
    any(graph$edge_from == ia & graph$edge_to == ib) ||
      any(graph$edge_from == ib & graph$edge_to == ia)
  }

  # Both relationships are visible to the cardinality graph, used for
  # ordering/topology by chronon_glb() and time_parts().
  expect_true(edge_exists(chronon_cardinality_graph(), tu_fixed_test_a(1L), tu_fixed_test_b(1L)))
  expect_true(edge_exists(chronon_cardinality_graph(), tu_variable_test_a(1L), tu_variable_test_b(1L)))

  # Only the fixed relationship is safe to use for chronon_divmod() graph
  # traversal, since chronon_divmod_regular() calls chronon_cardinality()
  # without an `at`.
  expect_true(edge_exists(chronon_divmod_graph(), tu_fixed_test_a(1L), tu_fixed_test_b(1L)))
  expect_false(edge_exists(chronon_divmod_graph(), tu_variable_test_a(1L), tu_variable_test_b(1L)))
})

test_that("cardinality methods receive the calendar through intermediate units", {
  calendar <- new_calendar(
    fine = new_time_unit("tu_calendar_fine"),
    middle = new_time_unit("tu_calendar_middle"),
    coarse = new_time_unit("tu_calendar_coarse"),
    name = "cal_cardinality"
  )
  seen <- list()
  cardinality <- function(x, y) {
    seen[[length(seen) + 1L]] <<- list(time_calendar(x), time_calendar(y))
    2L
  }
  method(
    chronon_cardinality_fixed,
    list(calendar$fine, calendar$middle)
  ) <- cardinality
  method(
    chronon_cardinality_fixed,
    list(calendar$middle, calendar$coarse)
  ) <- cardinality
  inherited <- new_calendar(inherit = calendar, name = "cal_inherited")

  expect_equal(
    chronon_cardinality_fixed(inherited$fine(n = 1L), inherited$coarse(n = 1L)),
    4
  )
  expect_identical(seen, rep(list(list(inherited, inherited)), 2L))
})

test_that("chronon_cardinality() accepts a time point `at` across a multi-step path", {
  half_hour <- cal_gregorian$minute(30L)
  expect_equal(
    chronon_cardinality(half_hour, cal_gregorian$month(1L), at = yearmonth(as.Date("2024-02-01"))),
    29 * 48
  )
  expect_equal(
    chronon_cardinality(half_hour, cal_gregorian$year(1L), at = year(as.Date("2024-01-01"))),
    366 * 48
  )
})

test_that("chronon_cardinality() traverses an irregular path with whole units", {
  # quarter -> month -> day, not quarter -> year -> day (a quarter of a year)
  expect_equal(
    chronon_cardinality(cal_gregorian$day(1L), cal_gregorian$quarter(1L), at = date("2024-02-10")),
    91
  )
  expect_equal(
    chronon_cardinality(cal_gregorian$day(1L), cal_gregorian$quarter(1L), at = yearquarter("2024 Q2")),
    91
  )
  expect_equal(
    chronon_cardinality(
      cal_gregorian$hour(1L), cal_gregorian$quarter(1L),
      at = datetime("2024-02-10 00:00:00", tz = "UTC")
    ),
    91 * 24
  )
})

test_that("chronon_cardinality() keeps `at` aligned along a multi-step path", {
  # Symmetry454 year -> month -> week, with leap weeks in 2021 and 2026
  expect_equal(
    chronon_cardinality(cal_sym454$week(1L), cal_sym454$year(1L), at = 50:56),
    c(52, 53, 52, 52, 52, 52, 53)
  )
})

test_that("chronon_cardinality() errors for units that don't nest", {
  expect_error(
    chronon_cardinality(cal_isoweek$week(1L), cal_gregorian$quarter(1L), at = date("2024-02-10")),
    "Neither unit is finer than the other"
  )
  expect_error(
    chronon_cardinality(cal_isoweek$week(1L), cal_gregorian$month(1L), at = date("2024-02-10")),
    "Neither unit is finer than the other"
  )
})

test_that("chronon_cardinality() includes time zone transitions at a time point", {
  greg <- cal_gregorian
  ny <- date(c("2024-03-10", "2024-11-03", "2024-06-01"), tz = "America/New_York")
  day <- greg$day(1L)

  expect_equal(chronon_cardinality(greg$hour(1L), at = ny), c(23, 25, 24))
  expect_equal(chronon_cardinality(greg$hour(2L), at = ny), c(11.5, 12.5, 12))
  expect_equal(chronon_cardinality(greg$minute(1L), day, at = ny), c(23, 25, 24) * 60)
  expect_equal(chronon_cardinality(greg$second(1L), day, at = ny), c(23, 25, 24) * 3600)
  expect_identical(
    chronon_cardinality(greg$millisecond(1L), day, at = ny),
    c(23, 25, 24) * 3600000
  )
  expect_equal(chronon_cardinality(greg$hour(1L), greg$month(1L), at = ny), c(743, 721, 720))
  expect_equal(chronon_cardinality(day, greg$month(1L), at = ny), c(31, 30, 30))
  expect_equal(chronon_cardinality(greg$month(1L), greg$year(1L), at = ny), c(12, 12, 12))
  expect_equal(chronon_cardinality(day, greg$hour(1L), at = ny), 1 / c(23, 25, 24))

  # A half hour transition
  lord_howe <- date(c("2024-10-06", "2024-04-07"), tz = "Australia/Lord_Howe")
  expect_equal(chronon_cardinality(greg$hour(1L), at = lord_howe), c(23.5, 24.5))

  # The time zone of `y` is used over that of `at`
  expect_equal(
    chronon_cardinality(
      greg$hour(1L), greg$day(1L, tz = "America/New_York"),
      at = datetime("2024-03-10 12:00:00", tz = "UTC")
    ),
    23
  )

  # Each time point is measured in its own time zone
  expect_equal(chronon_cardinality(greg$hour(1L), day, at = c(ny, lord_howe)), c(23, 25, 24, 23.5, 24.5))
})

test_that("chronon_cardinality() ignores transitions without a zoned time point", {
  hour <- cal_gregorian$hour(1L)
  day <- cal_gregorian$day(1L, tz = "America/New_York")
  transition <- as.integer(as.Date("2024-03-10"))
  expect_equal(chronon_cardinality(hour, day), 24)
  expect_equal(chronon_cardinality(hour, day, at = transition), 24)
  expect_equal(chronon_cardinality(hour, at = as.Date("2024-03-10")), 24)
  expect_equal(chronon_cardinality(hour, at = date("2024-03-10", tz = "UTC")), 24)
})

test_that("chronon_cardinality() measures a coarser `x` at the time point", {
  expect_equal(
    chronon_cardinality(cal_gregorian$month(1L), at = as.Date(c("2024-02-10", "2023-02-10", NA))),
    1 / c(29, 28, NA)
  )
})

test_that("chronon_cardinality() gives one value for each time point", {
  hour <- cal_gregorian$hour(1L)
  expect_equal(chronon_cardinality(hour, at = as.Date(c("2024-03-10", "2024-03-11"))), c(24, 24))
  expect_equal(chronon_cardinality(hour, cal_gregorian$day(1L), at = date(character())), double())
  zoned <- date(c("2024-03-10", NA), tz = "America/New_York")
  expect_equal(chronon_cardinality(hour, at = zoned), c(23, NA))
})

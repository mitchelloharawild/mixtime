d <- as.Date("2024-03-15")
modes <- list(
  linear = yearmonth(d), cyclical = month_of_year(d),
  free = month_of_year(3L), duration = months(1L)
)

test_that("a mixtime can't combine different modes of time", {
  for (pair in utils::combn(names(modes), 2L, simplify = FALSE)) {
    x <- modes[[pair[1L]]]
    y <- modes[[pair[2L]]]
    expect_error(c(x, y), class = "mixtime_error_mixed_modes")
    expect_error(c(x[0L], y), class = "mixtime_error_mixed_modes")
    expect_error(vctrs::vec_c(x, y), class = "vctrs_error_incompatible_type")
    expect_error(vctrs::vec_cast(x, y), class = "vctrs_error_incompatible_type")
    expect_error(x[1L] <- y, class = "mixtime_error_mixed_modes")
    expect_error(x[[1L]] <- y, class = "mixtime_error_mixed_modes")
    expect_error(vctrs::vec_assign(x, 1L, y), class = "vctrs_error_incompatible_type")
    expect_error(class_mixtime(list(x@x[[1L]], y@x[[1L]])), "share one mode of time")
    xx <- c(x, x)
    expect_error(xx@x <- list(x@x[[1L]], y@x[[1L]]), "share one mode of time")
  }
})

test_that("different modes are found after mixed granularities", {
  expect_error(
    vctrs::vec_c(year(d), yearmonth(d), months(1L)),
    class = "mixtime_error_mixed_modes"
  )
  expect_error(c(months(1L), d), class = "mixtime_error_mixed_modes")
  expect_error(vctrs::vec_c(months(1L), d), class = "mixtime_error_mixed_modes")
})

test_that("different types of the same mode can be combined", {
  expect_length(c(year(d), yearmonth(d), d), 3L)
  expect_length(vctrs::vec_c(months(1L), days(2L)), 2L)
  expect_length(c(month_of_year(d), day_of_week(d)), 2L)
  expect_length(c(month_of_year(3L), day_of_week(2L)), 2L)
})

test_that("numbers take the unit of a single-typed mixtime", {
  for (combine in list(c, vctrs::vec_c)) {
    expect_equal(combine(months(1L), 5L), months(c(1L, 5L)))
    expect_equal(combine(months(1L), 5), months(c(1L, 5L)))
    expect_equal(combine(year(2024L), 2025L), year(2024:2025))
    expect_equal(combine(date(0L), 5L), date(c(0L, 5L)))
    expect_equal(combine(month_of_year(3L), 5L), month_of_year(c(3L, 5L)))
    expect_error(combine(months(1L), 1.5), class = "vctrs_error_cast_lossy")
    expect_error(combine(c(months(1L), days(1L)), 5L), class = "mixtime_error_ambiguous_number")
    expect_error(combine(month_of_year(d), 5L), class = "mixtime_error_ambiguous_number")
  }
  # The result doesn't depend on the order of the inputs
  expect_error(c(months(1L), 5L, days(1L)), class = "mixtime_error_ambiguous_number")
  expect_error(vctrs::vec_c(5L, months(1L), days(1L)), class = "mixtime_error_ambiguous_number")
  expect_equal(vctrs::vec_c(5L, months(1L)), months(c(5L, 1L)))

  x <- months(1:2)
  x[2L] <- 5L
  expect_equal(x, months(c(1L, 5L)))
})

test_that("missing values take the type of the mixtime", {
  for (x in c(modes, list(c(year(d), yearmonth(d)), c(months(1L), days(1L))))) {
    for (na in list(NA, NA_integer_, NA_real_)) {
      for (y in list(c(x, na), vctrs::vec_c(x, na))) {
        expect_identical(is.na(y), c(rep(FALSE, length(x)), TRUE))
        expect_identical(time_mode(y), time_mode(x))
        expect_length(y@x, length(x@x))
      }
    }
  }
  expect_equal(sort(c(months(2:1), NA)), months(1:2))
})

#' Cardinality between time granules
#'
#' This S7 generic function defines the calendrical relationships between two 
#' chronons, and is one of the building block for defining calendars in mixtime.
#' It calculates how many `x` chronons fit into the `y` chronon. Some chronon 
#' sizes are context-dependent (such as the number of days in a month),
#' and so an optional time point defined in terms of `y` chronons can be
#' provided with `at`.
#' 
#' @param x The finer time granule (e.g. `cal_gregorian$month(1L)`)
#' @param y The coarser time granule (e.g. `cal_gregorian$year(1L)`)
#' @param at Optional time point for context-dependent cardinality (e.g. a
#' `yearmonth()`, `date()` or `Date`), which is measured in the `y` chronon
#' containing it. If `y` is omitted, the chronon of `at` is used. Calendar
#' methods instead receive the number of `y` chronons since the epoch, which
#' has no time zone.
#' @param ... Additional arguments for methods.
#'
#' @return Numeric describing how many `x` time granules fit into `y` at time `at`,
#'   with one value for each time point in `at`.
#' 
#' @details
#' 
#' The methods are dispatched based on the shortest path along defined methods.
#' This allows for defining only the direct relationships between adjacent
#' time units, and relying on graph traversal to find how to convert between
#' more distant units. For example the number of seconds in an hour can be
#' calculated from the number of seconds in a minute and then number of minutes
#' in an hour.
#' 
#' If a method is defined for converting between time units of different 
#' calendar systems (e.g., Gregorian calendar days to Chinese calendar days),
#' then that method can be used to convert times at any granularity between the
#' two systems.
#' 
#' The time zone of `at` is used if `y` doesn't have one, so that daylight saving
#' and other changes of UTC offset are included in the result. Units shorter
#' than a day are counted by the time that elapses.
#' 
#' @examples
#' # There are 12 months in a year
#' with(cal_gregorian, chronon_cardinality(month(1L), year(1L)))
#' 
#' # There are 7 days in a week
#' with(cal_isoweek, chronon_cardinality(day(1L), week(1L)))
#' 
#' # There are 3600 seconds in an hour
#' with(cal_gregorian, chronon_cardinality(second(1L), hour(1L)))
#' 
#' # There are 18 "2 months" in 3 years
#' with(cal_gregorian, chronon_cardinality(month(2L), year(3L)))
#' 
#' # There are 365 days in 2025 (a common year)
#' chronon_cardinality(
#'   cal_gregorian$day(1L), at = year(as.Date("2025-01-01"))
#' )
#' 
#' # There are 366 days in 2024 (a leap year)
#' chronon_cardinality(
#'   cal_gregorian$day(1L), at = year(as.Date("2024-01-01"))
#' )
#' 
#' # There are 29 days in February 2024 (a leap year)
#' chronon_cardinality(
#'   cal_gregorian$day(1L), at = yearmonth(as.Date("2024-02-01"))
#' )
#' 
#' # There are 23 hours in the day that daylight saving starts
#' chronon_cardinality(
#'   cal_gregorian$hour(1L), at = date("2024-03-10", tz = "America/New_York")
#' )
#'
#' @export
chronon_cardinality <- S7::new_generic(
  "chronon_cardinality", c("x", "y"), 
  function(x, y = chronon_glb(at), at = NULL, ...) {
    # Time points are measured in their context, numbers by the calendar alone
    if (is.object(at) && (inherits(at, c("Date", "POSIXt")) ||
        inherits(at, "mixtime::mt_linear") || inherits(at, "mixtime::mixtime"))) {
      return(chronon_cardinality_at(x, y, at, ...))
    }
    S7::S7_dispatch()
  }
)

# Cardinality at time points `at`, including any changes in the context of `y`
# (e.g. a day has 23 hours when daylight saving starts).
chronon_cardinality_at <- function(x, y, at, ...) {
  if (inherits(at, "mixtime::mixtime")) {
    n <- vecvec::vecvec_apply(at, function(at) chronon_cardinality_at(x, y, at, ...))
    return(vecvec::unvecvec(n, ptype = double()))
  }

  # A coarser `x` is measured where `at` falls in `x`
  if (S7_class_id(x) != S7_class_id(y) &&
      chronon_graph_reachable(chronon_cardinality_graph(), y, x)) {
    return(1 / chronon_cardinality_at(y, x, at, ...))
  }

  y <- granule_inherit_props(y, chronon_glb(at))
  i <- floor_ulp(chronon_convert(at, y, allow_indeterminate = FALSE))
  n <- chronon_cardinality(x, y, at = i, ...)
  if (chronon_is_local(y)) {
    return(rep_len(n, length(i)))
  }

  start <- chronon_to_utc(y, i)
  end <- chronon_to_utc(y, i + 1)
  if (chronon_shift_is_exact(y, x)) {
    return((end - start) * chronon_cardinality(x, tu_utc_second()))
  }
  unit <- S7::set_props(chronon_in_context(x, y), n = 1L)
  (chronon_from_utc(unit, end, discrete = TRUE) -
    chronon_from_utc(unit, start, discrete = TRUE)) / x@n
}

#' Fixed cardinality between time granules
#'
#' A restricted variant of [chronon_cardinality()] for time granule pairs
#' whose relationship is a constant, context-independent number (e.g., 60
#' seconds in a minute, 24 hours in a day). Unlike `chronon_cardinality()`,
#' methods for this generic do not receive (and must not need) an `at` time
#' point. Methods should ignore the granule sizes (`n`) of `x` and `y`, and
#' return the number of unit (`n = 1L`) `x` granules that fit within one unit
#' `y` granule. The generic scales this by the requested granule sizes.
#'
#' Defining a method for `chronon_cardinality_fixed()` automatically provides
#' a `chronon_cardinality()` method for the pair, and marks the relationship
#' as safe to use for [chronon_divmod()]'s graph traversal, where variable
#' (context-dependent) cardinalities cannot be used since no `at` is available
#' mid-traversal.
#'
#' @inheritParams chronon_cardinality
#'
#' @return A single number describing how many `x` time granules fit into a
#'   `y` time granule.
#'
#' @keywords internal
#' @export
chronon_cardinality_fixed <- S7::new_generic(
  "chronon_cardinality_fixed",
  c("x", "y"),
  # Methods give the unit granule ratio, scaled here by the granule sizes.
  function(x, y, ...) S7::S7_dispatch() * y@n / x@n
)

#' Test whether the cardinality between time granules is fixed
#'
#' Tests whether the number of `x` time granules in a `y` time granule is a
#' constant (e.g. 12 months in a year, 24 hours in a day), or instead depends
#' on where in time it is measured (e.g. 28 to 31 days in a month, 52 or 53
#' weeks in a year). A fixed cardinality can be found with
#' [chronon_cardinality()] alone, while an irregular one also needs a time
#' point `at`.
#'
#' The cardinality is fixed when the granules are of the same time unit, or are
#' connected only by [chronon_cardinality_fixed()] relationships. Granules with
#' no relationship between them don't have a fixed cardinality.
#'
#' @inheritParams chronon_cardinality
#'
#' @return A single logical value.
#'
#' @examples
#' # There are always 12 months in a year
#' with(cal_gregorian, chronon_cardinality_is_fixed(month(1L), year(1L)))
#'
#' # The number of days in a month varies
#' with(cal_gregorian, chronon_cardinality_is_fixed(day(1L), month(1L)))
#'
#' # The order of the granules doesn't matter
#' with(cal_gregorian, chronon_cardinality_is_fixed(day(1L), hour(1L)))
#'
#' @export
chronon_cardinality_is_fixed <- function(x, y) {
  S7_class_id(x) == S7_class_id(y) ||
    chronon_fixed_reachable(x, y) ||
    chronon_fixed_reachable(y, x)
}

# #' @rdname chronon_cardinality
method(chronon_cardinality, list(mt_unit, mt_unit)) <- function(x, y, at = NULL, ...) {
  # Check if x and y are the same class
  if (S7_class_id(x) == S7_class_id(y)) {
    return(y@n/x@n)
  }

  # Use a registered fixed-cardinality method if available.
  if (chronon_has_method(chronon_cardinality_fixed, x, y)) {
    return(chronon_cardinality_fixed(x, y))
  }
  if (chronon_has_method(chronon_cardinality_fixed, y, x)) {
    return(1 / chronon_cardinality_fixed(y, x))
  }

  # Try to find a method with arguments swapped
  if (chronon_has_method(chronon_cardinality, y, x)) {
    # Matching inverse method found, use it with inversion.
    # TODO: Convert at to x units?
    return(1 / chronon_cardinality(y, x, at = at, ...))
  }

  # No specific method defined between these classes
  # Attempt graph traversal to find a sequence of methods
  # Cardinality is only meaningful when one unit nests within the other, so
  # only monotone paths are used. Units that are neither finer nor coarser
  # than each other (e.g. weeks and months) are only connected via a common
  # finer unit, so their ratio isn't a count.
  path <- S7_graph_dispatch(chronon_cardinality_graph(), y, x, monotone = TRUE)
  if (is.null(path)) {
    check_cardinality_comparable(x, y)
  }

  path[[1]] <- y
  path[[length(path)]] <- x
  # Initialise intermediate classes with 1L and adjacent properties
  path[c(-1, -length(path))] <- lapply(path[c(-1, -length(path))], function(tu){
    # Ideally inherit from `x`, but if incomplete inherit from `y`
    granule_inherit_props(granule_inherit_props(new_granule(tu, 1L, calendar = NULL), x), y)
  })
  
  result <- path[[1]]
  for (i in seq(2, length.out = length(path)-1)) {
    ## QUESTION: Why does this not work with `generic` instead of `chronon_cardinality`? S7 bug?

    result <- chronon_cardinality(path[[i]], result, at, ...)
    # Class the result with the next class in the path
    result <- S7::set_props(path[[i]], n = result, .check = FALSE)
  }

  result@n
  # vec_data(result)
}

# #' @rdname chronon_cardinality_fixed
method(chronon_cardinality_fixed, list(mt_unit, mt_unit)) <- function(x, y) {
  # Same time unit: always one unit granule in another.
  if (S7_class_id(x) == S7_class_id(y)) {
    return(1)
  }

  # No specific method defined between these classes.
  # Attempt graph traversal using only registered fixed-cardinality edges,
  # multiplying the unit-granule cardinalities along the path.
  path <- S7_graph_dispatch(chronon_cardinality_fixed_graph(), y, x)

  result <- 1
  for (i in seq(2, length.out = length(path) - 1)) {
    fine <- new_granule(path[[i]], 1L, calendar = attr(x, "calendar", exact = TRUE))
    coarse <- new_granule(path[[i - 1]], 1L, calendar = attr(y, "calendar", exact = TRUE))
    # Allow the fixed cardinality method to be defined in either direction.
    result <- result * if (!chronon_has_method(chronon_cardinality_fixed, fine, coarse)) {
      1 / chronon_cardinality_fixed(coarse, fine)
    } else {
      chronon_cardinality_fixed(fine, coarse)
    }
  }
  result
}

# Errors for units that neither nest within each other, distinguishing these
# from units that aren't connected by any registered methods.
check_cardinality_comparable <- function(x, y) {
  # Unconnected units get S7_graph_dispatch()'s more specific error.
  S7_graph_dispatch(chronon_cardinality_graph(), y, x)
  cli::cli_abort(
    c(
      "Cannot compute the number of {unit_name(x)} in {unit_name(y)}.",
      "x" = "Neither unit is finer than the other, so they don't nest within each other.",
      "i" = "Use a common finer unit instead, such as {unit_name(chronon_glb_impl(list(x, y)))}."
    ),
    call = NULL
  )
}

# Irregular cardinalities depend on where in time they're measured. Without a
# time point `at` (e.g. when converting a duration, which has no position)
# there is nothing to measure against, so error rather than guess.
check_cardinality_at <- function(at, x, y) {
  if (is.null(at)) {
    stop(
      sprintf(
        "The number of %s in %s requires the time context `at`.",
        unit_name(x), unit_name(y)
      ),
      call. = FALSE
    )
  }
}

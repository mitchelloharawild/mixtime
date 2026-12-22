#' Constructor for mixtime vectors
#' 
#' Creates a `mixtime` vector, which can contain time points of different 
#' granularities (e.g. monthly and quarterly) in a single vector via `vecvec`.
#' 
#' @param x A mixtime time vector (e.g. created with [mt_linear()]) to wrap in a mixtime class.
#' 
#' @return A `mixtime` object. Its elements can have different granularities, but share one [mode of time][time_mode()].
#' 
#' @export
new_mixtime <- function(x = mt_linear()) {
  stopifnot(inherits(x, "mixtime::mt_time"))
  new_mixtime_parts(list(x))
}

#' Create a mixtime vector
#'
#' A mixtime is a vector which describes a point in time, or a [duration()]. It uses a calendar
#' definition to translate a vector of numbers into a point in time.
#'
#' @param data A vector of time values. This can be a character vector (e.g. "2024-01-01"),
#'  a numeric vector (e.g. seconds since epoch), or a time class (e.g. Date, POSIXct, yearmonth, etc.).
#' @param chronon A time granule object representing the smallest indivisible time granule (chronon) for the mixtime. This is used to interpret the numeric values in `data` and to define the time resolution of the mixtime. If not provided, it will be inferred from `data`.
#' @param cycle An optional time granule object representing the cycle for cyclical time. This is used to define the repeating cycle for cyclical time representations (e.g. day-of-week, month-of-year). If not provided, the mixtime will be treated as linear time.
#' @param discrete A logical indicating whether the time values should be treated as discrete (integer) or continuous (fractional). This affects how numeric values are interpreted and how time arithmetic is performed. Defaults to the time domain of `data`, see [time_domain()].
#' 
#' @return A `mixtime` object representing the time values in `data` according to the specified `chronon` and `cycle`.
#' 
#' @examples
#' # Create a mixtime for today
#' mixtime(Sys.Date())
#' 
#' # Create a mixtime for the current date and time
#' mixtime(Sys.time())
#' 
#' # Convert time from tsibble classes to mixtime
#' mixtime(tsibble::yearmonth("2024 Jan"))
#' 
#' # Create a mixtime for the time of day (cyclical time)
#' mixtime(Sys.time(), cycle = cal_gregorian$day(1L))
#' 
#' # Specify a timezone for the chronon
#' mixtime(Sys.time(), chronon = cal_gregorian$second(1L, tz = Sys.timezone()))
#' mixtime(Sys.time(), chronon = cal_gregorian$second(1L, tz = "Pacific/Honolulu"))
#' mixtime(Sys.time(), chronon = cal_gregorian$second(1L, tz = "Australia/Melbourne"))
#' 
#' # Dates (and all granularities) can have timezones
#' mixtime(Sys.time(), chronon = cal_gregorian$day(1L, tz = Sys.timezone()), discrete = TRUE)
#' mixtime(Sys.time(), chronon = cal_gregorian$day(1L, tz = "Pacific/Honolulu"), discrete = TRUE)
#' mixtime(Sys.time(), chronon = cal_gregorian$day(1L, tz = "Australia/Melbourne"), discrete = TRUE)
#' 
#' # Continuous time tracks progress within the chronon
#' mixtime(Sys.time(), chronon = cal_gregorian$day(1L, tz = Sys.timezone()), discrete = FALSE)
#' 
#' # Mixtime can combine different granularities and timezones in a vector
#' now <- Sys.time()
#' c(
#'   # Datetime (second chronon) in UTC
#'   mixtime(now),
#'   # Date (minute chronon) in local timezone
#'   mixtime(now, chronon = cal_gregorian$minute(1L, tz = Sys.timezone())),
#'   # Month (month chronon) in UTC
#'   mixtime(now, chronon = cal_gregorian$month(1L))
#' )
#' @export
mixtime <- function(data, chronon = time_chronon(data), cycle = time_cycle(data),
                    discrete = !length(data) || any(time_is_discrete(data))) {
  # The default chronon is derived from `data`, so it already has the data's
  # properties and doesn't need to inherit them from chronon_glb(data).
  chronon_from_data <- missing(chronon)

  # An all-NA logical (e.g. an empty column read from a file) is missing time
  if (is.logical(data) && all(is.na(data))) data <- rep(NA_integer_, length(data))

  mode <- time_mode(data)

  # Durations stay as durations, unless a cycle is requested
  if (identical(mode, mt_duration)) data <- as_duration(data)
  is_duration <- missing(cycle) && identical(mode, mt_duration)
  if (is_duration && chronon_from_data) {
    return(if (missing(discrete)) data else duration(data, discrete = discrete))
  }

  # Handle duration-based chronon and cycle inputs
  if (is_mixtime(chronon)) {
    if (length(chronon@x) > 1L) {
      cli::cli_abort(
        c(
          "mixtime() currently only supports singular granule chronons",
          i = "To mix chronons, combine several mixtime vectors with {.fun c}."
        ),
        call = NULL
      )
    }
    chronon_duration <- chronon@x[[1L]]
    chronon <- attr(chronon_duration, "chronon")
    if (length(chronon_duration) == 1L) {
      # Scale the granule by the chronon duration (e.g. 3 months -> 3 * month(1L))
      chronon@n <- chronon@n * as.numeric(chronon_duration)
    }
  }
  if (is_mixtime(cycle)) {
    if (length(cycle@x) > 1L) {
      cli::cli_abort(
        c(
          "mixtime() currently only supports singular granule cycles",
          i = "To mix cycles, combine several mixtime vectors with {.fun c}."
        ),
        call = NULL
      )
    }
    cycle_duration <- cycle@x[[1L]]
    if (anyNA(cycle_duration)) {
      cycle <- NULL
    } else {
      cycle <- attr(cycle_duration, "chronon")
      if (length(cycle_duration) == 1L) {
        # Scale the granule by the cycle duration (e.g. 3 months -> 3 * month(1L))
        cycle@n <- cycle@n * as.numeric(cycle_duration)
      }
    }
  }
  
  # Add default granule properties if not given in chronon or cycle
  if (!chronon_from_data) {
    chronon <- granule_inherit_props(chronon, chronon_glb(data))
  }
  if (!is.null(cycle)) {
    cycle <- granule_inherit_props(cycle, chronon)
  }

  # Validate time granules
  if (!inherits(chronon, "mixtime::mt_unit")) {
    cli::cli_abort("{.var chronon} must be a time granule object.", call. = FALSE)
  }
  if (!is.null(cycle) && !inherits(cycle, "mixtime::mt_unit")) {
    cli::cli_abort("{.var cycle} must be a time granule object.", call. = FALSE)
  }

  if (is_duration) {
    return(duration(data, !!chronon, discrete = discrete))
  }

  # Underspecified cyclical time has no position on the timeline to convert
  if (identical(mode, mt_cyclical_free)) {
    if (is.null(cycle)) {
      cli::cli_abort(
        c(
          "Can't convert underspecified cyclical time to linear time.",
          i = "Which cycle the time is in isn't known, so it has no position on the timeline.",
          i = "Use {.fn time_compose} to combine it with linear time (e.g. a year and a month of the year)."
        ),
        class = "mixtime_error_free_cyclical",
        call = NULL
      )
    }
    data <- cyclical_free_convert(data, chronon, cycle, discrete = discrete)
    return(new_mixtime(new_mt_time(class = mode, data, chronon = chronon, cycle = cycle)))
  }

  # Parse text data
  if (is.character(data)) {
    if (identical(class(chronon)[1L], "mixtime::mt_unit")) {
      cli::cli_abort(
        c(
          "Can't create a {.cls mixtime} from text without knowing its time unit.",
          i = "Supply {.arg chronon} (e.g. {.code cal_gregorian$day(1L)}) or parse with {.fn time_parse} and a {.arg format}."
        ),
        call = NULL
      )
    }
    return(time_parse(data, chronon = chronon, cycle = cycle, discrete = discrete))
  } else {
    # Apply origin offset for numeric data
    if (!is_mixtime(data) && is.numeric(data) && (epoch <- chronon_epoch(chronon)) != 0L) {
      data <- data - epoch
    }

    # Cast from Date, POSIXct, etc.
    if (!is.numeric(data) || !is.null(attributes(data))) {
      data <- chronon_convert(
        data,
        chronon,
        discrete = discrete,
        allow_indeterminate = FALSE
      )
    }
  }

  new_mixtime(
    if (is.null(cycle)) {
      new_mt_time(class = mt_linear, data, chronon = chronon)
    } else {
      new_mt_time(class = mt_cyclical, data, chronon = chronon, cycle = cycle)
    }
  )
}

#' Check if an object is a mixtime
#'
#' Tests whether `x` inherits from the `mixtime` class.
#'
#' @param x An object to test.
#'
#' @return A scalar logical: `TRUE` if `x` is a `mixtime` vector, `FALSE`
#'   otherwise.
#'
#' @seealso [as_mixtime()] to coerce objects to `mixtime`,
#'   [mixtime()] to construct a `mixtime`.
#'
#' @examples
#' is_mixtime(Sys.Date())
#' is_mixtime(mixtime(Sys.Date()))
#'
#' @export
is_mixtime <- function(x) {
  inherits(x, "mixtime::mixtime")
}

#' @method Summary mixtime::mixtime
#' @export
`Summary.mixtime::mixtime` <- function(..., na.rm = FALSE) {
  if (!.Generic %in% c("min", "max", "range")) {
    # Durations are magnitudes, so they keep the summaries of their data
    # (e.g. `sum()`). These aren't meaningful for points in time.
    if (all(vapply(list(...), is_duration_mixtime, logical(1L)))) {
      return(NextMethod())
    }
    cli::cli_abort(
      c(
        "{.fn {(.Generic)}} is not supported for {.cls mixtime} vectors.",
        i = "Only {.fn min}, {.fn max} and {.fn range} are defined for time."
      ),
      call = NULL
    )
  }

  # Combine all inputs into a single (possibly mixed chronon) mixtime.
  dots <- list(...)
  if (!is_mixtime(dots[[1L]])) dots[[1L]] <- mixtime(dots[[1L]])
  x <- do.call(c, dots)
  n_out <- if (.Generic == "range") 2L else 1L

  missing <- is.na(x)
  if (na.rm) {
    x <- x[!missing]
  } else if (any(missing)) {
    return(vctrs::vec_init(x, n_out))
  }

  if (!length(x)) {
    cli::cli_warn(
      "No non-missing arguments to {.fn {(.Generic)}}; returning {.code NA}.",
      call = NULL
    )
    return(vctrs::vec_init(x, n_out))
  }

  # Order by time, which handles mixed chronons via a common chronon. Each
  # result keeps its own chronon (and so time class).
  ord <- order(x)
  x[switch(
    .Generic,
    min = ord[1L],
    max = ord[length(ord)],
    range = ord[c(1L, length(ord))]
  )]
}

method(c, class_mixtime) <- function(...) {
  dots <- unname(rlang::list2(...))
  is_mt <- vapply(dots, is_mixtime, logical(1L))
  # Cast to the mixtime inputs' type, so numbers are read in its unit.
  if (!all(is_mt)) {
    to <- vctrs::vec_ptype_common(!!!dots[is_mt])
    dots[!is_mt] <- lapply(dots[!is_mt], vec_cast_to_mixtime, to = to)
  }
  check_one_time_mode(unlist(lapply(dots, function(v) v@x), recursive = FALSE))
  do.call(utils::getS3method("c", "vecvec::vecvec"), dots)
}

# vecvec stores an assigned value as a new part without casting or validating
# it, so cast it to `x`'s type and check its mode first.
#' @export
`[<-.mixtime::mixtime` <- function(x, i, ..., value) {
  if (!is_mixtime(value)) value <- vec_cast_to_mixtime(value, to = x)
  check_one_time_mode(c(x@x, value@x))
  NextMethod()
}

#' @export
`[[<-.mixtime::mixtime` <- function(x, i, ..., value) {
  if (!is_mixtime(value)) value <- vec_cast_to_mixtime(value, to = x)
  check_one_time_mode(c(x@x, value@x))
  NextMethod()
}

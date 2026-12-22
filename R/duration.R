#' Duration vectors
#' 
#' `duration()` creates a vector of durations with a specified chronon.
#' Durations represent a fixed span of time measured in a given time granule
#' (e.g., 3 months, 5 days), without reference to a specific point in time.
#' 
#' @param data A time vector of duration magnitudes, or an existing
#'  [duration()], [base::difftime] or [lubridate::period()] vector to convert to
#'  `chronon` granules.
#' @param chronon A time granule expression representing the chronon, evaluated
#'  in the context of `calendar`. Use unquoted expressions like `month(1L)` or
#'  `day(1L)`. Chronons from a specific calendar can also be used (e.g.
#'  `cal_gregorian$month(1L)`). Defaults to the time chronon of the input
#'  `data` (`time_chronon(data)`).
#' @param discrete Logical. If `TRUE`, returns integer durations counting whole
#'   granules, rounding towards zero (discrete time domain). If `FALSE`, returns
#'   fractional durations (continuous time domain). Defaults to the domain of
#'   `data`, see [time_domain()].
#' @param calendar Calendar system used to evaluate `chronon`. Defaults to
#'   `time_calendar(data)` for existing time objects. Common options include
#'   [cal_gregorian] and [cal_isoweek].
#'
#' @return A `mixtime` vector containing an `mt_duration` vector.
#'
#' @seealso
#' - [new_duration_fn()] for creating reusable duration functions
#' - [cal_gregorian], [cal_isoweek] for calendar systems
#'
#' @examples
#' # A duration of 3 months
#' duration(3L, cal_gregorian$month(1L))
#'
#' # A vector of durations in days
#' duration(1:7, cal_gregorian$day(1L))
#'
#' # Convert a duration of 4 days into weeks
#' duration(days(4), cal_isoweek$week(1L), discrete = FALSE)
#' duration(days(4), cal_isoweek$week(1L), discrete = TRUE)
#'
#' # Durations from other packages
#' duration(as.difftime(c(12, 36), units = "hours"))
#' duration(as.difftime(36, units = "hours"), cal_gregorian$day(1L), discrete = FALSE)
#'
#' @export
duration <- function(
  data, chronon = time_chronon(data),
  discrete = !length(data) || any(time_is_discrete(data)),
  calendar = time_calendar(data)
) {
  data <- as_duration(data)
  if (missing(chronon) && is_duration_mixtime(data)) {
    # Durations keep their own chronon(s) and domain(s) by default
    if (missing(discrete)) return(data)
    chronon <- attr(data@x[[1L]], "chronon")
  } else {
    # Evaluate chronon and cycle with a calendar mask
    quo_chronon <- enquo(chronon)
    chronon <- eval_tidy(quo_chronon, data = calendar, env = emptyenv())
  }

  if (!inherits(chronon, "mixtime::mt_unit")) {
    cli::cli_abort("{.var chronon} must be a time granule object.", call. = FALSE)
  }

  # Convert an existing duration (mixtime or a bare duration vector) into
  # the requested chronon.
  if (is_duration_mixtime(data)) {
    if (length(data@x) > 1L) {
      cli::cli_abort(
        c(
          "{.fn duration} currently only supports converting durations with a single chronon.",
          i = "To combine several chronons, combine several duration vectors with {.fun c}."
        ),
        call = NULL
      )
    }
    raw <- data@x[[1L]]
    from_chronon <- attr(raw, "chronon")
    cardinality <- tryCatch(
      chronon_cardinality(chronon, from_chronon),
      error = function(e) {
        cli::cli_abort(
          c(
            "Can't convert a duration with a chronon of {.val {time_granule_label(from_chronon)}} to one of {.val {time_granule_label(chronon)}}.",
            i = "Their ratio depends on where in the calendar the duration falls, but a duration has no anchor to resolve that against.",
            i = "Convert a {.cls mixtime} time point instead, which carries the calendar context this conversion needs."
          ),
          call = NULL,
          parent = e
        )
      }
    )
    x <- as.numeric(raw) * cardinality
    # Discrete durations count whole granules, so a partial granule of either
    # sign is dropped (-4 days is 0 weeks, not -1).
    if (discrete) x <- as.integer(trunc(round_ulp(x)))
    return(new_mixtime(new_mt_time(class = mt_duration, x, chronon = chronon)))
  }

  if (inherits(data, "mixtime::mt_time")) {
    cli::cli_abort(
      c(
        "{.var data} already has a chronon of {.val {time_granule_label(attr(data, 'chronon'))}}, but it isn't a duration.",
        i = "{.fn duration} converts duration vectors; use {.fn mixtime} to convert time points."
      ),
      call = NULL
    )
  }

  if (!is.numeric(data)) {
    cli::cli_abort("{.var data} must be a numeric vector.", call. = FALSE)
  }
  new_mixtime(new_mt_time(class = mt_duration, data, chronon = chronon))
}

# Whether `x` is a mixtime made only of durations.
is_duration_mixtime <- function(x) {
  is_mixtime(x) && length(x@x) > 0L && all(vapply(x@x, S7_inherits, logical(1L), mt_duration))
}

# Convert bare durations and those of other packages into a mixtime duration.
# Anything else is returned unchanged.
as_duration <- S7::new_generic("as_duration", "x")

method(as_duration, class_any) <- function(x) x

method(as_duration, mt_duration) <- function(x) new_mixtime(x)

method(as_duration, S7::new_S3_class("difftime")) <- function(x) {
  chronon <- switch(
    units(x),
    secs = cal_gregorian$second(1L),
    mins = cal_gregorian$minute(1L),
    hours = cal_gregorian$hour(1L),
    days = cal_gregorian$day(1L),
    weeks = cal_isoweek$week(1L)
  )
  new_duration(whole_to_integer(as.numeric(x)), chronon)
}

# {hms} times are a time of day, unless any are outside of a day
method(as_duration, S7::new_S3_class(c("hms", "difftime"))) <- function(x) {
  s <- as.numeric(x, units = "secs")
  if (!any(s < 0 | s >= 86400, na.rm = TRUE)) return(x)
  new_duration(whole_to_integer(s), cal_gregorian$second(1L))
}

method(as_duration, class_Period) <- function(x) {
  # Seconds are the data of a period, and its other units are attributes
  slots <- c(
    list(second = as.vector(unclass(x))),
    attributes(x)[c("minute", "hour", "day", "month", "year")]
  )
  size <- matrix(as.numeric(unlist(slots)), ncol = 6L, dimnames = list(NULL, names(slots)))

  # Zero and missing periods have no units, so they use the units of the rest
  used <- is.na(size) | size != 0
  blank <- !rowSums(used) | rowSums(is.na(size)) == ncol(size)
  shared <- unique(used[!blank, , drop = FALSE])
  if (nrow(shared) != 1L) shared <- colnames(size) == "second"
  used[blank, ] <- rep(shared, each = sum(blank))

  # Total each combination of units in its finest unit (e.g. 1H 30M is 90 minutes)
  key <- apply(used, 1L, function(u) paste(colnames(size)[u], collapse = " "))
  if (!length(key)) key <- "second"
  groups <- split(seq_len(nrow(size)), factor(key, unique(key))[seq_len(nrow(size))])
  parts <- lapply(names(groups), function(units) {
    totals <- lapply(strsplit(units, " ")[[1L]], function(unit) {
      new_duration(size[groups[[units]], unit], cal_gregorian[[unit]](1L))
    })
    total <- tryCatch(
      Reduce(`+`, totals),
      error = function(e) {
        cli::cli_abort(
          c(
            "Can't convert a period of {.field {strsplit(units, ' ')[[1L]]}}s into a duration.",
            i = "The length of the larger units in the finest unit depends on when the period occurs."
          ),
          call = NULL
        )
      }
    )@x[[1L]]
    new_duration(whole_to_integer(vec_data(total)), attr(total, "chronon"))
  })
  if (length(parts) == 1L) return(parts[[1L]])
  do.call(c, parts)[order(unlist(groups))]
}

# Internal duration constructor for numeric `data` and a granule `chronon` that
# are known to be valid. Skips duration()'s calendar masking and conversion of
# existing durations, which internal callers (e.g. time_chronon() methods)
# don't need.
new_duration <- function(data, chronon) {
  new_mixtime(new_mt_time(class = mt_duration, data, chronon = chronon))
}

#' Duration function factory
#' 
#' `new_duration_fn()` creates a duration function for a specified chronon. A
#' chronon is the smallest indivisible time unit (e.g., days, months) that
#' defines what the numeric magnitudes in the resulting duration vector
#' represent.
#' 
#' @param chronon A bare call for a time unit object representing the chronon
#'   (e.g., `month(1L)`, `day(1L)`).
#' @param default_calendar A default calendar used to resolve the time units
#'   if they don't exist in the calendar of the input data (e.g.,
#'   `cal_gregorian`).
#' 
#' @return A function used to create duration vectors with a specific chronon.
#'   The returned function accepts:
#'   \describe{
#'     \item{`data`}{A numeric vector of duration magnitudes.}
#'     \item{`calendar`}{A calendar system used to evaluate `chronon`. Defaults
#'       to `time_calendar(data)`.}
#'     \item{`...`}{Additional arguments passed to the chronon (e.g., `tz` for
#'       timezones).}
#'   }
#' 
#' @seealso 
#' - [duration()] for creating duration vectors directly
#' - [cal_gregorian], [cal_isoweek] for calendar systems
#' 
#' @examples
#' # Create a months duration function
#' months <- new_duration_fn(month(1L), default_calendar = cal_gregorian)
#' months(1:6)
#' 
#' # Create a days duration function
#' days <- new_duration_fn(day(1L), default_calendar = cal_gregorian)
#' days(1:7)
#' 
#' @export
new_duration_fn <- function(chronon, default_calendar = cal_gregorian) {
  chronon <- rlang::new_quosure(
    enexpr(chronon), 
    env = rlang::as_data_mask(default_calendar)
  )
  function(
    data, calendar = time_calendar(data), ...
  ) {
    # Add tz / loc to chronon
    chronon <- quo_add_dots(chronon, ...)

    duration(data, chronon = !!chronon, calendar = calendar)
  }
}

#' Duration helper functions
#'
#' Convenience functions for creating duration vectors of common time units.
#' Each function wraps [new_duration_fn()] for its respective chronon.
#'
#' @inheritParams duration
#' @param ... Additional arguments passed to the chronon (e.g. `tz` for
#'   timezones).
#'
#' @return A `mixtime` vector containing an `mt_duration` vector.
#'
#' @seealso
#' - [new_duration_fn()] for creating custom duration functions
#' - [duration()] for creating duration vectors directly
#' - [cal_gregorian], [cal_isoweek] for calendar systems
#'
#' @examples
#' years(3L)
#' quarters(2L)
#' months(6L)
#' weeks(4L)
#' days(7L)
#' hours(12L)
#' minutes(30L)
#' seconds(45L)
#' milliseconds(500L)
#'
#' @name duration_helpers
NULL

#' @rdname duration_helpers
#' @export
years <- new_duration_fn(year(1L))

#' @rdname duration_helpers
#' @export
quarters <- new_duration_fn(quarter(1L))

#' @rdname duration_helpers
#' @export
months <- new_duration_fn(month(1L))

#' @rdname duration_helpers
#' @export
weeks <- new_duration_fn(week(1L), default_calendar = cal_isoweek)

#' @rdname duration_helpers
#' @export
days <- new_duration_fn(day(1L))

#' @rdname duration_helpers
#' @export
hours <- new_duration_fn(hour(1L))

#' @rdname duration_helpers
#' @export
minutes <- new_duration_fn(minute(1L))

#' @rdname duration_helpers
#' @export
seconds <- new_duration_fn(second(1L))

#' @rdname duration_helpers
#' @export
milliseconds <- new_duration_fn(millisecond(1L))

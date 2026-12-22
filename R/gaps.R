#' Find gaps in time
#'
#' * `time_gaps()` finds the start, end and size of each gap in a time vector.
#' * `time_is_ordered()` checks if time is strictly increasing.
#'
#' @param x A `mixtime` vector of linear time. For `time_gaps()`, other time
#'   classes (e.g. `Date`) need to be converted first, as their chronon depends
#'   on their spacing.
#' @param range The first and last time points to find gaps between, with the
#'   same chronon as `x`. This must include all of `x`. By default, only gaps
#'   within `x` are found.
#'
#' @details
#' A gap is one or more chronons missing between consecutive time points. For
#' example, dates observed weekly have gaps of 6 days, but no gaps once converted
#' with [yearweek()]. Chronons are consecutive across daylight saving changes.
#'
#' `time_gaps()` needs discrete time of a single chronon, which is strictly
#' increasing and has no missing values.
#'
#' `time_is_ordered()` also accepts other time classes, continuous time and mixed
#' chronons. Mixed chronons are ordered as described in [mixtime-order].
#'
#' @return
#' * `time_gaps()` returns a data frame with a row for each gap, and columns: the
#'   first (`from`) and last (`to`) missing time point, and the number of missing
#'   time points (`n`).
#' * `time_is_ordered()` returns `TRUE` or `FALSE`.
#'
#' @seealso [time_is_complete_at()] to find incomplete granules, such as years
#'   with missing months.
#'
#' @examples
#' x <- yearmonth("2020 Jan") + c(0L, 1L, 4L)
#'
#' gaps <- time_gaps(x)
#' gaps
#'
#' # Every time point in the gaps
#' rep(gaps$from, gaps$n) + sequence(gaps$n) - 1L
#'
#' # Include time missing from the end of the year
#' time_gaps(x, range = yearmonth(c("2020 Jan", "2020 Dec")))
#'
#' # Dates observed weekly
#' time_gaps(yearweek(date("2020-01-01") + c(0L, 7L, 28L)))
#'
#' time_is_ordered(x)
#' time_is_ordered(rev(x))
#'
#' @export
time_gaps <- function(x, range = base::range(x)) {
  time <- time_counts(x)
  if (is.unsorted(time$n, strictly = TRUE)) {
    cli::cli_abort(
      c(
        "{.arg x} must be strictly increasing.",
        i = "Sort {.arg x} by time, and remove any repeated time points."
      )
    )
  }
  if (!length(time$n) && missing(range)) {
    return(data_frame(from = x, to = x, n = integer()))
  }

  limits <- time_counts(range, "range")
  if (length(limits$n) != 2L || is.unsorted(limits$n)) {
    cli::cli_abort("{.arg range} must be the first and last time points, in order.")
  }
  if (!is.null(time$ptype)) {
    chronon <- attr(time$ptype, "chronon")
    limits_chronon <- attr(limits$ptype, "chronon")
    if (!granule_identical(chronon, limits_chronon)) {
      cli::cli_abort(
        c(
          "{.arg range} must have the same chronon as {.arg x}.",
          i = "{.arg x} has {.cls {time_granule_label(chronon)}} chronons.",
          i = "{.arg range} has {.cls {time_granule_label(limits_chronon)}} chronons.",
          i = "The time zones must also match."
        )
      )
    }
  }

  # Time points either side of each possible gap
  n <- c(limits$n[1L] - 1, time$n, limits$n[2L] + 1)
  if (is.unsorted(n, strictly = TRUE)) {
    cli::cli_abort("{.arg range} must include all of {.arg x}.")
  }
  size <- diff(n) - 1
  i <- which(size > 0)
  if (any(size[i] > .Machine$integer.max)) {
    cli::cli_abort("A gap has too many missing time points to count.")
  }
  data_frame(
    from = new_mixtime(vec_restore(as.integer(n[i] + 1), limits$ptype)),
    to = new_mixtime(vec_restore(as.integer(n[i + 1L] - 1), limits$ptype)),
    n = as.integer(size[i])
  )
}

#' @rdname time_gaps
#' @export
time_is_ordered <- function(x) {
  if (!is_mixtime(x)) x <- as_mixtime(x)
  if (!all(vapply(x@x, S7_inherits, logical(1L), mt_linear))) {
    cli::cli_abort("{.arg x} must be linear time.")
  }
  if (anyNA(x)) cli::cli_abort("{.arg x} can't have missing values.")
  !is.unsorted(xtfrm(x), strictly = TRUE)
}

# The chronon counts of discrete linear time, as doubles to avoid overflow, and
# the empty time vector they're restored to.
time_counts <- function(x, arg = "x", call = rlang::caller_env()) {
  if (!is_mixtime(x)) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a {.cls mixtime} vector, not {.obj_type_friendly {x}}.",
        i = "Convert it to a specific chronon first, such as with {.fn date} or {.fn yearmonth}."
      ),
      call = call
    )
  }
  if (!all(vapply(x@x, S7_inherits, logical(1L), mt_linear))) {
    cli::cli_abort("{.arg {arg}} must be linear time.", call = call)
  }
  if (length(x@x) > 1L) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must have a single chronon.",
        i = "Use each chronon of {.arg {arg}} separately."
      ),
      call = call
    )
  }
  if (!length(x@x)) return(list(n = numeric(), ptype = NULL))
  if (anyNA(x)) {
    cli::cli_abort("{.arg {arg}} can't have missing values.", call = call)
  }
  x <- vecvec::unvecvec(x)
  if (!is.integer(vec_data(x))) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be discrete time.",
        i = "Continuous time doesn't have consecutive time points."
      ),
      call = call
    )
  }
  list(n = as.numeric(vec_data(x)), ptype = vec_ptype(x))
}

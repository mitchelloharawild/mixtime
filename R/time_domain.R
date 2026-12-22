#' Identify the domain of time
#'
#' Time is either in the discrete or continuous time domain. Discrete times are
#' *spans* which cover the whole of their chronon (e.g. the day 2020-01-01),
#' while continuous times are *instants* (e.g. noon on 2020-01-01).
#'
#' `time_domain()` is a generic function, so other packages can add methods to
#' set the domain of their time classes. It is used by [mixtime()],
#' [linear_time()], [cyclical_time()] and [duration()] to choose whether the
#' result is discrete, unless their `discrete` argument is provided. The result
#' is discrete if any of the data are: every instant is within a span, but which
#' instant of a span is meant is indeterminate.
#'
#' The domain of common time classes is:
#'
#' - `mixtime`: discrete if stored as integers, and continuous if stored as doubles.
#' - Numbers: discrete for integers (`1L`), and continuous for doubles (`1`).
#' - [base::POSIXct], [base::difftime], `lubridate::period()` and `hms::hms()`:
#'   discrete if every value is a whole number of its unit (seconds for
#'   datetimes), and otherwise continuous.
#' - [base::Date] and any other class: discrete.
#'
#' This is not the time domain of signal processing, which is contrasted with
#' the frequency domain.
#'
#' @param x A time object.
#'
#' @return `time_domain()` returns a character vector the same length as `x`, of
#'   `"discrete"` or `"continuous"`. `time_is_discrete()` and
#'   `time_is_continuous()` return logical vectors the same length as `x`.
#'
#' @seealso [time_chronon()] and [time_cycle()] for the granules of time.
#'
#' @examples
#' time_domain(Sys.Date())
#' time_domain(Sys.time())
#'
#' x <- c(year(2020L), year(2020.5))
#' time_domain(x)
#' time_is_discrete(x)
#' time_is_continuous(x)
#'
#' @export
time_domain <- S7::new_generic("time_domain", "x", function(x) S7::S7_dispatch())

method(time_domain, class_mixtime) <- vecvec::vecvec_apply_fn(time_domain, character())

method(time_domain, mt_time) <- function(x) {
  rep.int(if (is.integer(vec_data(x))) "discrete" else "continuous", length(x))
}

method(time_domain, class_any) <- function(x) {
  rep.int(if (is.double(x) && !is.object(x)) "continuous" else "discrete", length(x))
}

method(time_domain, S7::new_S3_class("POSIXt")) <- function(x) {
  s <- as.numeric(as.POSIXct(x))
  rep.int(if (all(is_whole_ulp(s), na.rm = TRUE)) "discrete" else "continuous", length(s))
}

method(time_domain, S7::new_S3_class("difftime")) <- function(x) {
  time_domain(whole_to_integer(as.numeric(x)))
}

method(time_domain, class_Period) <- function(x) time_domain(as_duration(x))

#' @rdname time_domain
#' @export
time_is_discrete <- function(x) time_domain(x) == "discrete"

#' @rdname time_domain
#' @export
time_is_continuous <- function(x) time_domain(x) == "continuous"

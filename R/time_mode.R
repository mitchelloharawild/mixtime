#' Identify the mode of time
#'
#' The mode of time describes how time is anchored to the timeline, and so how
#' it can be ordered and compared. Time is either linear, cyclical or a duration.
#'
#' `time_mode()` is a generic function, so other packages can add methods to set
#' the mode of their time classes. It is used by [mixtime()] to choose the type
#' of time vector to create. The modes of time are:
#'
#' - Linear ([mt_linear]): a point on the timeline (e.g. 2020-01-01).
#' - Cyclical: a position within a repeating cycle. This is either located
#'   ([mt_cyclical]) if the enclosing cycle is known (e.g. the month of the year
#'   of 2020-01-01), or underspecified ([mt_cyclical_free]) if it isn't (e.g.
#'   March of any year).
#' - Duration ([mt_duration]): an amount of time without an anchor (e.g. 3 days).
#'
#' All elements of a mixtime share one mode of time, so combining different modes
#' (e.g. with [c()]) is an error. They have no common order or distance, so are
#' best stored in separate vectors or columns.
#'
#' `hms::hms()` times are an underspecified time of day, unless any are outside
#' of a day (e.g. 25 hours) in which case they are all durations.
#'
#' This is not the statistical mode (the most common value), or the storage
#' [mode()] of an object.
#'
#' @param x A time object.
#'
#' @return The class of time vector for the mode of `x`: [mt_linear],
#'   [mt_cyclical], [mt_cyclical_free] or [mt_duration]. If the mode of `x` is
#'   unknown (e.g. for numbers and text), their parent class [mt_time] is
#'   returned.
#'
#' @seealso [time_is_linear()], [time_is_cyclical()], [time_is_cyclical_free()]
#'   and [time_is_duration()] to test the mode of each value, and [time_domain()]
#'   for the time domain.
#'
#' @examples
#' identical(time_mode(Sys.Date()), mt_linear)
#' identical(time_mode(month_of_year(Sys.Date())), mt_cyclical)
#' identical(time_mode(month_of_year(3)), mt_cyclical_free)
#' identical(time_mode(as.difftime(1, units = "hours")), mt_duration)
#'
#' @export
time_mode <- S7::new_generic("time_mode", "x", function(x) S7::S7_dispatch())

method(time_mode, class_any) <- function(x) mt_time

method(time_mode, class_mixtime) <- function(x) {
  if (length(x@x)) time_mode(x@x[[1L]]) else mt_time
}

method(time_mode, mt_linear) <- function(x) mt_linear
method(time_mode, mt_cyclical) <- function(x) mt_cyclical
method(time_mode, mt_cyclical_free) <- function(x) mt_cyclical_free
method(time_mode, mt_duration) <- function(x) mt_duration

# Linear time classes from base R, {tsibble} and {zoo}
for (cls in c("Date", "POSIXt", "yearquarter", "yearmonth", "yearweek", "yearqtr", "yearmon")) {
  method(time_mode, S7::new_S3_class(cls)) <- function(x) mt_linear
}
rm(cls)

# Durations from base R and {lubridate}
method(time_mode, S7::new_S3_class("difftime")) <- function(x) mt_duration
method(time_mode, class_Period) <- function(x) mt_duration

# {hms} times are a time of day, unless any are outside of a day
method(time_mode, S7::new_S3_class(c("hms", "difftime"))) <- function(x) {
  s <- as.numeric(x, units = "secs")
  if (any(s < 0 | s >= 86400, na.rm = TRUE)) mt_duration else mt_cyclical_free
}

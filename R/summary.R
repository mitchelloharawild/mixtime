# The start and end of each time in UTC seconds. A discrete time spans its
# chronon, and a continuous time starts and ends at the same instant.
time_span_seconds <- function(x) {
  bound <- function(width) {
    vecvec::unvecvec(vecvec::vecvec_apply(x, function(part) {
      chronon <- attr(part, "chronon")
      value <- vec_data(part)
      if (is.integer(value)) value <- value + width
      # Time without a unit is only comparable with itself
      if (S7_class_id(chronon) == S7_class_id(mt_unit)) return(as.double(value))
      as.double(chronon_to_utc(chronon, as.double(value)))
    }), ptype = double())
  }
  list(start = bound(0), end = bound(1))
}

# Continuous linear time from UTC seconds, in the finest common chronon of `x`.
time_from_seconds <- function(s, x) {
  chronon <- chronon_glb(x)
  if (S7_class_id(chronon) != S7_class_id(mt_unit)) {
    s <- chronon_from_utc(chronon, s, discrete = FALSE)
  }
  new_mixtime(new_mt_time(class = mt_linear, as.double(s), chronon = chronon))
}

# Durations as numbers of their finest common chronon.
duration_magnitude <- function(x) {
  common <- chronon_glb(x)
  vecvec::unvecvec(vecvec::vecvec_apply(x, function(part) {
    as.double(vec_data(part)) * chronon_cardinality(common, attr(part, "chronon"))
  }), ptype = double())
}

# Positions in a cycle wrap around, so they have no order or average.
check_not_cyclical <- function(x, fn) {
  if (!any(time_is_cyclical(x) | time_is_cyclical_free(x), na.rm = TRUE)) return(invisible())
  cli::cli_abort(
    c(
      "Can't compute {.fn {fn}} of cyclical time.",
      "x" = "Positions in a cycle wrap around, so they have no order or average."
    ),
    class = if (any(time_is_cyclical_free(x))) "mixtime_error_free_cyclical",
    call = NULL
  )
}

#' Averages and quantiles of time
#'
#' Summarise the location of linear time and durations.
#'
#' The mean is always continuous time. Discrete times span their chronon, so
#' their mean is the average of all the time they cover: the midpoint of each
#' span, weighted by its duration. For example, the mean of a year is halfway
#' through it, and 31 days of January have more weight than 28 days of February.
#' Continuous times are instants, which are weighted equally.
#'
#' The median and quantiles are values of `x` where possible. Quantiles between
#' two different values are continuous time (or durations), interpolated between
#' the midpoints of the values.
#'
#' Cyclical time has no mean or quantiles, since its positions wrap around.
#'
#' @param x,object A `mixtime` vector of linear time or durations.
#' @param na.rm If `TRUE`, missing values are removed.
#' @param probs,names,type See [stats::quantile()].
#' @param ... Additional arguments for methods.
#'
#' @return A `mixtime` vector. `summary()` gives a list of the minimum,
#'   quartiles, median, mean and maximum, with the number of missing values.
#'
#' @examples
#' x <- yearmonth(as.Date("2024-01-01")) + 0:3
#' mean(x)
#' median(x)
#' quantile(x)
#' summary(x)
#'
#' # A mean is weighted by the duration of each time
#' mean(c(year(2024L), yearmonth(as.Date("2025-01-01"))))
#'
#' mean(days(1:4))
#'
#' @name mixtime-summary
#' @aliases mean.mixtime median.mixtime quantile.mixtime summary.mixtime
NULL

#' @rdname mixtime-summary
#' @usage \method{mean}{`mixtime::mixtime`}(x, ..., na.rm = FALSE)
#' @method mean mixtime::mixtime
#' @export
`mean.mixtime::mixtime` <- function(x, ..., na.rm = FALSE) {
  check_not_cyclical(x, "mean")
  if (na.rm) x <- x[!is.na(x)]
  if (!length(x) || anyNA(x)) return(vctrs::vec_init(x, 1L))
  if (is_duration_mixtime(x)) {
    return(new_duration(mean(duration_magnitude(x)), chronon_glb(x)))
  }

  span <- time_span_seconds(x)
  mid <- (span$start + span$end) / 2
  if (any(is.infinite(mid))) return(time_from_seconds(mean(mid), x))
  duration <- span$end - span$start
  if (any(duration > 0) && any(duration == 0)) {
    cli::cli_abort(
      c(
        "Can't compute {.fn mean} of both time spans and instants.",
        "x" = "Discrete time is weighted by its duration, but continuous time has none.",
        "i" = "Convert {.arg x} to continuous time with {.code discrete = FALSE}."
      ),
      call = NULL
    )
  }
  if (!any(duration > 0)) duration[] <- 1
  # Average relative to the first time, for precision
  s <- mid[1L] + sum((mid - mid[1L]) * duration) / sum(duration)
  time_from_seconds(s, x)
}

#' @rdname mixtime-summary
#' @usage \method{quantile}{`mixtime::mixtime`}(x, probs = seq(0, 1, 0.25), na.rm = FALSE,
#'   names = TRUE, type = 7, ...)
#' @exportS3Method stats::quantile "mixtime::mixtime"
`quantile.mixtime::mixtime` <- function(
  x, probs = seq(0, 1, 0.25), na.rm = FALSE, names = TRUE, type = 7, ...
) {
  check_not_cyclical(x, "quantile")
  if (na.rm) {
    x <- x[!is.na(x)]
  } else if (anyNA(x)) {
    cli::cli_abort("Missing values are not allowed if {.arg na.rm} is {.val {FALSE}}.", call = NULL)
  }
  x <- x[order(x)]

  # Quantiles of the ranks give the two values to interpolate, and their weights
  rank <- stats::quantile(as.numeric(seq_along(x)), probs, names = names, type = type, ...)
  position <- round_ulp(as.numeric(rank))
  lower <- floor(position)
  weight <- position - lower
  out <- x[lower]

  is_duration <- is_duration_mixtime(x)
  if (is_duration) {
    mid <- duration_magnitude(x)
  } else {
    span <- time_span_seconds(x)
    mid <- (span$start + span$end) / 2
  }
  between <- which(weight > 0 & mid[lower] != mid[pmin(lower + 1, length(x))])
  if (length(between)) {
    from <- mid[lower[between]]
    value <- from + weight[between] * (mid[lower[between] + 1] - from)
    out[between] <- if (is_duration) {
      new_duration(value, chronon_glb(x))
    } else {
      time_from_seconds(value, x)
    }
  }
  names(out) <- base::names(rank)
  out
}

#' @rdname mixtime-summary
#' @usage \method{median}{`mixtime::mixtime`}(x, na.rm = FALSE, ...)
#' @exportS3Method stats::median "mixtime::mixtime"
`median.mixtime::mixtime` <- function(x, na.rm = FALSE, ...) {
  check_not_cyclical(x, "median")
  if (!na.rm && anyNA(x)) return(vctrs::vec_init(x, 1L))
  stats::quantile(x, 0.5, na.rm = na.rm, names = FALSE)
}

#' @rdname mixtime-summary
#' @usage \method{summary}{`mixtime::mixtime`}(object, ...)
#' @method summary mixtime::mixtime
#' @export
`summary.mixtime::mixtime` <- function(object, ...) {
  if (any(time_is_cyclical(object) | time_is_cyclical_free(object), na.rm = TRUE)) {
    return(structure(
      c(Length = length(object), Class = "mixtime", Mode = "cyclical"),
      class = c("summaryDefault", "table")
    ))
  }
  missing <- is.na(object)
  x <- object[!missing]
  q <- stats::quantile(x, names = FALSE)
  out <- list(
    Min. = q[1L], `1st Qu.` = q[2L], Median = q[3L], Mean = mean(x),
    `3rd Qu.` = q[4L], Max. = q[5L]
  )
  if (any(missing)) out[["NA's"]] <- sum(missing)
  structure(out, class = "mixtime_summary")
}

#' @export
format.mixtime_summary <- function(x, ...) {
  vapply(unclass(x), function(value) format(value), character(1L))
}

#' @export
print.mixtime_summary <- function(x, ...) {
  print(format(x), quote = FALSE)
  invisible(x)
}

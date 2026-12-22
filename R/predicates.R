#' Check the time type of values
#'
#' Test whether elements of a `mixtime` vector are linear, cyclical,
#' underspecified cyclical, or durations.
#'
#' These helpers return a logical vector the same length as `x` identifying the
#' type of time represented by each element. `time_is_cyclical()` and
#' `time_is_cyclical_free()` are distinct: located cyclical time (e.g.
#' [month_of_year()] of a real date) knows its enclosing cycle (which year),
#' while underspecified cyclical time (e.g. bare `month_of_year(3)`) doesn't.
#' See [cyclical_time()] for the differences.
#'
#' @param x A time object (typically a `mixtime` vector).
#' @param ... Additional arguments for methods.
#'
#' @return A logical vector the same length as `x`.
#'
#' @examples
#' time_is_linear(c(yearmonth(0), year(2020)))
#' time_is_cyclical(month_of_year(as.Date("2020-01-01")))
#' time_is_duration(months(0:2))
#' time_is_cyclical_free(month_of_year(3))
#'
#' @seealso [time_mode()] for the mode of a whole vector, and [time_is_discrete()] and [time_is_continuous()] for the time domain.
#'
#' @name is_time
#' @export
time_is_linear <- S7::new_generic("time_is_linear", "x")
method(time_is_linear, class_mixtime) <- vecvec::vecvec_apply_fn(time_is_linear, logical())
method(time_is_linear, class_any) <- function(x) rep.int(identical(time_mode(x), mt_linear), length(x))
method(time_is_linear, mt_linear) <- function(x) rep.int(TRUE, length(x))

#' @rdname is_time
#' @export
time_is_cyclical <- S7::new_generic("time_is_cyclical", "x")
method(time_is_cyclical, class_mixtime) <- vecvec::vecvec_apply_fn(time_is_cyclical, logical())
method(time_is_cyclical, class_any) <- function(x) rep.int(identical(time_mode(x), mt_cyclical), length(x))
method(time_is_cyclical, mt_cyclical) <- function(x) rep.int(TRUE, length(x))

#' @rdname is_time
#' @export
time_is_cyclical_free <- S7::new_generic("time_is_cyclical_free", "x")
method(time_is_cyclical_free, class_mixtime) <- vecvec::vecvec_apply_fn(time_is_cyclical_free, logical())
method(time_is_cyclical_free, class_any) <- function(x) rep.int(identical(time_mode(x), mt_cyclical_free), length(x))
method(time_is_cyclical_free, mt_cyclical_free) <- function(x) rep.int(TRUE, length(x))

#' @rdname is_time
#' @export
time_is_duration <- S7::new_generic("time_is_duration", "x")
method(time_is_duration, class_mixtime) <- vecvec::vecvec_apply_fn(time_is_duration, logical())
method(time_is_duration, class_any) <- function(x) rep.int(identical(time_mode(x), mt_duration), length(x))
method(time_is_duration, mt_duration) <- function(x) rep.int(TRUE, length(x))
method(time_is_duration, class_Period) <- function(x) rep.int(TRUE, length(x))
method(time_is_duration, S7::new_S3_class("difftime")) <- function(x) rep.int(TRUE, length(x))
method(time_is_duration, S7::new_S3_class(c("hms", "difftime"))) <- function(x) rep.int(identical(time_mode(x), mt_duration), length(x))
method(time_is_cyclical_free, S7::new_S3_class(c("hms", "difftime"))) <- function(x) !time_is_duration(x)

#' Test whether time is determinate at a granule's precision
#'
#' `time_is_determinate_at()` tests, for each element of a `mixtime` vector, whether
#' the time point is well-defined at the precision of `granule`.
#'
#' Discrete (integer) time cannot resolve a granule finer than its own chronon (a
#' `year()` has no determinate month), so those elements are `FALSE`. Continuous
#' (fractional) time tracks progress within its chronon and so resolves finer
#' granules exactly (0% through 2020 is 0% through January), giving `TRUE`.
#' Coarser-or-equal granules are always determinate. Missing (`NA`) and infinite
#' times give `NA`.
#'
#' @param x A time object (typically a `mixtime` vector).
#' @param granule The time granule whose precision to test, given as a granule
#'   generator (e.g. `cal_gregorian$month`) or a sized time unit (e.g.
#'   `cal_gregorian$month(1L)`).
#' @param ... Additional arguments for methods.
#'
#' @return A logical vector the same length as `x`.
#'
#' @examples
#' # Discrete: a year has no determinate month
#' time_is_determinate_at(year(2020L), cal_gregorian$month(1L))
#'
#' # Continuous: 0% through 2020 is 0% through January
#' time_is_determinate_at(year(2020), cal_gregorian$month(1L))
#'
#' # A coarser granule is always determinate
#' time_is_determinate_at(yearmonth(as.Date("2020-02-01")), cal_gregorian$year(1L))
#'
#' @export
time_is_determinate_at <- S7::new_generic(
  "time_is_determinate_at", "x",
  function(x, granule, ...) S7::S7_dispatch()
)
method(time_is_determinate_at, class_mixtime) <-
  vecvec::vecvec_apply_fn(time_is_determinate_at, logical())
method(time_is_determinate_at, class_any) <- function(x, granule, ...) {
  time_is_determinate_at(as_mixtime(x), granule, ...)
}
method(time_is_determinate_at, mt_time) <- function(x, granule, ...) {
  # Coerce a bare granule generator (e.g. cal_gregorian$month) into a unit.
  if (!inherits(granule, "mixtime::mt_unit")) granule <- granule(1L)

  ok <- chronon_is_determinate_at(
    attr(x, "chronon"), granule, discrete = is.integer(vec_data(x))
  )
  out <- rep(ok, length(x))
  # A missing or infinite time is not a determinate instant of any granule.
  out[is.na(x) | is.infinite(vec_data(x))] <- NA
  out
}

# Whether time of `chronon` is determinate at `granule`: the rule behind
# time_is_determinate_at(), shared with callers that only have chronons.
# Continuous (fractional) time tracks progress within its chronon and so
# resolves any finer granule exactly; discrete (integer) time cannot subdivide
# below its chronon, so a granule it doesn't nest within is indeterminate.
chronon_is_determinate_at <- function(chronon, granule, discrete) {
  !discrete || chronon_nests_in(chronon, granule)
}

#' Test whether a granule is completed at a time point
#'
#' `time_is_complete_at()` tests, for each element of a `mixtime` vector, whether
#' the coarser `granule` that element falls into is fully observed *by the vector
#' as a whole* -- that is, whether every finer chronon making up that granule is
#' present somewhere in `x`.
#'
#' Unlike [time_is_determinate_at()], completeness is a collective property: an
#' element is `TRUE` only when the other elements needed to fill its granule are
#' also present. For example, in `year(1L)` the months of `2020 Jan : 2020 Oct`
#' are all `FALSE` (November and December are missing, so 2020 is incomplete),
#' whereas in `2020 Jan : 2021 Mar` the twelve months of 2020 are `TRUE` (they
#' complete 2020) while the three months of 2021 remain `FALSE`.
#'
#' A granule equal to `x`'s own chronon is completed by each point on its own
#' (`TRUE`). A granule finer than `x` cannot be completed by coarser points
#' (`FALSE`). Missing (`NA`) and infinite times give `NA`.
#'
#' Completeness is only defined within a single time granularity. Mixed-type
#' `mixtime` vectors (e.g. months alongside days) are not yet supported and
#' raise an error.
#'
#' @inheritParams time_is_determinate_at
#'
#' @return A logical vector the same length as `x`.
#'
#' @seealso [time_is_determinate_at()]
#'
#' @examples
#' # 2020 Jan : 2020 Oct does not complete the year -> all FALSE
#' time_is_complete_at(yearmonth(as.Date("2020-01-01")) + 0:9, cal_gregorian$year(1L))
#'
#' # 2020 Jan : 2021 Mar completes 2020 (TRUE) but not 2021 (FALSE)
#' time_is_complete_at(yearmonth(as.Date("2020-01-01")) + 0:14, cal_gregorian$year(1L))
#'
#' @export
time_is_complete_at <- S7::new_generic(
  "time_is_complete_at", "x",
  function(x, granule, ...) S7::S7_dispatch()
)
method(time_is_complete_at, class_mixtime) <- function(x, granule, ...) {
  # Completeness is only defined within a single granularity: mixed types (e.g.
  # months alongside days) would each fill different granules, which is not yet
  # implemented. `x@x` holds one part per distinct time type.
  if (length(x@x) > 1L) {
    cli::cli_abort(
      c(
        "{.fn time_is_complete_at} does not yet support mixed-granularity {.cls mixtime} vectors.",
        i = "To compute completeness within each granularity, include grouping over the `time_chronon()`."
      ),
      call = NULL
    )
  }
  if (length(x@x) == 0L) return(logical())
  time_is_complete_at(x@x[[1L]], granule, ...)
}
method(time_is_complete_at, class_any) <- function(x, granule, ...) {
  time_is_complete_at(as_mixtime(x), granule, ...)
}
method(time_is_complete_at, mt_time) <- function(x, granule, ...) {
  # Coerce a bare granule generator (e.g. cal_gregorian$year) into a unit.
  if (!inherits(granule, "mixtime::mt_unit")) granule <- granule(1L)
  chronon <- attr(x, "chronon")
  granule <- granule_inherit_props(granule, chronon)

  xd <- vec_data(x)
  out <- logical(length(x))
  # A missing or infinite time completes no granule.
  special <- is.na(x) | is.infinite(xd)
  out[special] <- NA
  keep <- !special
  if (!any(keep)) return(out)

  # Completeness only applies when x is finer than (or equal to) the granule: a
  # granule finer than x's chronon cannot be filled by coarser points.
  if (!chronon_nests_in(chronon, granule)) {
    out[keep] <- FALSE
    return(out)
  }

  # Chronon position of each observation and the granule instance it falls into.
  pos <- floor(xd[keep])
  g <- chronon_convert_impl(pos, chronon, granule, discrete = TRUE)
  grp <- unique(g)

  # A granule instance is complete when the distinct x chronons observed within
  # it reach the number of x chronons between its start and the next one's.
  bounds <- floor_ulp(
    chronon_convert_impl(c(grp, grp + 1), granule, chronon, discrete = FALSE)
  )
  expected <- bounds[-seq_along(grp)] - bounds[seq_along(grp)]
  observed <- vapply(
    split(pos, match(g, grp)),
    function(p) length(unique(p)),
    integer(1L)
  )
  complete <- observed >= expected

  out[keep] <- complete[match(g, grp)]
  out
}
#' Extract timezone from an object
#'
#' Generic function to extract the timezone from objects that have timezone information.
#'
#' @param x An object with timezone information.
#' @param ... Additional arguments passed to methods.
#'
#' @return A character vector representing the timezone of each time point
#'   (e.g., "America/New_York", "UTC").
#'
#' @examples
#' tz_name(Sys.time())
#' tz_name(as.POSIXct("2024-06-15 12:00:00", tz = "America/New_York"))
#'
#' @export
tz_name <- S7::new_generic("tz_name", "x")
S7::method(tz_name, class_mixtime) <- function(x) {
  as.character(vecvec::vecvec_apply(x, tz_name))
}
S7::method(tz_name, mt_time) <- function(x) {
  rep_len(tz_name(attr(x, "chronon")), length(x))
}
S7::method(tz_name, mt_tz_unit) <- function(x) x@tz
S7::method(tz_name, S7::class_POSIXt) <- function(x) {
  rep_len(attr(x, "tzone") %||% NA_character_, length(x))
}
S7::method(tz_name, S7::class_any) <- function(x) {
  rep_len(NA_character_, length(x))
}

#' Get timezone offset
#'
#' Returns the UTC offset for a given datetime in its specified timezone.
#'
#' @param x A time class coercible to POSIXt with an associated time zone.
#' @param ... Additional arguments passed to methods.
#'
#' @return A `mixtime` duration vector of offsets from UTC in the same chronon
#'   (e.g. seconds for POSIXt, days for dates, etc.)
#' @export
#'
#' @examples
#' tz_offset(as.POSIXct(Sys.time(), tz = Sys.timezone()))
#' tz_offset(as.POSIXct("2024-06-15 12:00:00", tz = "America/New_York"))
tz_offset <- S7::new_generic("tz_offset", "x")
S7::method(tz_offset, S7::class_POSIXt) <- function(
  x,
  tz = tz_name(time_chronon(x)),
  ...
) {
  duration(
    get_tz_offset(x, tz),
    chronon = cal_gregorian$second(1L, tz = tz[1L])
  )
}
S7::method(tz_offset, S7::class_Date) <- function(x, ...) {
  duration(rep.int(0, length(x)), chronon = cal_gregorian$day(1L))
}
method(tz_offset, class_mixtime) <- vecvec::vecvec_apply_fn(tz_offset)
method(tz_offset, mt_time) <- function(
  x,
  tz = tz_name(attr(x, "chronon")),
  ...
) {
  # A bare `mt_duration`, not a `mixtime`: the `mixtime` method combines these
  # granule by granule, and wrapping each one would nest a mixtime inside it.
  chronon <- attr(x, "chronon")
  new_mt_time(class = mt_duration, tz_offset_impl(as.numeric(x), chronon, tz), chronon = chronon)
}

tz_offset_impl <- function(x, chronon, tz = tz_name(chronon)) {
  # Naive and UTC time has no time zone offsets
  if (is.na(tz) || tz == "UTC") {
    return(rep(0, length(x)))
  }

  tu_s <- tu_utc_second()
  time_s <- chronon_to_utc(chronon, x)
  offset_s <- tz_offset_at(time_s, tz)
  nz_offset <- !is.na(offset_s) & offset_s != 0
  if (!any(nz_offset)) {
    return(rep(0, length(x)))
  }
  offset_s[nz_offset] <- offset_s[nz_offset] *
    chronon_cardinality(
      chronon,
      tu_s,
      time_s[nz_offset]
    )
  offset_s
}

# --- time zone context ----------------------------------------------------------
#
# A zoned chronon's stored value is its bucket's rank plus the elapsed fraction
# of the bucket. A bucket starts where the local label changes or a whole label
# repeats, so skipped labels have no rank and partly skipped or repeated labels
# are shorter or longer buckets. A rank is its label less the `ahead` of its
# period of constant UTC offset (see tz_periods_build()).
#
# A naive or UTC zone has no offsets, so its values are local and use the
# defaults (R/chronon_context.R).

tz_has_offset <- function(chronon) {
  tz <- chronon@tz
  !is.na(tz) && tz != "UTC"
}

# UTC offset (seconds) in effect at UTC instants `s`.
tz_offset_at <- function(s, tz) {
  s <- as.double(s)
  s[!is.finite(s)] <- NA_real_
  as.double(get_tz_offset(s, tz))
}

# The label of `chronon` containing local times `s` (seconds). Labels of fixed
# length are found by arithmetic, and others (e.g. months) through the graph.
tz_label_at <- function(chronon, s, info = tz_unit_info(chronon)) {
  if (info$fixed) {
    floor_ulp((s - info$origin) / info$seconds)
  } else {
    chronon_convert_graph(s, tu_utc_second(), chronon, discrete = TRUE)
  }
}

# The local time (seconds) at which labels of `chronon` start, the inverse of
# tz_label_at(). Each distinct label is converted through the graph once.
tz_label_start <- function(chronon, label, info = tz_unit_info(chronon)) {
  if (info$fixed) {
    info$origin + label * info$seconds
  } else {
    distinct <- unique(label)
    chronon_convert_graph(distinct, chronon, tu_utc_second())[match(label, distinct)]
  }
}

# Periods cover at most the years 1000 to 4000, and the outermost extend beyond.
tz_periods_bounds <- c(-30610224000, 64060588800)

# The periods of constant UTC offset of `chronon` covering times `s` (UTC or
# local seconds) and the buckets they are in.
tz_periods <- function(chronon, s = NULL, info = tz_unit_info(chronon)) {
  s <- s[is.finite(s)]
  if (!length(s)) s <- 0
  # Units up to a day also cover 1970, where `ahead` is anchored
  s <- range(s, if (!info$long) 0)
  # Margin for the buckets next to `s` and readings a day from their instant
  pad <- 2 * info$nominal + 172800
  # Times beyond the bounds are in the outermost periods
  lo <- min(max(s[1L] - pad, tz_periods_bounds[1L]), tz_periods_bounds[2L] - 1)
  hi <- max(min(s[2L] + pad, tz_periods_bounds[2L]), lo + 1)
  tz_periods_build(chronon, lo, hi, info)
}

tz_unit_cache <- new.env(parent = emptyenv())

# How `chronon` measures time, whatever its time zone: the length of its labels
# in `seconds` (NA if they vary, e.g. months), the local start of label 0 (its
# `origin`), roughly how long labels are (`nominal`), and whether
# * labels are `fixed` in length, of at least a second;
# * it `divides_second`, so ranks count UTC time (offsets are whole seconds); and
# * it is `long`, over a day, so ranks are labels.
tz_unit_info <- function(chronon) {
  attrs <- attributes(chronon)
  attrs <- attrs[setdiff(names(attrs), c("class", "_S7_version", "_S7_class", "calendar", "tz"))]
  key <- paste(c(class(chronon)[[1L]], names(attrs), unlist(attrs, use.names = FALSE)), collapse = "|")
  info <- tz_unit_cache[[key]]
  if (is.null(info)) {
    seconds <- chronon_fixed_seconds(chronon)
    starts <- chronon_convert_graph(c(0, 1), chronon, tu_utc_second())
    info <- list(
      seconds = seconds,
      origin = starts[1L],
      nominal = starts[2L] - starts[1L],
      fixed = !is.na(seconds) && seconds >= 1,
      divides_second = !is.na(seconds) && seconds <= 1 &&
        abs(1 / seconds - round(1 / seconds)) < 1e-9,
      long = is.na(seconds) || seconds > 86400
    )
    tz_unit_cache[[key]] <- info
  }
  info
}

# Each period has its UTC `begin` and `offset`. Ranks of `long` units are labels,
# as no offset changes by a whole one, so these only need the latest local time
# `reached` by the end of each period. Others have `ahead` (labels gained over
# ranks) or `held` rank (time set back within a bucket), and the rank of the
# `last` bucket.
tz_periods_build <- function(chronon, lo, hi, info = tz_unit_info(chronon)) {
  tr <- get_tz_transitions(lo, hi, chronon@tz)
  change <- tr$offset_before != tr$offset_after
  t <- tr$time[change]
  before <- tr$offset_before[change]
  after <- tr$offset_after[change]

  offset <- c(if (length(t)) before[1L] else tz_offset_at(lo, chronon@tz), after)
  if (info$long) {
    return(list(begin = c(-Inf, t), offset = offset, reached = cummax(t + before)))
  }

  # Labels either side of each transition, and whether it is at their boundary
  end_label <- tz_label_at(chronon, t + before, info)
  at_end <- tz_label_start(chronon, end_label, info) == t + before
  end_label <- end_label - at_end
  next_label <- tz_label_at(chronon, t + after, info)
  at_start <- tz_label_start(chronon, next_label, info) == t + after

  # Time set back by less than a whole label stays in the bucket in progress
  first_whole <- next_label + !at_start
  whole <- tz_label_start(chronon, first_whole + 1, info) <= t + before
  partial <- after < before & !whole
  new_bucket <- next_label != end_label | (at_end & at_start)
  gain <- c(0, cumsum(ifelse(partial, 0, next_label - end_label - new_bucket)))

  # `ahead` gains the label jump less any new bucket, from the offset at 1970
  k <- findInterval(0, c(-Inf, t))
  ahead <- trunc(offset[k] / info$seconds) + gain - gain[k]

  # Periods after each transition (or its repeated time), and repeated times
  n <- length(t)
  last <- end_label - ahead[-(n + 1L)]
  begin <- t + (before - after) * partial
  # No period follows a repeated time that lasts until the next transition
  keep <- c(TRUE, begin < c(t[-1L], Inf), partial[partial])
  begin <- c(-Inf, begin, t[partial])[keep]
  o <- order(begin, method = "radix")
  begin <- begin[o]
  offset <- c(offset, after[partial])[keep][o]

  list(
    lo = lo,
    hi = hi,
    begin = begin,
    offset = offset,
    ahead = c(ahead, rep(NA_real_, sum(partial)))[keep][o],
    held = c(rep(NA_real_, n + 1L), last[partial])[keep][o],
    last = c(last, Inf, last[partial])[keep][o]
  )
}

# The periods of `chronon` (up to a day) covering buckets ranked `i`. Ranks drift
# from labels where `ahead` accumulates, so the span guessed from labels is
# widened to the buckets' starts until it covers them.
tz_periods_of_ranks <- function(chronon, i, info = tz_unit_info(chronon)) {
  i <- i[is.finite(i)]
  if (!length(i)) {
    return(tz_periods(chronon, info = info))
  }
  i <- range(i) + c(0, 1)
  s <- tz_label_start(chronon, i, info)
  for (try in 1:5) {
    p <- tz_periods(chronon, s, info)
    s <- range(s, tz_bucket_start(chronon, i, p, info))
    if (s[1L] >= p$lo && s[2L] <= p$hi) break
  }
  p
}

# UTC instant at which buckets ranked `i` start. A bucket of a `long` unit starts
# when its label is first reached, and others in the period that ranks them.
tz_bucket_start <- function(chronon, i, p = NULL, info = tz_unit_info(chronon)) {
  if (info$long) {
    start <- tz_label_start(chronon, i, info)
    p <- p %||% tz_periods(chronon, start, info)
    k <- findInterval(start, p$reached) + 1L
  } else {
    p <- p %||% tz_periods_of_ranks(chronon, i, info)
    k <- findInterval(i, p$last, left.open = TRUE) + 1L
    start <- tz_label_start(chronon, i + p$ahead[k], info)
  }
  pmax(p$begin[k], start - p$offset[k])
}

method(chronon_is_local, mt_tz_unit) <- function(chronon) {
  !tz_has_offset(chronon)
}

# Units shorter than a day (e.g. hours) shift by exact real time, so an hour
# across a daylight saving transition is one real hour. Longer units keep the
# local clock time. Without UTC offsets the two agree.
method(chronon_shift_is_exact, mt_tz_unit) <- function(chronon, unit) {
  tz_has_offset(chronon) &&
    (chronon_fixed_seconds(unit) / abs(unit@n) < 86400) %in% TRUE
}

method(chronon_to_utc, mt_tz_unit) <- function(chronon, x) {
  if (!tz_has_offset(chronon)) {
    return(chronon_convert_graph(x, chronon, tu_utc_second()))
  }
  info <- tz_unit_info(chronon)
  if (info$divides_second) {
    return(as.double(x) * info$seconds)
  }
  i <- floor_ulp(x)
  f <- x - i
  frac <- which(f != 0)
  bounds <- tz_bucket_start(chronon, c(i, i[frac] + 1), info = info)
  s <- bounds[seq_along(i)]
  end <- bounds[length(i) + seq_along(frac)]
  s[frac] <- s[frac] + f[frac] * (end - s[frac])
  s
}

method(chronon_from_utc, mt_tz_unit) <- function(chronon, x, discrete = FALSE) {
  if (!tz_has_offset(chronon)) {
    return(chronon_convert_graph(x, tu_utc_second(), chronon, discrete))
  }
  x <- as.double(x)
  info <- tz_unit_info(chronon)
  if (info$divides_second) {
    return(if (discrete) floor_ulp(x / info$seconds) else x / info$seconds)
  }
  p <- tz_periods(chronon, x, info)
  k <- findInterval(x, p$begin)
  k[!is.finite(x)] <- NA
  local <- x + p$offset[k]
  if (info$long) {
    # Time set back stays in the bucket in progress
    i <- tz_label_at(chronon, pmax(local, c(-Inf, p$reached - 1)[k]), info)
  } else {
    i <- tz_label_at(chronon, local, info) - p$ahead[k]
    held <- p$held[k]
    i[!is.na(held)] <- held[!is.na(held)]
  }
  if (discrete) {
    return(i)
  }
  bounds <- tz_bucket_start(chronon, c(i, i + 1), p, info)
  start <- bounds[seq_along(i)]
  end <- bounds[-seq_along(i)]
  i + (x - start) / (end - start)
}

method(chronon_to_local, mt_tz_unit) <- function(chronon, x) {
  if (!tz_has_offset(chronon) || tz_unit_info(chronon)$long) {
    return(as.double(x))
  }
  i <- floor_ulp(x)
  p <- tz_periods_of_ranks(chronon, i)
  # The label of the period each bucket starts in
  k <- findInterval(i, p$last, left.open = TRUE) + 1L
  i + p$ahead[k] + (x - i)
}

method(chronon_from_local, mt_tz_unit) <- function(
  chronon,
  x,
  discrete = FALSE,
  on_invalid = "clamp"
) {
  if (!tz_has_offset(chronon) || tz_unit_info(chronon)$long) {
    return(list(
      value = if (discrete) floor_ulp(x) else as.double(x),
      invalid = rep_len(FALSE, length(x))
    ))
  }
  ch <- tz_local_candidates(chronon, x)
  # A reading that occurs twice resolves to its earliest occurrence
  i <- pmin(ch$first, ch$second, na.rm = TRUE)
  tz_local_value(chronon, x, i, ch, discrete, on_invalid)
}

# The earliest (`first`) and latest (`second`) buckets of `chronon` with the
# label of each local reading `x`, and the UTC offsets (`before`, `after`) and
# instants (`s_before`, `s_after`) they occur at. A reading in skipped time (a
# `gap`) has these either side of the transition at `at` instead.
tz_local_candidates <- function(chronon, x) {
  label <- floor_ulp(x)
  local <- tz_label_start(chronon, label)
  oc <- get_tz_local_occurrences(local, tz_label_start(chronon, label + 1), chronon@tz)

  # Ranks are monotone, so the earliest and latest occurrences hold the
  # earliest and latest buckets
  gap <- !is.na(label) & (is.na(oc$s_before) | !is.na(oc$at))
  twice <- which(!gap & oc$s_before != oc$s_after)
  n <- length(x)
  i <- chronon_from_utc(chronon, c(oc$s_before, oc$s_after[twice]), discrete = TRUE)
  first <- i[seq_len(n)]
  first[gap] <- NA_real_
  second <- first
  second[twice] <- i[n + seq_along(twice)]

  list(
    label = label,
    local = local,
    before = oc$before,
    after = oc$after,
    s_before = oc$s_before,
    s_after = oc$s_after,
    at = oc$at,
    first = first,
    second = second,
    ambiguous = (first != second) %in% TRUE,
    gap = gap
  )
}

# Stored values for local readings `x` resolved to buckets `i`, with readings in
# a gap resolved by `on_invalid` (see chronon_from_local()).
tz_local_value <- function(chronon, x, i, ch, discrete, on_invalid) {
  value <- if (discrete) i else i + (x - ch$label)
  gap <- ch$gap
  if (any(gap)) {
    value[gap] <- tz_resolve_gap(
      chronon,
      x[gap],
      ch$before[gap],
      ch$after[gap],
      ch$at[gap],
      discrete,
      on_invalid
    )
  }
  list(value = value, invalid = gap)
}

# Stored values for local readings `x` of `chronon` that fall in a gap, where
# the UTC offset changes from `before` to `after` at UTC instant `at` (see
# chronon_from_local()).
tz_resolve_gap <- function(chronon, x, before, after, at, discrete, on_invalid) {
  if (on_invalid %in% c("reject", "error")) {
    return(rep(NA_real_, length(x)))
  }
  if (on_invalid %in% c("previous", "next")) {
    value <- chronon_from_utc(chronon, at, discrete)
    return(if (discrete) value - (on_invalid == "previous") else value)
  }
  # The local reading read with the offset after the gap moves it back by the
  # size of the gap, and with the offset before moves it forward.
  local <- chronon_convert_graph(x, chronon, tu_utc_second())
  s <- local - if (on_invalid == "clamp") after else before
  chronon_from_utc(chronon, s, discrete)
}

#' Get timezone abbreviation
#'
#' Returns the timezone abbreviation (e.g., "EST", "PDT") for a given datetime
#' in its specified timezone.
#'
#' @param x A POSIXct datetime object or something coercible to POSIXct.
#'   The timezone is extracted from this object.
#' @param tz A character vector of timezones to abbreviate at time point `x`.
#'
#' @return A character vector of timezone abbreviations.
#'
#' @examples
#' tz_abbreviation(Sys.time())
#' tz_abbreviation(as.POSIXct("2024-01-15 12:00:00", tz = "America/New_York"))
#'
#' @export
tz_abbreviation <- function(x, tz = tz_name(x)) {
  tz_abbr <- character(length(x))

  # If tz is empty, then the object has a naive local timezone
  tz_given <- !is.na(tz) & !is.na(x)

  # TODO: Handle timezone changes within chronon using [before]/[after]
  if (any(tz_given)) {
    # Evaluated at the instant each time starts (e.g. local midnight for a
    # day), or at the time itself for a continuous time model.
    start <- as.double(chronon_convert(x[tz_given], tu_utc_second()))
    tz_abbr[tz_given] <- get_tz_abbreviation(start, tz[tz_given])
  }

  tz_abbr
}

#' Get timezone transitions
#'
#' Returns all timezone transitions (e.g., daylight saving time changes) that
#' occur between two datetimes. The timezone is taken from the start datetime.
#'
#' @param start A POSIXct datetime object or something coercible to POSIXct,
#'   representing the start of the time range. The timezone is extracted from this object.
#' @param end A POSIXct datetime object or something coercible to POSIXct,
#'   representing the end of the time range.
#'
#' @return A data frame with columns:
#'   * `time`: A `mixtime` linear time point (continuous, UTC seconds) giving
#'     the instant of the transition.
#'   * `offset_before`, `offset_after`: `mixtime` durations (UTC seconds)
#'     giving the UTC offset immediately before and after the transition.
#'
#' @examples
#' # Get all DST transitions in 2024 for New York
#' tz_transitions(
#'   as.POSIXct("2024-01-01", tz = "America/New_York"),
#'   as.POSIXct("2024-12-31", tz = "America/New_York")
#' )
#'
#' @export
tz_transitions <- function(start, end) {
  start <- as.POSIXct(start)
  tz <- attr(start, "tzone") %||% Sys.timezone()
  end <- as.double(as.POSIXct(end))
  start <- as.double(start)

  transitions <- get_tz_transitions(start, end, tz)

  transitions$time <- linear_time(
    transitions$time,
    chronon = cal_gregorian$second(1L, tz = "UTC"),
    discrete = FALSE
  )
  transitions$offset_before <- duration(
    transitions$offset_before,
    chronon = cal_gregorian$second(1L, tz = "UTC")
  )
  transitions$offset_after <- duration(
    transitions$offset_after,
    chronon = cal_gregorian$second(1L, tz = "UTC")
  )

  transitions
}

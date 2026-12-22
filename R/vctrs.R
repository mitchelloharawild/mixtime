# ----------------------------------------------------------------
# class_mixtime methods
# ----------------------------------------------------------------

#' @export
method(vec_ptype_full, class_mixtime) <- function(x, ...) "mixtime"

#' @export
method(vec_ptype_abbr, class_mixtime) <- function(x, ...) "mixtime"


time_valid <- function(x) {
  if (is_mixtime(x)) return(TRUE)
  !inherits(try(time_chronon(x), silent = TRUE), "try-error")
}

vec_ptype2_mixtime <- function(x, y, ..., x_arg = "", y_arg = "") {
  x_is_time <- time_valid(x)
  y_is_time <- time_valid(y)

  if (!(x_is_time && y_is_time) && !(is.numeric(x) || is.numeric(y))) {
    vctrs::stop_incompatible_type(x, y, x_arg = x_arg, y_arg = y_arg)
  }

  # Mixtime vectors hold differing time types side by side, so their common
  # type keeps every part type (see `vec_ptype_mixtime()`).
  if (is_mixtime(x) && is_mixtime(y)) {
    parts <- c(x@x, y@x)
    modes <- time_mode_labels(parts)
    if (length(modes) > 1L) {
      vctrs::stop_incompatible_type(
        x, y, x_arg = x_arg, y_arg = y_arg,
        details = c(cli::format_inline("Can't mix modes of time ({modes})."), i = one_time_mode_details)
      )
    }
    return(new_mixtime_parts(parts, integer()))
  }

  # Numbers take the type of a single-typed mixtime
  if (is_mixtime(x) && is_bare_numeric(y) && length(x@x) == 1L) return(vec_ptype(x))
  if (is_mixtime(y) && is_bare_numeric(x) && length(y@x) == 1L) return(vec_ptype(y))
  mixtime_any()
}

# An empty mixtime of any time types. It holds no types: vecvec (>= 2.0.0)
# reads an empty mixtime holding a type as a mixtime of that type.
mixtime_any <- function() new_mixtime_parts()

# Casts between mixtimes give the form of `to` (single or mixed time types),
# as vctrs needs when combining them. Set in .onLoad(): vecvec < 2.0.0 has no
# vecvec_cast(), and all mixtimes have one form.
vecvec_cast_form <- function(x, to, ...) x

# The prototype of a mixtime keeps the (empty) types of its parts, so that
# vec_ptype2() can tell which types are being combined.
vec_ptype_mixtime <- function(x, ..., x_arg = "") {
  new_mixtime_parts(lapply(x@x, vec_ptype), integer())
}

vec_cast_to_mixtime <- function(x, to, ...) {
  if (is.object(x) || !(is.numeric(x) || is.logical(x))) return(mixtime(x))

  # Missing values have no unit, so they suit any type of time
  part <- if (length(to@x) == 1L) vec_ptype(to@x[[1L]])
  if (all(is.na(x))) {
    if (is.null(part)) return(new_mixtime_parts(i = rep(NA_integer_, length(x))))
    return(new_mixtime(vctrs::vec_init(part, length(x))))
  }
  if (is.logical(x)) return(mixtime(x))

  # Other numbers are read in the unit of a single-typed mixtime
  if (is.null(part)) {
    cli::cli_abort(
      c(
        "Can't combine numbers with a {.cls mixtime} that doesn't have a single type of time.",
        "i" = "Numbers are read in the time unit of the {.cls mixtime}, which is ambiguous here.",
        "i" = "Convert the numbers to time first, e.g. {.code months(5L)} or {.code year(2025L)}."
      ),
      class = "mixtime_error_ambiguous_number",
      call = NULL
    )
  }
  if (S7_inherits(part, mt_cyclical)) {
    cli::cli_abort(
      c(
        "Can't combine numbers with located cyclical time.",
        "i" = "A number is only a position in the cycle, so which cycle it is in isn't known."
      ),
      class = "mixtime_error_ambiguous_number",
      call = NULL
    )
  }
  new_mixtime(vec_cast(vec_cast(x, vec_data(part), x_arg = "x"), part))
}

is_bare_numeric <- function(x) is.numeric(x) && !is.object(x)

# Mixtime vectors hold their parts side by side, so casting between them
# changes only their form (see `vecvec_cast_form()`).
vec_cast_mixtime_mixtime <- function(x, to, ..., x_arg = "", to_arg = "") {
  modes <- time_mode_labels(c(x@x, to@x))
  if (length(modes) > 1L) {
    vctrs::stop_incompatible_cast(
      x, to, x_arg = x_arg, to_arg = to_arg,
      details = cli::format_inline("Can't convert {modes[1L]} to {modes[2L]}.")
    )
  }
  vecvec_cast_form(x, to, ...)
}

# vctrs combines parts without the S7 validator, so check their modes here
#' @importFrom vctrs vec_restore
method(vec_restore, class_mixtime) <- function(x, to, ...) {
  out <- utils::getS3method("vec_restore", "vecvec::vecvec", envir = asNamespace("vctrs"))(x, to, ...)
  if (is.data.frame(x)) check_one_time_mode(out@x)
  out
}

#' @importFrom vctrs vec_proxy_order
method(vec_proxy_order, class_mixtime) <- function(x, ...) {
  mixtime_order_proxy(x)
}

# Hash of a granule's class name and properties, which match after it is saved
granule_hash <- function(x) {
  props <- lapply(granule_context_props(x), function(p) {
    if (S7_inherits(p, mt_unit)) {
      granule_hash(p)
    } else if (is.numeric(p)) {
      as.double(vec_data(p))
    } else {
      p
    }
  })
  rlang::hash(list(S7_class_id(x), props))
}

#' @importFrom vctrs vec_proxy_equal
method(vec_proxy_equal, class_mixtime) <- function(x, ...) {
  cycle <- if (identical(time_mode(x), mt_cyclical)) check_common_cycle(x)
  data_frame(
    # Cyclical values are equal when they share a position within the cycle,
    # matching `==` on `mt_cyclical` (see `mt_cyclical-compare`) rather than the
    # absolute chronon count stored underneath.
    x = if (is.null(cycle)) {
      as.numeric(x)
    } else {
      unvecvec(vecvec_apply(x, function(x) {
        cyclical_position(vec_data(x), attr(x, "chronon"), cycle)
      }))
    },
    g = unvecvec(vecvec_apply(x, function(x) rep(granule_hash(attr(x, "chronon")), length(x))))
  )
}

# ------------------------------------------------------------------------------
# vec_cast / vec_ptype2 methods for fundamental modes of time
# ------------------------------------------------------------------------------

# --- casts from a time vector to a base type ---
mt_cast_to_character <- function(x, to, ...) time_format_impl(x)
# mt_cyclical_free has its own format() method instead - never time_format_impl().
mt_cast_to_character_free <- function(x, to, ...) format(x)
mt_cast_to_integer <- function(x, to, ...) vec_cast(vec_data(x), integer())
mt_cast_to_double <- function(x, to, ...) vec_cast(vec_data(x), double())
mt_cast_to_Date <- function(x, to, ...) {
  # Convert to naive time zone dates
  vec_restore(chronon_convert(x, cal_gregorian$day(1L, tz = NA_character_)), to)
}
mt_cast_to_POSIXct <- function(x, to, ...) {
  chronon <- attr(x, "chronon")
  if (inherits(chronon, "mixtime::mt_tz_unit") && is.na(chronon@tz)) {
    # Read naive time as the local time in the time zone of `to`
    tz <- attr(to, "tzone") %||% ""
    if (!nzchar(tz[1L])) tz <- Sys.timezone()
    local <- chronon_convert(x, cal_gregorian$second(1L, tz = NA_character_), discrete = FALSE)
    second <- cal_gregorian$second(1L, tz = tz[1L])
    return(vec_restore(chronon_to_utc(second, chronon_from_local(second, local)$value), to))
  }
  vec_restore(chronon_convert(x, cal_gregorian$second(1L, tz = "UTC"), discrete = FALSE), to)
}

# --- casts from a base type to a time vector ---
# Numbers are positions within the cycle, read as cyclical_time() reads them.
mt_cast_from_numeric_free <- function(x, to, ..., x_arg = "", to_arg = "") {
  x <- vec_cast(x, vec_ptype(vec_data(to)), x_arg = x_arg, to_arg = to_arg)
  free_from_position(x, to)
}

mt_cast_from_numeric <- function(x, to, ...) {
  # Bare numbers are read as `mixtime()` reads them, so a time point counts from
  # its chronon's epoch (e.g. 2026 is the year 2026). Durations have no epoch.
  if (!inherits(to, "mixtime::mt_duration")) {
    epoch <- chronon_epoch(attr(to, "chronon"))
    if (epoch != 0L) x <- x - epoch
  }
  attributes(x) <- attributes(to)
  x
}

mt_cast_from_character <- function(x, to, ...) {
  cycle <- if (inherits(to, "mixtime::mt_cyclical") || inherits(to, "mixtime::mt_cyclical_free")) attr(to, "cycle") else NULL
  data <- vec_data(time_parse_impl(
    x,
    chronon = attr(to, "chronon"),
    cycle = cycle,
    discrete = is.integer(vec_data(to))
  ))
  attributes(data) <- attributes(to)
  data
}

# A cyclical `cycle` is a *modulus*, not a unit of measure: it names the
# equivalence relation the stored (absolute) chronon count is reduced by at
# format and comparison time. Unlike a chronon - where the finest common granule
# represents both operands losslessly - any granule common to two different
# cycles has *fewer* distinct positions than either operand, so
# `chronon_glb_impl()` is not the applicable operation (week + year would give
# a one-day cycle, collapsing every value to the same position). Two cyclical
# vectors therefore combine only when they share a cycle, once naive properties
# (tz / location) have been reconciled between them.
cycle_common <- function(x, y) {
  x <- granule_inherit_props(x, y)
  y <- granule_inherit_props(y, x)
  if (!granule_identical(x, y)) return(NULL)
  x
}

cycle_incompatible_details <- paste0(
  "Cyclical time vectors can only be combined when they share a cycle.\n",
  "Differing cycles can be held side by side in a `mixtime()` vector instead."
)

# --- time-to-time cast (same kind) ---
mt_cast_time_time <- function(x, to, ..., x_arg = "", to_arg = "") {
  if (inherits(to, "mixtime::mt_duration")) {
    discrete <- is.integer(vec_data(to))
    x <- as.numeric(vec_data(x)) * chronon_cardinality(attr(to, "chronon"), attr(x, "chronon"))
    # Whole granules only, as in `duration()`
    if (discrete) x <- as.integer(trunc(round_ulp(x)))
    attributes(x) <- attributes(to)
    return(x)
  }
  if (inherits(to, "mixtime::mt_cyclical") &&
      is.null(cycle_common(attr(x, "cycle"), attr(to, "cycle")))) {
    vctrs::stop_incompatible_cast(
      x, to, x_arg = x_arg, to_arg = to_arg,
      details = cycle_incompatible_details
    )
  }
  x <- chronon_convert(x, attr(to, "chronon"), discrete = is.integer(to))
  attributes(x) <- attributes(to)
  x
}

# --- time-to-time cast for mt_cyclical_free (same kind only) ---
# A magnitude like mt_duration: chronon_cardinality() scaling, never chronon_convert().
mt_cast_time_time_free <- function(x, to, ..., x_arg = "", to_arg = "") {
  if (is.null(cycle_common(attr(x, "cycle"), attr(to, "cycle")))) {
    vctrs::stop_incompatible_cast(
      x, to, x_arg = x_arg, to_arg = to_arg,
      details = cycle_incompatible_details
    )
  }
  discrete <- is.integer(vec_data(to))
  x <- as.numeric(vec_data(x)) * chronon_cardinality(attr(to, "chronon"), attr(x, "chronon"))
  if (discrete) x <- as.integer(x)
  attributes(x) <- attributes(to)
  x
}

# Underspecified (free) and located cyclical time never convert to each other.
free_incompatible_details <- paste0(
  "Underspecified cyclical time (from a bare position, e.g. ",
  "`month_of_year(3)`) has no enclosing cycle, so it can't be combined with ",
  "located cyclical time."
)
mt_cast_free_located <- function(x, to, ..., x_arg = "", to_arg = "") {
  vctrs::stop_incompatible_cast(
    x, to, x_arg = x_arg, to_arg = to_arg,
    details = free_incompatible_details
  )
}
mt_ptype2_free_located <- function(x, y, ..., x_arg = "", y_arg = "") {
  vctrs::stop_incompatible_type(
    x, y, x_arg = x_arg, y_arg = y_arg,
    details = free_incompatible_details
  )
}

mt_ptype2_time_time_free <- function(x, y, ..., x_arg = "", y_arg = "") {
  cycle <- cycle_common(attr(x, "cycle"), attr(y, "cycle"))
  if (is.null(cycle)) {
    vctrs::stop_incompatible_type(
      x, y, x_arg = x_arg, y_arg = y_arg,
      details = cycle_incompatible_details
    )
  }
  new_mt_time(
    class = mt_cyclical_free,
    chronon = chronon_glb_impl(list(attr(x, "chronon"), attr(y, "chronon"))),
    cycle = cycle
  )
}

# --- prototype2 between two time vectors of the same kind ---
mt_ptype2_time_time <- function(x, y, ..., x_arg = "", y_arg = "") {
  x_dur <- inherits(x, "mixtime::mt_duration")
  y_dur <- inherits(y, "mixtime::mt_duration")
  x_cyc <- inherits(x, "mixtime::mt_cyclical")
  y_cyc <- inherits(y, "mixtime::mt_cyclical")
  if (x_dur != y_dur || x_cyc != y_cyc) {
    vctrs::stop_incompatible_type(x, y, x_arg = x_arg, y_arg = y_arg)
  }
  if (x_cyc) {
    # The chronon resolves to the finest common granule as usual, but the cycle
    # must match on both sides - see `cycle_common()`.
    cycle <- cycle_common(attr(x, "cycle"), attr(y, "cycle"))
    if (is.null(cycle)) {
      vctrs::stop_incompatible_type(
        x, y, x_arg = x_arg, y_arg = y_arg,
        details = cycle_incompatible_details
      )
    }
    return(new_mt_time(
      class = mt_cyclical,
      chronon = chronon_glb_impl(list(attr(x, "chronon"), attr(y, "chronon"))),
      cycle = cycle
    ))
  }
  data <- vec_ptype2(vec_data(x), vec_data(y))
  chronon <- chronon_glb_impl(list(attr(x, "chronon"), attr(y, "chronon")))
  if (x_dur) {
    new_mt_time(class = mt_duration, data, chronon = chronon)
  } else {
    new_mt_time(class = mt_linear, data, chronon = chronon)
  }
}

# --- duration/free <-> numeric prototypes (only these combine with bare numbers) ---
mt_ptype2_duration_x <- function(x, y, ...) x
mt_ptype2_y_duration <- function(x, y, ...) y

# Register the `vec_cast`/`vec_ptype2` methods above on the package-namespaced time
# classes. Called from `.onLoad()`.
register_mt_vctrs <- function() {
  types <- c("mixtime::mt_linear", "mixtime::mt_cyclical", "mixtime::mt_duration")
  for (cls in types) {
    # time -> base type
    register_s3_method("vctrs", "vec_cast.character", cls, mt_cast_to_character)
    register_s3_method("vctrs", "vec_cast.integer", cls, mt_cast_to_integer)
    register_s3_method("vctrs", "vec_cast.double", cls, mt_cast_to_double)
    # base type -> time
    register_s3_method("vctrs", "vec_cast", paste0(cls, ".integer"), mt_cast_from_numeric)
    register_s3_method("vctrs", "vec_cast", paste0(cls, ".double"), mt_cast_from_numeric)
    # time -> time (same kind) and prototype2 (same kind)
    register_s3_method("vctrs", "vec_cast", paste0(cls, ".", cls), mt_cast_time_time)
    register_s3_method("vctrs", "vec_ptype2", paste0(cls, ".", cls), mt_ptype2_time_time)
  }

  # mt_cyclical_free: registered separately, its casts use their own logic.
  free <- "mixtime::mt_cyclical_free"
  register_s3_method("vctrs", "vec_cast.character", free, mt_cast_to_character_free)
  register_s3_method("vctrs", "vec_cast.integer", free, mt_cast_to_integer)
  register_s3_method("vctrs", "vec_cast.double", free, mt_cast_to_double)
  register_s3_method("vctrs", "vec_cast", paste0(free, ".integer"), mt_cast_from_numeric_free)
  register_s3_method("vctrs", "vec_cast", paste0(free, ".double"), mt_cast_from_numeric_free)
  register_s3_method("vctrs", "vec_cast", paste0(free, ".", free), mt_cast_time_time_free)
  register_s3_method("vctrs", "vec_ptype2", paste0(free, ".", free), mt_ptype2_time_time_free)
  register_s3_method("vctrs", "vec_cast", paste0(free, ".character"), mt_cast_from_character)
  # Bare numbers combine with free cyclical time as positions in its cycle.
  for (num in c("integer", "double")) {
    register_s3_method("vctrs", "vec_ptype2", paste0(free, ".", num), mt_ptype2_duration_x)
    register_s3_method("vctrs", "vec_ptype2", paste0(num, ".", free), mt_ptype2_y_duration)
  }
  # Underspecified and located cyclical time are incompatible, with a clear message.
  cyc <- "mixtime::mt_cyclical"
  register_s3_method("vctrs", "vec_cast", paste0(free, ".", cyc), mt_cast_free_located)
  register_s3_method("vctrs", "vec_cast", paste0(cyc, ".", free), mt_cast_free_located)
  register_s3_method("vctrs", "vec_ptype2", paste0(free, ".", cyc), mt_ptype2_free_located)
  register_s3_method("vctrs", "vec_ptype2", paste0(cyc, ".", free), mt_ptype2_free_located)

  # Overrides vecvec's no-op mixtime -> mixtime cast (registered just before).
  register_s3_method("vctrs", "vec_ptype", "mixtime::mixtime", vec_ptype_mixtime)
  register_s3_method(
    "vctrs", "vec_cast", "mixtime::mixtime.mixtime::mixtime", vec_cast_mixtime_mixtime
  )

  # A linear time vector can be cast to Date / POSIXct.
  register_s3_method("vctrs", "vec_cast.Date", "mixtime::mt_linear", mt_cast_to_Date)
  register_s3_method("vctrs", "vec_cast.POSIXct", "mixtime::mt_linear", mt_cast_to_POSIXct)

  register_s3_method("vctrs", "vec_cast", "mixtime::mt_linear.character", mt_cast_from_character)
  register_s3_method("vctrs", "vec_cast", "mixtime::mt_cyclical.character", mt_cast_from_character)

  # Time classes from other packages (e.g. {zoo} and {tsibble}) cast to mixtime via
  # their `time_chronon()` and `chronon_convert()` methods (for `as_mixtime()`).
  for (cls in c("yearmon", "yearqtr", "yearmonth", "yearquarter", "yearweek", "difftime", "hms", "Period")) {
    register_s3_method(
      "vctrs", "vec_cast", paste0("mixtime::mixtime.", cls), vec_cast_to_mixtime
    )
  }

  # Durations combine with bare numbers.
  dur <- "mixtime::mt_duration"
  register_s3_method("vctrs", "vec_ptype2", paste0(dur, ".double"), mt_ptype2_duration_x)
  register_s3_method("vctrs", "vec_ptype2", paste0("double.", dur), mt_ptype2_y_duration)
  register_s3_method("vctrs", "vec_ptype2", paste0(dur, ".integer"), mt_ptype2_duration_x)
  register_s3_method("vctrs", "vec_ptype2", paste0("integer.", dur), mt_ptype2_y_duration)
}

# Changelog

## mixtime (development version)

### Improvements

- Operations on short mixtime vectors are much faster, which matters
  when they are repeated many times (e.g. per series in feature
  extraction, per group, or formatting single values). The fixed cost of
  each call is lower: converting a single yearmonth or Date with
  [`as_mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/as_mixtime.md)
  is about 6x faster, [`c()`](https://rdrr.io/r/base/c.html) of two
  mixtimes about 5x faster,
  [`format()`](https://rdrr.io/r/base/format.html) of a single value
  about 4x faster, and
  [`cyclical_time()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time.md)
  about 3-7x faster. Differences between time points (e.g. `x - y` and
  [`diff()`](https://rdrr.io/r/base/diff.html)) are about 2x faster.
  mixtime now requires vecvec (\>= 2.0.0.9000).

- Converting time zone aware time points to and from instants is 2-5x
  faster.

- Added [`as.POSIXlt()`](https://rdrr.io/r/base/as.POSIXlt.html) for
  linear time, which lubridate’s accessors also use
  (e.g. [`lubridate::year()`](https://lubridate.tidyverse.org/reference/year.html),
  [`lubridate::month()`](https://lubridate.tidyverse.org/reference/month.html)
  and
  [`lubridate::hour()`](https://lubridate.tidyverse.org/reference/hour.html)).

- [`as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html) accepts time
  without a time zone (e.g. `date("2020-01-01")`). Its local time is
  kept, in UTC unless `tz` is provided.

- Added [`mean()`](https://rdrr.io/r/base/mean.html),
  [`median()`](https://rdrr.io/r/stats/median.html),
  [`quantile()`](https://rdrr.io/r/stats/quantile.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) methods for linear
  time and durations
  ([\#15](https://github.com/mitchelloharawild/mixtime/issues/15)). The
  mean is continuous time, and discrete times are weighted by the
  duration they span. [`summary()`](https://rdrr.io/r/base/summary.html)
  of a data frame or tsibble containing mixtimes now works.

- Whole numbers compared with discrete linear time are now read as
  discrete, so `year(x) == 2020` is the same as `year(x) == 2020L`.
  Numbers with a fraction, and any numbers compared with continuous
  time, are still instants.

- Numbers compared with located cyclical time are now positions within
  the cycle, as displayed. For example, `month_of_year(x) == 4` is
  `TRUE` for April, matching `month_of_year(x) == month_of_year(4)`.
  They were counted from 1970, so `month_of_year(x) == 4L` was `TRUE`
  for May. `%in%` reads numbers in the same way, so
  `month_of_year(x) %in% 4:6` finds April to June.

- Added
  [`time_mode()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_mode.md),
  a generic which identifies whether time is linear, cyclical (located
  or underspecified) or a duration. Other packages can add methods for
  [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md)
  to use the mode of their time classes.

  - [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md)
    keeps underspecified cyclical time, such as
    `mixtime(month_of_year(3))`. It was located in 1970. Converting it
    to a longer cycle, or where the result depends on the unknown cycle,
    is an error.
  - Converting underspecified cyclical time to linear time is an error,
    such as `yearmonth(month_of_year(3))` or
    `linear_time(hms::hms(3600))`. It was located in 1970.
  - [`duration()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration.md)
    accepts [`hms::hms()`](https://hms.tidyverse.org/reference/hms.html)
    times within a day.
  - [`time_is_linear()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md)
    is `TRUE` for other linear time classes (e.g. `Date`).

- All elements of a mixtime now share one mode of time: linear, located
  cyclical, underspecified cyclical or duration. Combining different
  modes is an error, such as `c(yearmonth(x), months(1L))`. These have
  no common order or distance, and some operations on them gave
  incorrect results (e.g. [`mean()`](https://rdrr.io/r/base/mean.html)).
  Different granularities, time zones and calendars can still be
  combined.

- Numbers combined with or assigned into a mixtime of a single type are
  read in its time unit, so `c(months(1L), 5L)` is 1 and 5 months. They
  had no time unit. It is an error if the mixtime has several types, is
  located cyclical time, or is discrete and the number has a fraction.

- Added
  [`time_domain()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_domain.md),
  a generic which identifies whether time is discrete (spans) or
  continuous (instants), with
  [`time_is_discrete()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_domain.md)
  and
  [`time_is_continuous()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_domain.md).
  [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md),
  [`linear_time()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time.md),
  [`cyclical_time()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time.md)
  and
  [`duration()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration.md)
  now keep the time domain of their data by default.

  - Datetimes with fractional seconds are continuous, which keeps their
    full precision. They were rounded down, usually to whole seconds, or
    gave an error. This includes
    [`Sys.time()`](https://rdrr.io/r/base/Sys.time.html).
  - Continuous time stays continuous. It was made discrete by
    [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md).
  - Use `discrete = TRUE` to convert to discrete time. Functions for
    specific units
    (e.g. [`datetime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
    and
    [`yearmonth()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md))
    are still discrete by default.

- Added
  [`time_gaps()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_gaps.md)
  to find the gaps in a time vector, and
  [`time_is_ordered()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_gaps.md)
  to check that it is strictly increasing.

- [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)
  includes time zone transitions when `at` is a time point (e.g. a day
  has 23 hours when daylight saving starts).

### Bug fixes

- Time read back from a file (e.g. with
  [`readRDS()`](https://rdrr.io/r/base/readRDS.html)) equals new time in
  [`unique()`](https://rdrr.io/r/base/unique.html),
  [`vctrs::vec_match()`](https://vctrs.r-lib.org/reference/vec_match.html)
  and duplicate checks. Combining them with
  [`c()`](https://rdrr.io/r/base/c.html) also keeps a single chronon,
  which requires vecvec (\>= 2.1.0.9000).

- Missing values combined with a mixtime take its type. They were linear
  time, so `sort(c(months(1L), NA))` was an error.

- [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md)
  keeps durations as durations, rather than reading them as time since
  1970 (e.g. `mixtime(days(1:3))`). `difftime` and
  [`lubridate::period()`](https://lubridate.tidyverse.org/reference/period.html)
  vectors are now converted to durations by
  [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md),
  [`as_mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/as_mixtime.md)
  and
  [`duration()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration.md)
  ([\#69](https://github.com/mitchelloharawild/mixtime/issues/69)).

- [`hms::hms()`](https://hms.tidyverse.org/reference/hms.html) times are
  now an underspecified time of day in
  [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md)
  and
  [`as_mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/as_mixtime.md),
  rather than a time on 1 January 1970. If any are outside of a day
  (e.g. 25 hours), they are durations in seconds instead of wrapping
  around. Fractional seconds are kept.

- Fixed [`format()`](https://rdrr.io/r/base/format.html) of continuous
  underspecified cyclical time, such as
  `time_of_day(1.5, discrete = FALSE)`.

- Fixed the position of continuous cyclical time, which counted its
  fraction twice. 01:00:00.5 is now 3600.5 seconds into the day, not
  3601, which affects comparisons and
  [`as.numeric()`](https://rdrr.io/r/base/numeric.html).

- `NA` is accepted when creating linear time (e.g. `yearmonth(NA)`), as
  it was for cyclical time.

- Adding seconds to time zone aware time points now adds real time, as
  minutes and hours do. Adding 1 second to 01:59:59 when daylight saving
  starts gives 03:00:00, not 01:00:00.

- [`seq()`](https://rdrr.io/r/base/seq.html) with a number for `by` now
  steps by that many chronons, as `x + by` does.

  - Chronons of more than one unit no longer give an error, or steps of
    the wrong size for continuous time (e.g. `by = 1L` for half-hourly
    time is 30 minutes, not 1 minute).
  - Hourly time in `"Australia/Lord_Howe"` no longer repeats and skips
    hours after its half-hour daylight saving changes.
  - Days no longer repeat when a time zone skips one (e.g. 30 December
    2011 in `"Pacific/Apia"`).
  - Whole steps of discrete time are also about 3-5x faster.

- [`is.unsorted()`](https://rdrr.io/r/base/is.unsorted.html) now checks
  the order of mixed chronons, using the same order as
  [`sort()`](https://rdrr.io/r/base/sort.html). Previously they could be
  reported as sorted when they weren’t.

- The `loc()` helper of `time_format()` no longer fails for chronons
  without a location.

- Fixed the number of weeks in some ISO years given by
  [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)
  (e.g. 2004 has 53 weeks, and 2008 has 52).

- Time zone aware time points are numbered consecutively across every
  time zone change. A local day, hour or other unit skipped entirely by
  a change has no value, and one repeated entirely is two values.

  - 30 December 2011 never happened in `"Pacific/Apia"`, when Samoa
    crossed the date line. Adding 1 to 29 December 2011 now gives 31
    December, and `on_invalid = "previous"` resolves 30 December to the
    day before it.
  - 4 July 1892 happened twice in `"Pacific/Apia"`, and is now two days.
  - Time repeated within less than a whole unit lengthens that unit, as
    the repeated hour of daylight saving does for a day. 19 October 1867
    in `"America/Sitka"` is a 48 hour day.
  - Hours in zones with half-hour daylight saving (e.g.
    `"Australia/Lord_Howe"`) or offsets that aren’t whole hours (e.g.
    `"Pacific/Chatham"`) are no longer merged with the next hour.

  As a result, the stored values of such time points can differ from
  earlier versions after these changes (e.g. days in `"Pacific/Apia"`
  after 2011).

- [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)
  with a time point `at` now uses the correct time when `x` is the
  coarser unit (e.g. a day is 1/29 of February 2024).

- Comparisons between different time units and
  [`time_is_complete_at()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_is_complete_at.md)
  now use the real length of a day (or longer) with a time zone
  transition, rather than assuming that every day has 24 hours.

## mixtime 0.5.2

CRAN release: 2026-12-07

### Bug fixes

- mixtime now requires S7 (\>= 1.0.0). A mixtime binary built with S7
  1.0.0 fails to load with S7 0.2.2 if ggplot2 or tsibble is loaded
  ([\#109](https://github.com/mitchelloharawild/mixtime/issues/109)).

## mixtime 0.5.1

CRAN release: 2026-11-26

### Breaking changes

- With vecvec 2.0.0, base R and C code such as
  [`lm()`](https://rdrr.io/r/stats/lm.html) and
  [`prcomp()`](https://rdrr.io/r/stats/prcomp.html) reads a mixtime of a
  single time type the same way as its underlying time vector, so
  cyclical time is read as its stored value rather than its position in
  the cycle (use [`as.numeric()`](https://rdrr.io/r/base/numeric.html)
  for that). Modelling functions now error for mixtimes of mixed time
  types.

### Improvements

- Compatibility with vecvec 2.0.0, which makes slicing, combining and
  matching a mixtime of a single time type about as fast as for its
  underlying time vector.
- mixtime now requires vecvec (\>= 1.5.0).

### Bug fixes

- Fixed “`x` is not a vecvec base vector” errors after updating vecvec
  without reinstalling mixtime.
- [`as.numeric()`](https://rdrr.io/r/base/numeric.html),
  [`as.double()`](https://rdrr.io/r/base/double.html) and
  [`as.integer()`](https://rdrr.io/r/base/integer.html) of cyclical time
  now give the position within the cycle when called from outside
  mixtime, so `as.numeric(month_of_year(8))` is 8 rather than 7.

## mixtime 0.5.0

CRAN release: 2026-11-18

### Breaking changes

- Base R and C code that reads a mixtime vector directly, such as
  [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`prcomp()`](https://rdrr.io/r/stats/prcomp.html) and
  [`data.matrix()`](https://rdrr.io/r/base/data.matrix.html) on data
  frames with mixtime columns, now uses the numbers that
  [`as.numeric()`](https://rdrr.io/r/base/numeric.html) gives (the
  chronon count for linear time, and the position within the cycle for
  cyclical time) rather than the vecvec index. This needs vecvec \>=
  1.5.0 (older versions still work, without this).
  [`is.numeric()`](https://rdrr.io/r/base/numeric.html) is `TRUE` for
  mixtime vectors.
- [`as.numeric()`](https://rdrr.io/r/base/numeric.html) and
  [`as.integer()`](https://rdrr.io/r/base/integer.html) of cyclical time
  now give the position within the cycle counted from its first label
  (`month_of_year(8)` is 8, and `time_of_day(0)` is 0), so
  `cyclical_time(as.numeric(x))` round trips.

### New features

- Added underspecified cyclical time (`mt_cyclical_free`), a position
  within a cycle whose enclosing cycle is unknown, e.g. “day 60 of the
  year”
  ([\#47](https://github.com/mitchelloharawild/mixtime/issues/47)). It
  is created from bare numbers (e.g. `month_of_year(3)`), or by
  [`time_compose()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_compose.md)/[`time_parse()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_parse.md)
  without a
  [`lin()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md)
  component. It sorts, compares and subtracts by position within the
  cycle, and arithmetic wraps around fixed-length cycles
  (`month_of_year(12) + 1` is January). Use
  [`time_compose()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_compose.md)
  to locate it in a cycle for variable-length cycles, such as
  [`day_of_month()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md).
  See
  [`?cyclical_time`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time.md)
  for details.
- Added
  [`time_is_cyclical_free()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md),
  alongside the other `time_is_*()` predicates.
- Added
  [`chronon_traverse()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_traverse.md),
  which walks to coarser or finer time units, accumulating a value until
  a predicate is satisfied.
- Added
  [`chronon_cardinality_is_fixed()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality_is_fixed.md),
  which tests whether the number of one time unit in another is constant
  (e.g. months in a year, but not days in a month).
- [`time_compose()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_compose.md)
  gains `on_ambiguous` and `offset` arguments to resolve local times
  that occur twice when daylight saving ends. Without them, the earliest
  time is used with a warning. The `mixtime.on_ambiguous` option sets
  the default.
- Added a
  [`dur()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md)
  format token for formatting and parsing durations, e.g.
  `format(x, "{dur(day)}")` and
  `time_parse("3 days", format = "{dur(day)}")`. Parsing accepts an
  optional unit name (`"3 days"`, `"3D"`, `"3"`), and fractional
  magnitudes with `discrete = FALSE`. Unit names are English-only for
  now.

### Deprecated

- `new_calendar(class)` is deprecated in favour of `new_calendar(name)`.
- [`chronon_common()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)
  now warns on every use. Use
  [`chronon_glb()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)
  instead.
- The defunct `new_time()`, `is_time_linear()`, `is_time_cyclical()` and
  `is_time_duration()` have been removed.

### Breaking changes

- Calendars are now S7 objects, so methods dispatch on
  `S7::S7_class(cal_gregorian)` rather than
  `S7::new_S3_class("cal_gregorian")`.
  [`new_calendar()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/new_calendar.md)
  now requires a `name`.
- Time units now refer to their calendar by identifier rather than
  storing a copy, which greatly reduces the size of serialised time
  objects. Custom unit constructors should default to
  `calendar = attr(sys.function(), "cal")`. Time objects saved by
  mixtime 0.4.0 or earlier can’t be used with this version.
- Converting a discrete time to a chronon it doesn’t nest within (e.g.
  `yearmonth(yearweek(x))`) is now an error, as deprecated in 0.4.0.
- [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)
  between time units that don’t nest (e.g. weeks and quarters) is now an
  error.
- [`time_compose()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_compose.md)
  and
  [`time_parse()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_parse.md)
  without a
  [`lin()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md)
  component only combine components with fixed lengths, so day 15 of
  March is now an error (its day of the year depends on the year).
- [`time_unit_full()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_unit_labels.md),
  [`time_unit_abbr()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_unit_labels.md)
  and
  [`time_unit_plural()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_unit_labels.md)
  are replaced by a single unit scheme per time unit, registered with
  `method(unit_labels, <unit>) <- unit_scheme(vocab, symbol, locale)`.
  Like
  [`label_scheme()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md),
  names come from a `vocab` function (e.g.
  `` vocab_table(`en-GB` = list(wide = "day{?/s}")) ``). Unit names are
  shared by duration formatting and parsing, granule labels, tsibble
  intervals and messages. The old functions remain as soft-deprecated
  wrappers for this release.

### Improvements

- Compatibility with development S7.
- mixtime now requires vecvec (\>= 1.4.0), fixing
  [`c()`](https://rdrr.io/r/base/c.html) of a single empty mixtime
  vector.
- [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)
  has better support for a time-classed `at`.
- [`sort()`](https://rdrr.io/r/base/sort.html) gains `align_discrete`,
  which sets the instant within a discrete time span used to order it
  against time of another chronon
  ([\#103](https://github.com/mitchelloharawild/mixtime/issues/103)).

### Bug fixes

- [`time_compose()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_compose.md)
  now composes time zone aware components in local time, and keeps the
  order of components stored out of order.
- [`time_components()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_components.md)
  no longer applies the UTC offset twice to components finer than a day.
- [`zoo::yearmon()`](https://rdrr.io/pkg/zoo/man/yearmon.html) and
  [`zoo::yearqtr()`](https://rdrr.io/pkg/zoo/man/yearqtr.html) values
  now convert to the correct months and quarters, and
  [`as_mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/as_mixtime.md)
  now supports them and tsibble’s
  [`yearweek()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md),
  [`yearmonth()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  and
  [`yearquarter()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  (tidyverts/tsibble#272).
- [`min()`](https://rdrr.io/r/base/Extremes.html),
  [`max()`](https://rdrr.io/r/base/Extremes.html) and
  [`range()`](https://rdrr.io/r/base/range.html) now correctly order
  mixed chronons and other time classes. Other `Summary` generics
  (e.g. [`sum()`](https://rdrr.io/r/base/sum.html)) give an informative
  error for time points (tidyverts/tsibble#272).
- Whole-number granule sizes are now always stored as integers, so
  equivalent chronons built from doubles and integers are identical.
- Fixed
  [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)
  along paths with irregular steps.
- [`chronon_glb()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)
  and
  [`chronon_lub()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)
  of chronons from different calendars no longer return a bound with an
  arbitrary calendar.
- Subtracting a time point from a number or duration, or negating it, is
  now an error rather than giving a meaningless time point.
- The ratio of two durations (e.g. `weeks(1) / days(1)`) is now a plain
  number rather than a mixtime vector.

## mixtime 0.4.0

CRAN release: 2026-10-13

### New features

- Added the twelve remaining base relations of Allen’s interval algebra
  as infix operators - `%p%`/`%pi%` (precedes/preceded by), `%m%`/`%mi%`
  (meets/met by), `%o%`/`%oi%` (overlaps/overlapped by), `%s%`/`%si%`
  (starts/started by), `%d%`/`%di%` (during/contains), and `%f%`/`%fi%`
  (finishes/finished by) - completing the set alongside the existing
  `==`.

- Added
  [`chronon_glb()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)
  and
  [`chronon_lub()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md),
  which find the *greatest lower bound* (the finest common chronon) and
  the *least upper bound* (the coarsest chronon that every input chronon
  evenly aggregates into) of a set of chronons.

- [`time_shift()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_shift.md)
  and [`seq()`](https://rdrr.io/r/base/seq.html) gain two `on_invalid`
  strategies. `"next"` resolves an invalid time point to the start of
  the following granule, so `date("1955-01-31")` plus one month is
  `1955-03-01`, and a local time skipped by daylight saving moves to the
  end of the gap (02:30 becomes 03:00). `"error"` throws an error
  instead of returning `NA` like `"reject"`.

- The new `mixtime.on_invalid` option sets the default `on_invalid`
  strategy for
  [`time_shift()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_shift.md),
  [`seq()`](https://rdrr.io/r/base/seq.html), and the `+` and `-`
  operators, which otherwise clamp.
  [`seq()`](https://rdrr.io/r/base/seq.html) no longer warns about
  clamping when the option is set.

### Deprecated

- [`chronon_common()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)
  is deprecated in favour of
  [`chronon_glb()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md),
  which names the *greatest lower bound* it finds explicitly and
  distinguishes it from its dual,
  [`chronon_lub()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md).

- Converting a discrete time to a chronon it doesn’t nest within is
  deprecated, since the result is temporally indeterminate. For example,
  `day_of_week(yearmonth(x))` (which day of the month?) and
  `yearmonth(yearweek(x))` (a week can straddle two months) now warn,
  and still use the start of each time point. This will become an error
  in the next release. Continuous time points are instants that are
  always determinate and convert as before. The internal
  `chronon_convert()` gains an `allow_indeterminate` argument, which
  still allows it by default.

- `new_time()`, deprecated in 0.3.0, is now defunct. Use
  [`mt_linear()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md),
  [`mt_duration()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md),
  or
  [`mt_cyclical()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md)
  instead.

### Breaking changes

- Bare numbers compared with (or cast to) a linear or cyclical time are
  now read as
  [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md)
  reads them, counting from the chronon’s epoch, so `year(x) == 2026L`
  compares with the year 2026. Previously the number was a raw count of
  chronons since 1970 (2026 was the year 3996).

- The `on_invalid` strategy `"nearest"` is renamed to `"previous"`, the
  backward counterpart of the new `"next"`. It always resolves to the
  end of the target granule, rather than whichever valid time point is
  closest.

- Shifting a discrete time point by a duration it doesn’t nest within is
  now an error, since the result is temporally indeterminate, matching
  the conversions refused by time constructors. For example,
  `yearweek(x) + years(1L)` (a week can straddle two years) previously
  shifted the start of the week, giving results such as `2020 W01` plus
  one year being `2020 W53`. Shifting by a whole number of chronons is
  still allowed (a week by 14 days, but not 11), as is shifting
  continuous times. This applies to `+`, `-`,
  [`time_shift()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_shift.md),
  and [`seq()`](https://rdrr.io/r/base/seq.html).

### Improvements

- Comparing a discrete time (a span) with a continuous time at the start
  of its chronon (an instant, such as `year(2015)`) now warns when
  reading the instant as a span would change the result: `==` and `!=`
  (never equal), and the orderings that measure against the instant’s
  end (e.g. `span > instant` and `span <= instant`). The warning
  suggests code for the intended span (e.g. `year(2015L)`, `2026L`, or
  `as.integer(myvar)`).
- Performance improvements for temporal operations with time zones.
- Generalised the default parse strings used by
  [`yearweek()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md),
  [`yearmonth()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md),
  and
  [`yearquarter()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  to accept strings that are accepted by tsibble equivalents for ease of
  migration (with the intentional exception of dates and datetimes,
  which need to be parsed first with
  [`date()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  or
  [`datetime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)).
- Parsing named labels (e.g. month and weekday names) is now
  case-insensitive.
- The chronon of `Date` and `POSIXct` objects is now identified from the
  interval between observations (like tsibble’s interval), rather than
  always being 1 day or 1 second. For example,
  [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md)
  on hourly datetimes now produces 1 hour chronons. A multiple of a unit
  is used only when every observation is aligned to it, so conversion
  never loses information.

### Bug fixes

- [`chronon_cardinality_fixed()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality_fixed.md)
  now scales its result by the granule sizes (`n`) of both arguments,
  like
  [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)
  does (e.g. there are 4 `minute(15L)` in `hour(1L)`, not 60, and 10
  `day(1L)` in `day(10L)`, not 1). Methods still return the ratio
  between unit granules.
- Durations of multi-unit chronons now print with the chronon’s size, so
  `duration(2L, hour(3L))` shows `"6 hours"` (not `"2 hours"`) and the
  chronon of a 3-hourly time vector reads `"3 hours"` (e.g. in
  [`time_chronon()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_chronon.md)
  and [`str()`](https://rdrr.io/r/utils/str.html)), not `"1 hour"`.
- Time-zone-aware days, weeks, months and years now start at local
  midnight, so
  `as.POSIXct(mixtime(x, month(tz = "Australia/Melbourne")))` returns
  00:00 AEDT instead of 11:00. Previously a conversion to UTC read the
  local label as a UTC one.
- Conversions of time-zone-aware times now account for daylight saving
  changes: a day that is 23 or 25 hours long is converted by its real
  length, and the two instants that share a clock reading when daylight
  saving ends are kept apart, including in hourly data.
- The fraction through a continuous time-zone-aware time (e.g. a week)
  is now the fraction through that unit in its own time zone, so
  [`floor()`](https://rdrr.io/r/base/Round.html) of a continuous time
  always gives the matching discrete time.
- Calendar arithmetic on time-zone-aware times (e.g. adding months) now
  keeps the local clock time. A local time that occurs twice when
  daylight saving ends resolves to its first occurrence. A local time
  skipped when daylight saving starts is invalid, and is resolved like
  other invalid time points (e.g. 31 January plus one month): by default
  it is clamped back by the size of the gap, keeping its minutes (02:30
  becomes 01:30 when clocks go forward from 02:00 to 03:00).
  [`time_shift()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_shift.md)
  and [`seq()`](https://rdrr.io/r/base/seq.html) resolve it with their
  `on_invalid` argument: `"previous"` gives the end of the time before
  the gap, `"next"` the start of the time after it (03:00), `"overflow"`
  moves it forward by the gap (03:30), and `"reject"` gives `NA`.
- Shifting or [`seq()`](https://rdrr.io/r/base/seq.html)-ing times with
  a multi-unit chronon (e.g. half-hourly times) by days, months or years
  no longer errors with “Cannot determine whether 30 minutes nest within
  1 year”.
- Parsing a local time skipped when daylight saving starts (e.g.
  `datetime("2025-10-05 02:30:00", tz = "Australia/Melbourne")`) now
  gives `NA` with a warning, like other invalid times such as
  `"2026-02-30"`.
- Adding or subtracting hours, minutes or seconds on time-zone-aware
  times now moves by real time across daylight saving changes, so 02:30
  AEDT plus one hour is 02:30 AEST when daylight saving ends (previously
  03:30 AEST, two real hours later). Days and longer units keep the
  local clock time, so `hours(24L)` and `days(1L)` differ on a 23 or 25
  hour day.
- [`seq()`](https://rdrr.io/r/base/seq.html) of time-zone-aware times by
  days (or weeks) now keeps the local clock time across daylight saving
  changes, so a daily sequence at 10:00 stays at 10:00 (previously it
  moved to 09:00 when daylight saving ended). Each element of
  [`seq()`](https://rdrr.io/r/base/seq.html) now matches adding a
  duration to the start, so a time adjusted because daylight saving
  skipped it returns to its clock time on the following day.
- Converting solar time to time-zone-aware civil time now accounts for
  the time zone, and converting solar time between two locations now
  accounts for the change of location.
- [`tz_abbreviation()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/tz_abbreviation.md)
  (and so [`format()`](https://rdrr.io/r/base/format.html)) now labels a
  time-zone-aware time by the zone in effect when it starts, so a day on
  which daylight saving ends reads as daylight time
  (e.g. `"2015-04-05 AEDT"` in Melbourne, previously `"AEST"`).
- [`format()`](https://rdrr.io/r/base/format.html) of a continuous time
  no longer shows a time just below its true value when floating-point
  error leaves it a fraction of a second short (e.g. `"03:29:59 100.0%"`
  instead of `"03:30:00 0.0%"`).
- [`as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html) of a mixtime
  now keeps its time zone (or uses UTC when it has several), so
  `mixtime(as.POSIXct(x))` round trips. Previously the result had an
  empty time zone, which
  [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md)
  rejected.
  [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md)
  now also reads a `POSIXct` with an empty time zone as the local time
  zone, like base R does.
- A fractional time before 1970 within a second of a time zone
  transition (e.g. half a second before New York’s 1960 change to
  daylight time) used the offset from after the transition.

## mixtime 0.3.0

CRAN release: 2026-08-24

### New features

- Added
  [`time_parse()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_parse.md),
  the inverse of [`format()`](https://rdrr.io/r/base/format.html):
  parses text back into a time point using the same
  `{lin(...)}`/`{cyc(...)}` template
  [`format()`](https://rdrr.io/r/base/format.html) uses. Default parse
  strings are specified with
  [`chronon_parse_linear()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_parse.md)
  and
  [`chronon_parse_cyclical()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_parse.md)
  (with the
  [`parse_format()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/parse_format.md)
  helper), mirroring how `chronon_format_*()` methods specify their
  default format.

- Added
  [`time_components()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_components.md),
  which decomposes a time vector into its constituent parts using
  [`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)-like
  semantics: named
  [`lin()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md)/
  [`cyc()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md)
  expressions (the same vocabulary used in
  [`format()`](https://rdrr.io/r/base/format.html) strings) are resolved
  together in a single decomposition of `x`, returning a data frame of
  linear
  ([`lin()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md))
  and cyclical
  ([`cyc()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md))
  component time vectors (e.g.
  `time_components(yearmonth(x), yr = lin(year), mth = cyc(month, year))`).

- Added
  [`time_compose()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_compose.md),
  the inverse of
  [`time_components()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_components.md):
  builds a single `mixtime` time point from a set of
  [`lin()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md)/[`cyc()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md)
  components, supplied either as `spec ~ value` formulas (e.g.
  `time_compose(lin(year) ~ 1980, cyc(month, year) ~ 3` for March 1980)
  or as already-tagged linear/cyclical time vectors.

- Added
  [`time_is_determinate_at()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_is_determinate_at.md),
  which tests whether a time point resolves a given (typically finer)
  granule exactly: a discrete time point never determines a finer
  granule (a year has no determinate month), while a continuous time
  point tracks progress within its chronon and so always does (0%
  through 2020 is 0% through January).

- Added
  [`time_is_complete_at()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_is_complete_at.md),
  which tests, for each element of a time vector, whether the coarser
  granule it falls into is fully observed *by the vector as a whole* -
  unlike
  [`time_is_determinate_at()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_is_determinate_at.md),
  completeness is a collective property: an element is `TRUE` only when
  the other elements needed to fill out its granule are also present
  elsewhere in the vector (e.g. a year is only complete once all twelve
  of its months are present).

- Cyclical time vectors can now be compared with `==`, `!=`, `<`, `<=`,
  `>` and `>=`, which previously errored. A cyclical value means a
  position within its cycle rather than an instant, so comparison is
  made on that position: two Wednesdays are equal regardless of which
  week they fall in.

- Added
  [`chronon_cardinality_fixed()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality_fixed.md),
  a variant of
  [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)
  for time granule pairs whose relationship is a constant,
  context-independent number (e.g., 60 seconds in a minute) rather than
  dependent on an `at` time point (e.g., 28-31 days in a month).

- Added civil time microseconds and nanoseconds to `cal_time_civil`
  ([\#92](https://github.com/mitchelloharawild/mixtime/issues/92)).

- Added
  [`linear_labels()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md)
  and
  [`cyclical_labels()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md),
  an authoring interface for declaring a calendar granule’s label scheme
  once and getting both text *formatting* and its
  [`time_parse()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_parse.md)-ready
  inverse, text *parsing*
  ([`linear_labels_parse()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_format.md)/[`cyclical_labels_parse()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_format.md)),
  registered together so the two directions can’t drift apart. Covers
  plain numeric labels, named labels from a lookup table
  ([`vocab_table()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/vocab_table.md)),
  irregular cycles where the raw-index-to-name mapping isn’t a constant
  shift (`transform`, e.g. a leap month that splits one name into two),
  and a full `format`/`parse` escape hatch for labels that aren’t
  index-shaped at all (e.g. “2BC”). See
  [`?cyclical_labels`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md).
  A scheme is built with
  [`label_scheme()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md)
  and assigned directly as a
  [`linear_labels()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md)/[`cyclical_labels()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md)
  method (e.g.
  `method(cyclical_labels, list(granule, cycle)) <- label_scheme(...)`).
  `validate_label_scheme()` checks a scheme’s format/parse round-trip,
  most useful for a hand-written `transform`.

### Deprecated

- `new_time()`, the low-level constructor for `mt_time` vectors, is
  deprecated in favour of calling the concrete time class constructors
  directly:
  [`mt_linear()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md),
  [`mt_duration()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md),
  and
  [`mt_cyclical()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md).

### Breaking changes

- [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md)
  (and
  [`linear_time()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time.md),
  [`cyclical_time()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time.md),
  and convenience functions like
  [`yearmonth()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  and
  [`day_of_week()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md))
  now parse character `data` with
  [`time_parse()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_parse.md).
  Parsing is now tighter and chronon-specific: text must match the
  requested chronon’s own format (e.g. `yearmonth("2026 Feb")` now
  works, but `yearmonth("2026-02-14")`, now errors).

- `is_time_linear()`, `is_time_cyclical()`, and `is_time_duration()`
  have been renamed to
  [`time_is_linear()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md),
  [`time_is_cyclical()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md),
  and
  [`time_is_duration()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md)
  for consistency with semantic property functions.

- [`tz_offset()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/tz_offset.md)
  now returns a `mixtime` duration vector instead of a plain numeric
  vector, so offsets carry their chronon (and can be combined with other
  durations) rather than being a bare count of seconds/days/etc.

- [`tz_transitions()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/tz_transitions.md)
  now returns `time` as a continuous `mixtime` linear time point (UTC
  seconds) and `offset_before`/`offset_after` as `mixtime` durations
  (UTC seconds), instead of plain numeric columns.

- Added `at` argument to
  [`cyclical_labels()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md),
  which provides the linear position of the cycle granule to allow
  appropriate labelling of irregular cycles, the same convention as
  [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)’s
  `at` argument
  ([\#100](https://github.com/mitchelloharawild/mixtime/issues/100)).

- [`linear_labels()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md)
  and
  [`cyclical_labels()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md),
  the S7 generics that turn a granule’s position into label text, have
  been renamed to
  [`linear_labels_format()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_format.md)
  and
  [`cyclical_labels_format()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_format.md).
  The bare names are now the authoring interface described above; a
  hand-written
  `method(linear_labels_format, ...) <-`/`method(cyclical_labels_format, ...) <-`
  is still available for granules that only ever needs formatting (no
  parsing).

### Bug fixes

- `cal_gregorian`’s day\<-\>month conversion
  ([`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)
  and
  [`chronon_divmod()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_divmod.md))
  now supports a month chronon of *any* non-zero size (previously capped
  at `abs(n) < 12`, e.g. `month(13L)`/`years(1L) + months(6L)`-scale
  steps errored with “Month chronons \>= 12 are not yet supported”), and
  fixes two correctness bugs uncovered while generalising it, both
  specific to a multi-month (`abs(n) > 1`) chronon:
  `chronon_divmod(day, month)`’s `mod` used to be the offset into the
  *calendar* month containing the input day, which silently dropped any
  whole months already elapsed earlier in a wider window
  (e.g. `seq(date( "2020-02-15"), by = "2 months")` produced
  `2020-01-15, 2020-03-15, ...`, a full window early, instead of
  `2020-02-15, 2020-04-15, ...`); and `chronon_divmod(day, month)`’s
  `div` used to be `fdiv(res, res_scale)` unconditionally, which only
  agrees with
  [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)’s
  window anchor (`at * n`, always counting the window forward regardless
  of sign) when `res_scale > 0` - for a negative multi-month `to` it
  instead picked the window running backwards from the input day. Both
  the `>= 12` cap and the old
  [`circsum()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/circsum.md)-tabulated
  approach it came from are gone: day counts for a window are now a
  difference of two calls to a new O(1) `month_start_days()` helper (the
  same closed-form leap-year arithmetic `chronon_divmod(year, day)`
  already used, reused here anchored to a month instead of a year), so
  the cost no longer scales with the chronon’s `n`.

- `chronon_nests_in_fixed()` (and so `chronon_needs_clamping()`, which
  it backs) previously ignored `@n` entirely for a cross-class pair,
  treating e.g. `month(5L)` and `month(2L)` identically as long as month
  and year were connected at all - so it reported `month(5L)` as nesting
  inside `year(1L)` even though 12 months/year isn’t a whole multiple
  of 5. Fixed to check the same divisibility the identical-class case
  already did, generalised across a fixed-cardinality chain (multiplying
  [`chronon_cardinality_fixed()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality_fixed.md)
  along it, e.g. 3 months/quarter \* 4 quarters/year = 12 months/year).

- `chronon_nests_in()` previously ignored `@n` entirely for any
  cross-class pair, reporting e.g. both `month(5L)` as nesting inside
  `year(1L)` (wrong - 12 months/year isn’t a whole multiple of 5, so a
  5-month block never lands on a year boundary) and `day(2L)` as nesting
  inside `month(1L)` (also wrong in general - whether a 2-day block
  straddles a month boundary depends on the parity of that month’s start
  day-of-epoch). Fixed to match `chronon_nests_in_fixed()`’s exact
  answer whenever a fixed (context- independent) path connects the two
  classes (that path’s ratio is constant, so if it doesn’t divide
  evenly, no other path could make it nest either). For a pair connected
  only by an irregular (context-dependent) path, a single-unit (`n = 1`)
  chronon still always nests (it’s never split across a boundary), but
  any other `n` now errors instead of silently assuming it nests -
  checking every `at` in the cycle isn’t generally possible, since cycle
  length isn’t a declared, inspectable property of
  [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)
  methods. `chronon_needs_clamping()` (which uses both functions
  together) is unaffected in practice - it now no longer fires for a
  fixed-reachable, non-dividing pair like `month(5L)`/`year(1L)`, but no
  built-in calendar arithmetic exercises that combination.

- [`seq()`](https://rdrr.io/r/base/seq.html) on a `linear_time` with a
  `by` whose magnitude doesn’t divide evenly into the coarser calendar
  unit it’s ultimately anchored to (e.g. `by = months(5L)`,
  `by = months(13L)`, `by = "18 months"` - none of 5, 13, 18 divide 12)
  now errors instead of silently producing calendar-drifted output.
  [`seq()`](https://rdrr.io/r/base/seq.html)’s clamped path decomposes
  `from` once and then advances by whole-number offsets in a single
  pass, which assumes every `by`-sized block has the same shape - only
  true when `by`’s magnitude divides evenly into that coarser unit
  (checked with the fixed `chronon_nests_in_fixed()` fix above). When it
  doesn’t, blocks land on a different month-of-year each step and the
  output silently drifts
  (e.g. `seq(date("2020-01-31"), by = months(18L), length.out = 4)` used
  to give `2020-01-31, 2021-08-03, 2023-01-31, 2024-08-02` - only every
  second step agreeing with repeated `date + months(18L)`, which is
  unaffected by this and already correct). Supporting this case properly
  (matching what repeated `+`/`-` already do) is left for later;
  `by = months(1L)/(2L)/(3L)/(4L)/(6L)/(12L)` and `by = years(n)` are
  all unaffected, and `+`/`-` were never affected (each call
  re-decomposes the current instant rather than batching an offset from
  a single decomposition).

- `linear_time + duration` and `linear_time - duration` across chronons
  of different granularity (e.g. `date() + months()`,
  `date() + years()`), and [`seq()`](https://rdrr.io/r/base/seq.html) on
  a `linear_time` with a coarser `by`
  (e.g. `seq(date, by = "1 month")`), now use calendar-field arithmetic:
  the duration’s/`by`’s own chronon is advanced by its magnitude,
  decomposing along the *longest* available chain of calendar boundaries
  (e.g. day -\> month -\> year, not a shorter direct day -\> year edge)
  so that only the specific invalid component (e.g. day-of-month) is
  clamped to the target period’s valid range, and every other
  component - including time-of-day - is preserved exactly
  (e.g. `date("2020-01-31") + months(1)` is now `2020-02-29`, not
  `2020-03-02`; `date("2024-02-29") + years(1)` now agrees with
  `+ months(12)`, both giving `2025-02-28`). Previously the shift was
  approximated as `n * cardinality_at_start`, which only happened to be
  exact for `n == 1` additions within same-length periods, and
  compounded error for larger `n` (`date("2026-03-25") + months(6)` was
  `2026-09-27`, two days late; twelve months never returned to the same
  day of the same month a year later). See `_dev/clamping.md` for the
  design and remaining open questions.

- Fixed `linear_time + duration`/`- duration` erroring with “Cannot
  convert from timezone-naive chronon to timezone-aware chronon”
  whenever a timezone-aware time point
  (e.g. `datetime(tz = "Australia/Melbourne")`) was shifted by a
  duration with a regular (fixed-cardinality) relationship to the time’s
  chronon, such as
  [`hours()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md),
  [`minutes()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md),
  [`seconds()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md),
  or
  [`days()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md)
  ([`months()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md)/[`years()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md)
  were unaffected, as they use the calendar-clamping path above). This
  was a regression from the change above: the shift’s non-clamping path
  round-trips the time through the duration’s chronon and back, and the
  return leg needs the duration’s chronon to carry the time’s timezone
  first, the same way [`seq()`](https://rdrr.io/r/base/seq.html) already
  does.

- Fixed [`seq()`](https://rdrr.io/r/base/seq.html) on a `linear_time`
  with a negative-magnitude `by` (e.g.
  `seq(date("2020-03-31"), by = "-1 month", length.out = 3)`,
  `by = months(-1L)`) erroring with `'from' must be a finite number`,
  and, once that was fixed, clamping to the wrong end of the target
  period for descending sequences (`2020-03-31, 2020-03-02, 2020-01-31`
  instead of `2020-03-31, 2020-02-29, 2020-01-31`). Also fixes
  [`seq()`](https://rdrr.io/r/base/seq.html)/calendar-field arithmetic
  silently landing on the wrong date for any multi-unit calendar
  `by`/duration whose target chronon isn’t `n = 1`
  (e.g. `by = "2 months"`). The negative-`by` error was
  [`circsum()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/circsum.md)
  (the internal circular rolling-sum helper backing days-in-a-month
  lookups) rejecting a negative `size`/`step` outright; it now gives
  both a real meaning instead - a negative `step` walks the same windows
  backwards, and a negative `size` anchors a window at its end instead
  of its start (a trailing rather than leading rolling sum) - which a
  negative-`n` month chronon needs directly. The multi-unit case was a
  stray reassignment in `R/cal_gregorian.R`’s day\<-\>month conversion
  left over from an unrelated rebase, corrupting results for any target
  month-chronon whose multiplier wasn’t exactly 1.

- Combining two cyclical time vectors with different cycles is now an
  error rather than silently collapsing them. A cycle is a modulus
  rather than a unit of measure, so unlike a chronon it has no
  meaningful common value.

- Converting to a finer chronon now takes a path that only ever steps
  finer, instead of the shortest path through the registered calendar
  arithmetic methods. A path that steps coarser first has to express the
  time point as a fraction of the coarser unit, and expanding that
  fraction again assumes the unit subdivides evenly: quarters were
  routed to days via years, making 2020 Q1 91.5 days long rather than
  the 91 days of January to March.

- Fixed comparisons (`==`, `<`, etc.) between a timezone-aware
  `mt_linear`/ `mt_cyclical` time point and a naive one, and
  [`c()`](https://rdrr.io/r/base/c.html)/`vec_c()` combining two such
  values, giving numerically wrong results,
  e.g. `linear_time( "2015-02-01 10:00:00", hour(1L, tz = "Australia/Melbourne")) < datetime( "2015-02-01 00:00:00")`
  incorrectly returned `TRUE`, and combining a timezone-aware “02:00”
  with a naive “02:00” produced two different instants under the hood
  despite sharing a (naive) common chronon. Both operations convert
  their operands into a shared common chronon that correctly comes out
  naive when the operands disagree on timezone (see
  [`chronon_common()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)),
  but converting an operand *into* that common chronon silently
  re-inherited the operand’s own timezone back (one conversion at a
  time), so a timezone-aware operand ended up at its true (UTC) absolute
  instant while a naive operand was left as-is - two different bases
  being compared/combined as if they were the same.
  [`chronon_common()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)’s
  naive result is now hardened so it can no longer be re-inherited into,
  and every operand converted into it lands on bare wall-clock time
  instead, the same way `datetime(x, tz = NA)` already strips a timezone
  for a single value.

### Improvements

- Substantially faster performance by caching the granule cardinality
  graph (used by `chronon_convert()`,
  [`chronon_divmod()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_divmod.md),
  [`chronon_common()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)
  and `time_parts()`) and tzdb names (used in operations with
  timezones).
- Reworked time vectors to be built with S7 rather than vctrs for
  improved double dispatch methods for arithmetic and other operations
  ([\#63](https://github.com/mitchelloharawild/mixtime/issues/63)).

## mixtime 0.2.0

CRAN release: 2026-06-28

### New features

- Added support for multiplication and division of time durations.
- Added
  [`round()`](https://rdrr.io/r/base/Round.html)/[`floor()`](https://rdrr.io/r/base/Round.html)/[`ceiling()`](https://rdrr.io/r/base/Round.html)
  methods for rounding time by chronons. (note: use
  [`time_round()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_round.md),
  [`time_floor()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_round.md),
  and
  [`time_ceiling()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_round.md)
  for rounding to a specified time granule).
- Added casting from time durations to character vectors.
- Added explicit conversion to naive time by using `tz = NA`.

### Improvements

- [`time_unit_full()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_unit_labels.md)
  now uses cli-style pluralisation templates (e.g., `"year{?/s}"`,
  `"centur{?y/ies}"`), enabling accurate plural forms beyond a simple
  `s` suffix. A new `time_unit_plural(x, n)` helper resolves the
  template for a given quantity.
- Continuous time model durations now always show at least one decimal
  place.
- Added formatting support for `NaN`, `Inf`, and `-Inf` values in time
  types.
- Added time zone support for arithmetic.
- Time durations now use the same formatting system and format strings
  as linear and cyclical time.
- Improved [`str()`](https://rdrr.io/r/utils/str.html) output to be more
  compact for each time type.

### Bug fixes

- Fixed incorrect usage of
  [`time_chronon()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_chronon.md)
  causing arithmetic to fail.
- Fixed incompatibilities with vctrs sorting, ptype2, and casting
  methods.
- Fixed formatting of cyclical time with mixed-calendar chronon and
  cycle
  ([\#62](https://github.com/mitchelloharawild/mixtime/issues/62)).
- Fixed divmod of Gregorian day -\> month and day -\> year producing
  incorrect divisors near the year boundary for continuous time dates.
- Fixed [`c()`](https://rdrr.io/r/base/c.html) allowing non-time vectors
  in mixtime vectors.

## mixtime 0.1.0

CRAN release: 2026-05-19

This is the initial CRAN release of the package with provides the core
data types and temporal manipulation for temporal analysis with mixed
granularity data.

### New features

#### Time

- The generic
  [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md)
  constructor for creating mixed temporal vectors that combine time
  points of different granularities (e.g. monthly and quarterly) in a
  single vector via `vecvec`.

#### Linear time

- [`linear_time()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time.md)
  creates linear time vectors with a user-specified chronon (smallest
  indivisible time granule), supporting both discrete (integer) and
  continuous (fractional) time models.
- Convenience functions for common temporal granularities:
  [`year()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md),
  [`yearquarter()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md),
  [`yearmonth()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md),
  [`yearweek()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md),
  [`date()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md),
  and
  [`datetime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md).

#### Cyclical time

- [`cyclical_time()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time.md)
  creates cyclical time vectors representing positions within a
  repeating cycle (e.g. day-of-week, month-of-year).
- Convenience functions for common cyclical temporal granularities:
  [`month_of_year()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md),
  [`day_of_year()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md),
  [`day_of_month()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md),
  [`day_of_week()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md),
  [`week_of_year()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md),
  and
  [`time_of_day()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md).

#### Calendar systems

- Three initial calendar systems:
  - `cal_gregorian`: standard Gregorian calendar with year, quarter,
    month, day, hour, minute, second, and millisecond units.
  - `cal_isoweek`: ISO 8601 week-date calendar with ISO year, week, and
    day units. Weeks always start on Monday; the first week of the year
    is the week containing the first Thursday.
  - `cal_sym454`: Symmetry454 perennial solar calendar with a
    symmetrical 4–5–4 week pattern per quarter and a leap-week rule.

#### Sequences

- [`seq()`](https://rdrr.io/r/base/seq.html) methods for `mixtime` and
  `mt_time` objects support integer, string (e.g. `"1 month"`), and time
  unit `by` arguments, as well as `length.out` and `along.with`.
  Overflow behaviour when step granules differ from sequence granules
  can be controlled with `on_invalid = "nearest"` (default) or
  `"overflow"`.

#### Rounding

- `round_time()`, `floor_time()`, and `ceiling_time()` round time
  objects to a specified time granule, preserving the input class and
  timezone.

#### Formatting

- A mixed-calendar general purpose formatting system is provided for
  `mixtime` objects. The format strings use glue-like
  [`{}`](https://rdrr.io/r/base/Paren.html) substitutions with the
  helper functions `lin(x)` and `cyc(x, y)` to position linear and
  cyclical time components in a string. `x` and `y` are time granules
  from a calendar, which can be used to create general purpose
  mixed-calendar time formats.

#### Timezone support

- [`tz_name()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/tz_name.md)
  extracts the timezone from a time object.
- [`tz_offset()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/tz_offset.md)
  returns the UTC offset for a datetime in its timezone.
- [`tz_abbreviation()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/tz_abbreviation.md)
  returns the timezone abbreviation (e.g. `"EST"`, `"PDT"`).
- [`tz_transitions()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/tz_transitions.md)
  returns a data frame of DST and other timezone transitions between two
  time points.

#### Accessor functions

- [`time_calendar()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_calendar.md)
  extracts the calendar system from a time object.

#### tsibble and fable compatibility

- Methods for `tsibble` index validation are provided, enabling
  `mixtime` vectors to be used as time indexes in `tsibble` objects and
  in forecasting with `fable`.

#### Extensibility

- [`new_calendar()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/new_calendar.md)
  defines a calendar as a named collection of time unit classes, with
  optional inheritance from another calendar.

- [`mt_unit()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_unit.md),
  [`mt_tz_unit()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_unit.md),
  and
  [`mt_loc_unit()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_unit.md)
  primitives for creating new time units.

- [`new_linear_time_fn()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/new_linear_time_fn.md)
  and
  [`new_cyclical_time_fn()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/new_cyclical_time_fn.md)
  are factories for building convenient linear and cyclical time
  functions
  (e.g. [`yearmonth()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)).

- Calendar arithmetic with:

  - [`chronon_divmod()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_divmod.md)
    performs division-with-remainder arithmetic between time granules
    (e.g. 1 day to 1 month), enabling cross-granule calendrical
    arithmetic.
  - [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)
    returns the number of smaller granules contained in a coarser
    granule (e.g. days in 1 month), with context-dependent results for
    variable-length granules.
  - [`chronon_epoch()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_epoch.md)
    returns the epoch offset for a given time unit.

- Displaying time with:

  - [`time_unit_abbr()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_unit_labels.md)
    and
    [`time_unit_full()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_unit_labels.md)
    for time unit text.
  - [`linear_labels()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md)
    and
    [`cyclical_labels()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md)
    for time labels (e.g. Jan, Feb, … for months of year).
  - [`chronon_format_linear()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_format.md)
    and
    [`chronon_format_cyclical()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_format.md)
    for default formatting strings.
  - [`chronon_format_attr()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_format_attr.md)
    for appending attribute information (e.g. timezones)

#### Vignettes

- Extending mixtime - a vignette on how to define new calendars and
  implement calendar arithmetic for temporal operations within the
  calendar’s units and with other calendars.

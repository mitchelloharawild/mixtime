# Linear time points

`linear_time()` creates a vector of linear time points with a specified
chronon (smallest time granule). This function is useful for creating
custom time representations that aren't covered by the convenience
functions like
[`yearmonth()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
or
[`yearweek()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md).

## Usage

``` r
linear_time(
  data,
  chronon = time_chronon(data),
  discrete = !length(data) || any(time_is_discrete(data)),
  calendar = time_calendar(data)
)
```

## Arguments

- data:

  Input data to convert to linear time. Can be:

  - Numeric values (interpreted as chronons since Unix epoch)

  - Character strings (parsed as dates/times)

  - Date or POSIXct objects

  - Other time objects

- chronon:

  A time granule expression representing the chronon (smallest
  indivisible time granule), evaluated in the context of `calendar`. Use
  unquoted expressions like `month(1L)` or `hour(1L)`. Chronons from a
  specific calendar can also be used (e.g. `cal_isoweek$week(1L)`).
  Defaults to the time chronon of the input `data`
  (`time_chronon(data)`).

- discrete:

  Logical. If `TRUE`, returns integer chronons since Unix epoch
  (discrete time domain). If `FALSE`, returns fractional chronons
  allowing representation of fractional time granules (continuous time
  domain). Defaults to the domain of `data`, see
  [`time_domain()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_domain.md).

- calendar:

  Calendar system used to evaluate `chronon` and `granules`. Defaults to
  `time_calendar(data)` for existing time objects. Common options
  include
  [cal_gregorian](https://pkg.mitchelloharawild.com/mixtime/dev/reference/calendar_gregorian.md)
  and
  [cal_isoweek](https://pkg.mitchelloharawild.com/mixtime/dev/reference/calendar_isoweek.md).

## Value

A `mixtime` time vector containing an `mt_linear` vector.

## See also

- [`new_linear_time_fn()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/new_linear_time_fn.md)
  for creating reusable linear time functions

- [`yearmonth()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md),
  [`yearquarter()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md),
  [`year()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  for Gregorian time representations

- [`yearweek()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  for ISO 8601 week-based time

- [cal_gregorian](https://pkg.mitchelloharawild.com/mixtime/dev/reference/calendar_gregorian.md),
  [cal_isoweek](https://pkg.mitchelloharawild.com/mixtime/dev/reference/calendar_isoweek.md)
  for calendar systems

## Examples

``` r
# Hourly time
linear_time(
  Sys.time(),
  chronon = hour(1L)
)
#> <mixtime[1]>
#> [1] 2026-12-22 13h 6.1%

# Monthly time
linear_time(
  Sys.Date(),
  chronon = month(1L)
)
#> <mixtime[1]>
#> [1] 2026 Dec

# Discrete vs continuous time
linear_time(Sys.time(), chronon = day(1L), discrete = TRUE)
#> <mixtime[1]>
#> [1] 2026-12-22
linear_time(Sys.time(), chronon = day(1L), discrete = FALSE)
#> <mixtime[1]>
#> [1] 2026-12-22 54.4%

# ISO week calendar with week-day structure
linear_time(
  Sys.Date(),
  chronon = day(1L),
  calendar = cal_isoweek
)
#> <mixtime[1]>
#> [1] 2026-W52-Tue
```

# Create a mixtime vector

A mixtime is a vector which describes a point in time, or a
[`duration()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration.md).
It uses a calendar definition to translate a vector of numbers into a
point in time.

## Usage

``` r
mixtime(
  data,
  chronon = time_chronon(data),
  cycle = time_cycle(data),
  discrete = !length(data) || any(time_is_discrete(data))
)
```

## Arguments

- data:

  A vector of time values. This can be a character vector (e.g.
  "2024-01-01"), a numeric vector (e.g. seconds since epoch), or a time
  class (e.g. Date, POSIXct, yearmonth, etc.).

- chronon:

  A time granule object representing the smallest indivisible time
  granule (chronon) for the mixtime. This is used to interpret the
  numeric values in `data` and to define the time resolution of the
  mixtime. If not provided, it will be inferred from `data`.

- cycle:

  An optional time granule object representing the cycle for cyclical
  time. This is used to define the repeating cycle for cyclical time
  representations (e.g. day-of-week, month-of-year). If not provided,
  the mixtime will be treated as linear time.

- discrete:

  A logical indicating whether the time values should be treated as
  discrete (integer) or continuous (fractional). This affects how
  numeric values are interpreted and how time arithmetic is performed.
  Defaults to the time domain of `data`, see
  [`time_domain()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_domain.md).

## Value

A `mixtime` object representing the time values in `data` according to
the specified `chronon` and `cycle`.

## Examples

``` r
# Create a mixtime for today
mixtime(Sys.Date())
#> <mixtime[1]>
#> [1] 2026-12-22

# Create a mixtime for the current date and time
mixtime(Sys.time())
#> <mixtime[1]>
#> [1] 2026-12-22 13:03:39 85.5%

# Convert time from tsibble classes to mixtime
mixtime(tsibble::yearmonth("2024 Jan"))
#> <mixtime[1]>
#> [1] 2024 Jan

# Create a mixtime for the time of day (cyclical time)
mixtime(Sys.time(), cycle = cal_gregorian$day(1L))
#> <mixtime[1]>
#> [1] 13:03:39 99.3%

# Specify a timezone for the chronon
mixtime(Sys.time(), chronon = cal_gregorian$second(1L, tz = Sys.timezone()))
#> <mixtime[1]>
#> [1] 2026-12-22 13:03:39 99.9%
mixtime(Sys.time(), chronon = cal_gregorian$second(1L, tz = "Pacific/Honolulu"))
#> <mixtime[1]>
#> [1] 2026-12-22 03:03:40 0.6% HST
mixtime(Sys.time(), chronon = cal_gregorian$second(1L, tz = "Australia/Melbourne"))
#> <mixtime[1]>
#> [1] 2026-12-23 00:03:40 1.4% AEDT

# Dates (and all granularities) can have timezones
mixtime(Sys.time(), chronon = cal_gregorian$day(1L, tz = Sys.timezone()), discrete = TRUE)
#> <mixtime[1]>
#> [1] 2026-12-22
mixtime(Sys.time(), chronon = cal_gregorian$day(1L, tz = "Pacific/Honolulu"), discrete = TRUE)
#> <mixtime[1]>
#> [1] 2026-12-22 HST
mixtime(Sys.time(), chronon = cal_gregorian$day(1L, tz = "Australia/Melbourne"), discrete = TRUE)
#> <mixtime[1]>
#> [1] 2026-12-23 AEDT

# Continuous time tracks progress within the chronon
mixtime(Sys.time(), chronon = cal_gregorian$day(1L, tz = Sys.timezone()), discrete = FALSE)
#> <mixtime[1]>
#> [1] 2026-12-22 54.4%

# Mixtime can combine different granularities and timezones in a vector
now <- Sys.time()
c(
  # Datetime (second chronon) in UTC
  mixtime(now),
  # Date (minute chronon) in local timezone
  mixtime(now, chronon = cal_gregorian$minute(1L, tz = Sys.timezone())),
  # Month (month chronon) in UTC
  mixtime(now, chronon = cal_gregorian$month(1L))
)
#> <mixtime[3]>
#> [1] 2026-12-22 13:03:40 4.6% 2026-12-22 13:03 66.7%   2026 Dec 69.5%          
```

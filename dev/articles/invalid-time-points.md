# Resolving invalid time points

``` r

library(mixtime)
```

Some temporal operations produce time points that don’t exist. Adding
one month to 31 January asks for 31 February, and adding one day to
02:30 on the day before daylight saving starts could produce a local
time in the transition that the clocks skip. There is no single correct
answer to these operations, so mixtime resolves them with one of several
strategies you can choose. This vignette describes where invalid time
points come from, the strategies available, and what each of them
preserves.

## How invalid time points arise

### Irregular cardinality

Calendar arithmetic shifts a time point by decomposing it into calendar
components, shifting the component that matches the duration, and
recomposing the result. Adding one month to `2026-01-31 09:30`
decomposes it into the month (January 2026), and finer components (day
of the month 31 at time of day 09:30), then increments the month to
February 2026 producing the invalid time point of `2026-02-31 09:30`.

Recomposing only fails when a component’s valid range depends on the
components around it. There are always 24 hours in a day and 60 minutes
in an hour, so shifting by hours or minutes never produces an invalid
time of day. These granularities have a *regular cardinality*. The
number of days in a month varies from 28 to 31, so the day of the month
has an *irregular cardinality* with respect to months, and day 31 is
invalid in February.

``` r

# Valid: day 15 exists in every month
date("2026-01-15") + months(1L)
#> <mixtime[1]>
#> [1] 2026-02-15

# Invalid: February 2026 has no day 31
linear_time("2026-01-31 09:30", chronon = minute(1L), calendar = cal_gregorian) + months(1L)
#> <mixtime[1]>
#> [1] 2026-02-28 09:30
```

Only the invalid component needs resolving. In the example above, the
month and the time of day are both still valid, and only the day of the
month is out of range.

The same problem arises wherever one granularity doesn’t fit a whole
number of times into another, such as leap days within years, or the
53rd week of a long ISO week year.

``` r

# 2025 has no 29 February
date("2024-02-29") + years(1L)
#> <mixtime[1]>
#> [1] 2025-02-28

# The ISO week year 2021 has no 53rd week
time_shift(yearweek("2020 W53"), years(1L, calendar = cal_isoweek))
#> <mixtime[1]>
#> [1] 2021 W52
```

### Daylight saving time

Shifting a time zone aware time point by days or longer keeps its local
clock time: one day after 09:00 is 09:00 the next day, even if the day
is only 23 hours long. When daylight saving starts, the clocks skip part
of the day, and a local time in that gap doesn’t exist.

In Melbourne, the clocks went forward from 02:00 to 03:00 on 4 October
2026, so 02:30 that day never happened.

``` r

x <- linear_time("2026-10-03 02:30", chronon = minute(1L, tz = "Australia/Melbourne"), calendar = cal_gregorian)
x + days(1L)
#> <mixtime[1]>
#> [1] 2026-10-04 01:30 AEST
```

Shifting by hours, minutes or seconds adds elapsed time instead, so it
never lands in a gap. Twenty-four hours after 02:30 is 03:30, since one
hour was skipped.

``` r

x + hours(24L)
#> <mixtime[1]>
#> [1] 2026-10-04 03:30 AEDT
```

When daylight saving ends, the clocks repeat part of the day, and a
local time in the overlap happens twice. Such a time is *ambiguous*
rather than invalid, and mixtime resolves it to its earliest occurrence
(equivalent to 24 hours for day increments).

``` r

datetime("2026-04-04 02:30:00", tz = "Australia/Melbourne") + days(1L)
#> <mixtime[1]>
#> [1] 2026-04-05 02:30:00 AEDT
```

### Parsing

Text describing a time point that doesn’t exist fails to parse, and
becomes `NA` with a warning. This includes dates that don’t exist in the
calendar, and local times skipped in the time zone.

``` r

date("2026-02-30")
#> Warning: 1 value failed to parse and was set to `NA`.
#> ✖ "2026-02-30"
#> <mixtime[1]>
#> [1] NA
datetime("2026-10-04 02:30:00", tz = "Australia/Melbourne")
#> Warning: 1 value does not exist in time zone "Australia/Melbourne" and was set to `NA`.
#> ℹ It falls in local time skipped by a time zone change (e.g. when daylight
#>   saving starts).
#> <mixtime[1]>
#> [1] NA
```

The rest of this vignette describes resolving invalid results from
operations, which is controlled with the `on_invalid` argument.

## Resolution strategies

[`time_shift()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_shift.md)
and [`seq()`](https://rdrr.io/r/base/seq.html) resolve invalid time
points with their `on_invalid` argument. The table below shows each
strategy applied to the invalid `2026-02-31 09:30`, from adding one
month to `2026-01-31 09:30`. Each strategy keeps a different aspect of
the intended result, at the expense of others.

| `on_invalid` | Result | Preserves | Sacrifices |
|----|----|----|----|
| `"clamp"` (default) | `2026-02-28 09:30` | target month; finer components | target distance; order |
| `"previous"` | `2026-02-28 23:59` | target month; order | finer components |
| `"next"` | `2026-03-01 00:00` | order | target month; finer components |
| `"overflow"` | `2026-03-03 09:30` | offset from the start of the target month; finer components | target month; order |
| `"reject"` | `NA` with a warning | every invariant, by producing no result | a result |
| `"error"` | an error | every invariant, by producing no result | a result |

![Timeline from 27 February to 3 March 2026, with the nonexistent 29 to
31 February as a gap. From the invalid 31 February 09:30, clamp moves
back to 28 February 09:30, overflow forward to 3 March 09:30, previous
to 28 February 23:59 just before the gap, and next to 1 March 00:00 just
after it. Error stops at the invalid time with no
result.](figures/invalid-month-end.png)

``` r

x <- linear_time("2026-01-31 09:30", chronon = minute(1L), calendar = cal_gregorian)
```

### Clamp

`"clamp"` reduces the invalid component to the last value in its valid
range, leaving the other components unchanged. The day of the month
becomes 28, and the time of day stays at 09:30. This is the default, and
what most people expect from adding months.

``` r

time_shift(x, months(1L), on_invalid = "clamp")
#> <mixtime[1]>
#> [1] 2026-02-28 09:30
```

### Previous and next

`"previous"` and `"next"` resolve to the valid time points either side
of the invalid one. `"previous"` gives the last time point in the target
month, and `"next"` gives the first time point in the month after it.
Neither keeps the time of day, since the result is at a boundary of the
target month.

``` r

time_shift(x, months(1L), on_invalid = "previous")
#> <mixtime[1]>
#> [1] 2026-02-28 23:59
time_shift(x, months(1L), on_invalid = "next")
#> <mixtime[1]>
#> [1] 2026-03-01 00:00
```

For dates, `"previous"` gives the same result as `"clamp"`, since there
are no finer components to keep. `"next"` gives the first day of the
following month.

``` r

time_shift(date("2026-01-31"), months(1L), on_invalid = "previous")
#> <mixtime[1]>
#> [1] 2026-02-28
time_shift(date("2026-01-31"), months(1L), on_invalid = "next")
#> <mixtime[1]>
#> [1] 2026-03-01
```

The last time point in February depends on the time point’s chronon. For
discrete time it is the last chronon in the month (the minute starting
at 23:59 above). Continuous time has no last instant before March, so
`"previous"` gives the end of February, which is the same instant as the
start of March given by `"next"`.

``` r

xc <- linear_time(
  "2026-01-31 09:30", chronon = minute(1L), calendar = cal_gregorian,
  discrete = FALSE
)
time_shift(xc, months(1L), on_invalid = "previous") ==
  time_shift(xc, months(1L), on_invalid = "next")
#> [1] TRUE
```

### Overflow

`"overflow"` lets the invalid component carry into the following month.
31 February is three days past the end of February 2026, so it becomes 3
March, keeping the time of day.

``` r

time_shift(x, months(1L), on_invalid = "overflow")
#> <mixtime[1]>
#> [1] 2026-03-03 09:30
```

### Reject and error

`"reject"` and `"error"` refuse to resolve invalid time points, since
the operation doesn’t have a single correct answer. `"reject"` replaces
them with `NA` and warns, while `"error"` stops with an error that gives
their positions.

``` r

time_shift(x, months(1L), on_invalid = "reject")
#> Warning: 1 time point did not exist in the target granule and was replaced with "NA".
#> ℹ Set `on_invalid` to "clamp", "previous", "next", or "overflow" to resolve
#>   them to valid time points instead.
#> <mixtime[1]>
#> [1] NA
```

``` r

time_shift(x, months(1L), on_invalid = "error")
#> Error:
#> ! 1 time point did not exist in the target granule, at position 1.
#> ℹ Set `on_invalid` to "clamp", "previous", "next", or "overflow" to resolve
#>   them to valid time points instead.
```

### Daylight saving time

The same strategies resolve local times skipped by daylight saving. The
gap is treated like the end of February: `"clamp"` moves back by the
size of the gap, `"previous"` and `"next"` give the times either side of
it, and `"overflow"` moves forward by the size of the gap.

![Timeline of 4 October 2026 in Melbourne from 00:00 AEST to 04:00 AEDT,
with the hour from 02:00 skipped by daylight saving as a gap. From the
invalid 02:30, clamp moves back to 01:30, overflow forward to 03:30,
previous to 01:59 just before the gap, and next to 03:00 just after it.
Error stops at the invalid time with no
result.](figures/invalid-dst.png)

``` r

x <- linear_time("2026-10-03 02:30", chronon = minute(1L, tz = "Australia/Melbourne"), calendar = cal_gregorian)
time_shift(x, days(1L), on_invalid = "clamp")
#> <mixtime[1]>
#> [1] 2026-10-04 01:30 AEST
time_shift(x, days(1L), on_invalid = "previous")
#> <mixtime[1]>
#> [1] 2026-10-04 01:59 AEST
time_shift(x, days(1L), on_invalid = "next")
#> <mixtime[1]>
#> [1] 2026-10-04 03:00 AEDT
time_shift(x, days(1L), on_invalid = "overflow")
#> <mixtime[1]>
#> [1] 2026-10-04 03:30 AEDT
```

## Sequences

[`seq()`](https://rdrr.io/r/base/seq.html) takes the same `on_invalid`
argument. Each time point in the sequence is shifted from the start,
rather than from the previous time point, so a time point clamped in
February doesn’t affect the rest of the sequence.

Since a sequence can resolve many time points at once,
[`seq()`](https://rdrr.io/r/base/seq.html) warns when it clamps without
a strategy being chosen.

``` r

seq(date("2026-01-31"), by = "1 month", length.out = 4)
#> Warning: Some time points in the sequence fall past the end of a shorter month.
#> ! Clamping them to the last valid time point in that month, `on_invalid =
#>   "clamp"` (the default).
#> ℹ Specify `on_invalid`, or set the `mixtime.on_invalid` option, to suppress
#>   this warning.
#> <mixtime[4]>
#> [1] 2026-01-31 2026-02-28 2026-03-31 2026-04-30
```

Choosing a strategy explicitly silences the warning.

``` r

seq(date("2026-01-31"), by = "1 month", length.out = 4, on_invalid = "clamp")
#> <mixtime[4]>
#> [1] 2026-01-31 2026-02-28 2026-03-31 2026-04-30
seq(date("2026-01-31"), by = "1 month", length.out = 4, on_invalid = "next")
#> <mixtime[4]>
#> [1] 2026-01-31 2026-03-01 2026-03-31 2026-05-01
```

## Choosing a default

The `+` and `-` operators can’t take an `on_invalid` argument, so they
use the default strategy. The default is set by the `mixtime.on_invalid`
option, which is `"clamp"` unless set. The option also sets the default
for
[`time_shift()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_shift.md)
and [`seq()`](https://rdrr.io/r/base/seq.html), and setting it silences
the warning from [`seq()`](https://rdrr.io/r/base/seq.html).

``` r

date("2026-01-31") + months(1L)
#> <mixtime[1]>
#> [1] 2026-02-28

options(mixtime.on_invalid = "next")
date("2026-01-31") + months(1L)
#> <mixtime[1]>
#> [1] 2026-03-01
seq(date("2026-01-31"), by = "1 month", length.out = 4)
#> <mixtime[4]>
#> [1] 2026-01-31 2026-03-01 2026-03-31 2026-05-01
```

Setting the option to `"error"` makes any invalid time point stop the
analysis, which can be useful for checking that no time points are being
silently resolved.

``` r

options(mixtime.on_invalid = "error")
date("2026-01-31") + months(1L)
#> Error:
#> ! 1 time point did not exist in the target granule, at position 1.
#> ℹ Set `on_invalid` to "clamp", "previous", "next", or "overflow" to resolve
#>   them to valid time points instead.
```

## Composing time from components

[`time_compose()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_compose.md)
builds time points from their components, such as the day, hour and
minute from
[`time_components()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_components.md).
Time zone aware components are composed in local time, so they meet the
same daylight saving problems as calendar arithmetic.

A local time in the hour repeated when daylight saving ends is
ambiguous.
[`time_compose()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_compose.md)
resolves it to its earliest occurrence, the same as
[`time_shift()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_shift.md),
but warns when the components don’t say which occurrence was meant,
since the components alone describe both.

``` r

x <- datetime("2026-04-05 01:30:00", tz = "Australia/Melbourne") + hours(c(1L, 2L))
x
#> <mixtime[2]>
#> [1] 2026-04-05 02:30:00 AEDT 2026-04-05 02:30:00 AEST
parts <- time_components(x, d = lin(day), h = cyc(hour, day), m = cyc(minute, hour))
time_compose(parts$d, parts$h, parts$m)
#> Warning: 2 composed times are ambiguous in time zone "Australia/Melbourne" and were
#> resolved to their earliest occurrence.
#> ℹ They occur twice, in local time repeated by a time zone change (e.g. when
#>   daylight saving ends), at positions 1 and 2.
#> ℹ To avoid the ambiguity:
#> • Supply the UTC offset or time zone abbreviation of each time with `offset`,
#>   e.g. `offset = tz_offset(x)` or `offset = c("AEDT", "AEST")`.
#> • Include a time zone aware `lin()` component finer than the repeated time,
#>   such as `lin(hour)` from `time_components()`.
#> • Compose in UTC, or a time zone without daylight saving.
#> • Choose a strategy with `on_ambiguous` (or the `mixtime.on_ambiguous` option)
#>   to silence this warning.
#> <mixtime[2]>
#> [1] 2026-04-05 02:30 AEDT 2026-04-05 02:30 AEDT
```

The warning lists ways to avoid the ambiguity. The most direct is to
give the UTC offset of each time with `offset`, either as a duration or
as a time zone abbreviation.

``` r

time_compose(parts$d, parts$h, parts$m, offset = tz_offset(x))
#> <mixtime[2]>
#> [1] 2026-04-05 02:30 AEDT 2026-04-05 02:30 AEST
time_compose(parts$d, parts$h, parts$m, offset = c("AEDT", "AEST"))
#> <mixtime[2]>
#> [1] 2026-04-05 02:30 AEDT 2026-04-05 02:30 AEST
```

A time zone aware
[`lin()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md)
component finer than the repeated time, such as `lin(hour)`, already
identifies the occurrence, so it needs no offset.

``` r

parts <- time_components(x, h = lin(hour), m = cyc(minute, hour))
time_compose(parts$h, parts$m)
#> <mixtime[2]>
#> [1] 2026-04-05 02:30 AEDT 2026-04-05 02:30 AEST
```

Otherwise, `on_ambiguous` chooses the occurrence: `"earliest"` or
`"latest"`, or `"reject"` and `"error"` to refuse. Choosing it, or
setting the `mixtime.on_ambiguous` option, silences the warning.

``` r

parts <- time_components(x, d = lin(day), h = cyc(hour, day), m = cyc(minute, hour))
time_compose(parts$d, parts$h, parts$m, on_ambiguous = "latest")
#> <mixtime[2]>
#> [1] 2026-04-05 02:30 AEST 2026-04-05 02:30 AEST
```

A local time skipped when daylight saving starts is resolved by the
`mixtime.on_invalid` option, as described above. With an `offset`, it is
the instant that offset describes: 02:30 AEST, on the day Melbourne’s
clocks skip from 02:00 AEST to 03:00 AEDT, is 03:30 AEDT.

## Costs of resolving invalid time points

Every strategy that produces a result changes the behaviour of the
arithmetic, in ways worth knowing when choosing one.

Calendar arithmetic involving invalid dates is not associative. Adding
one month twice clamps in February, and the lost days aren’t recovered
in March, whereas adding two months at once never passes through
February.

``` r

date("2026-01-31") + months(1L) + months(1L)
#> <mixtime[1]>
#> [1] 2026-03-28
date("2026-01-31") + months(2L)
#> <mixtime[1]>
#> [1] 2026-03-31
```

Nor is it reversible. Adding and subtracting one month doesn’t return to
the starting date.

``` r

date("2026-01-31") + months(1L) - months(1L)
#> <mixtime[1]>
#> [1] 2026-01-28
```

Only `"previous"` and `"next"` preserve the order of the time points
being shifted, although distinct time points may become equal. Clamping
keeps the time of day, so a later day with an earlier time can end up
before an earlier day with a later time. Overflowing carries further
past the end of the month for later days, so 31 January can overtake 1
February.

``` r

y <- datetime(c("2026-01-29 23:00:00", "2026-01-31 08:00:00"))
time_shift(y, months(1L), on_invalid = "clamp")
#> <mixtime[2]>
#> [1] 2026-02-28 23:00:00 2026-02-28 08:00:00
time_shift(y, months(1L), on_invalid = "previous")
#> <mixtime[2]>
#> [1] 2026-02-28 23:59:59 2026-02-28 23:59:59

time_shift(date(c("2026-01-31", "2026-02-01")), months(1L), on_invalid = "overflow")
#> <mixtime[2]>
#> [1] 2026-03-03 2026-03-01
```

When the order of time points matters, such as when shifting the index
of a time series, `"previous"` or `"next"` are safer choices than the
default.

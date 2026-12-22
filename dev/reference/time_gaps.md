# Find gaps in time

- `time_gaps()` finds the start, end and size of each gap in a time
  vector.

- `time_is_ordered()` checks if time is strictly increasing.

## Usage

``` r
time_gaps(x, range = base::range(x))

time_is_ordered(x)
```

## Arguments

- x:

  A `mixtime` vector of linear time. For `time_gaps()`, other time
  classes (e.g. `Date`) need to be converted first, as their chronon
  depends on their spacing.

- range:

  The first and last time points to find gaps between, with the same
  chronon as `x`. This must include all of `x`. By default, only gaps
  within `x` are found.

## Value

- `time_gaps()` returns a data frame with a row for each gap, and
  columns: the first (`from`) and last (`to`) missing time point, and
  the number of missing time points (`n`).

- `time_is_ordered()` returns `TRUE` or `FALSE`.

## Details

A gap is one or more chronons missing between consecutive time points.
For example, dates observed weekly have gaps of 6 days, but no gaps once
converted with
[`yearweek()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md).
Chronons are consecutive across daylight saving changes.

`time_gaps()` needs discrete time of a single chronon, which is strictly
increasing and has no missing values.

`time_is_ordered()` also accepts other time classes, continuous time and
mixed chronons. Mixed chronons are ordered as described in
[mixtime-order](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime-order.md).

## See also

[`time_is_complete_at()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_is_complete_at.md)
to find incomplete granules, such as years with missing months.

## Examples

``` r
x <- yearmonth("2020 Jan") + c(0L, 1L, 4L)

gaps <- time_gaps(x)
gaps
#>       from       to n
#> 1 2020 Mar 2020 Apr 2

# Every time point in the gaps
rep(gaps$from, gaps$n) + sequence(gaps$n) - 1L
#> <mixtime[2]>
#> [1] 2020 Mar 2020 Apr

# Include time missing from the end of the year
time_gaps(x, range = yearmonth(c("2020 Jan", "2020 Dec")))
#>       from       to n
#> 1 2020 Mar 2020 Apr 2
#> 2 2020 Jun 2020 Dec 7

# Dates observed weekly
time_gaps(yearweek(date("2020-01-01") + c(0L, 7L, 28L)))
#>       from       to n
#> 1 2020 W03 2020 W04 2

time_is_ordered(x)
#> [1] TRUE
time_is_ordered(rev(x))
#> [1] FALSE
```

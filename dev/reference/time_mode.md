# Identify the mode of time

The mode of time describes how time is anchored to the timeline, and so
how it can be ordered and compared. Time is either linear, cyclical or a
duration.

## Usage

``` r
time_mode(x)
```

## Arguments

- x:

  A time object.

## Value

The class of time vector for the mode of `x`:
[mt_linear](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md),
[mt_cyclical](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md),
[mt_cyclical_free](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md)
or
[mt_duration](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md).
If the mode of `x` is unknown (e.g. for numbers and text), their parent
class
[mt_time](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md)
is returned.

## Details

`time_mode()` is a generic function, so other packages can add methods
to set the mode of their time classes. It is used by
[`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md)
to choose the type of time vector to create. The modes of time are:

- Linear
  ([mt_linear](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md)):
  a point on the timeline (e.g. 2020-01-01).

- Cyclical: a position within a repeating cycle. This is either located
  ([mt_cyclical](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md))
  if the enclosing cycle is known (e.g. the month of the year of
  2020-01-01), or underspecified
  ([mt_cyclical_free](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md))
  if it isn't (e.g. March of any year).

- Duration
  ([mt_duration](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md)):
  an amount of time without an anchor (e.g. 3 days).

All elements of a mixtime share one mode of time, so combining different
modes (e.g. with [`c()`](https://rdrr.io/r/base/c.html)) is an error.
They have no common order or distance, so are best stored in separate
vectors or columns.

[`hms::hms()`](https://hms.tidyverse.org/reference/hms.html) times are
an underspecified time of day, unless any are outside of a day (e.g. 25
hours) in which case they are all durations.

This is not the statistical mode (the most common value), or the storage
[`mode()`](https://rdrr.io/r/base/mode.html) of an object.

## See also

[`time_is_linear()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md),
[`time_is_cyclical()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md),
[`time_is_cyclical_free()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md)
and
[`time_is_duration()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md)
to test the mode of each value, and
[`time_domain()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_domain.md)
for the time domain.

## Examples

``` r
identical(time_mode(Sys.Date()), mt_linear)
#> [1] TRUE
identical(time_mode(month_of_year(Sys.Date())), mt_cyclical)
#> [1] TRUE
identical(time_mode(month_of_year(3)), mt_cyclical_free)
#> [1] TRUE
identical(time_mode(as.difftime(1, units = "hours")), mt_duration)
#> [1] TRUE
```

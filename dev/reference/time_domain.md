# Identify the domain of time

Time is either in the discrete or continuous time domain. Discrete times
are *spans* which cover the whole of their chronon (e.g. the day
2020-01-01), while continuous times are *instants* (e.g. noon on
2020-01-01).

## Usage

``` r
time_domain(x)

time_is_discrete(x)

time_is_continuous(x)
```

## Arguments

- x:

  A time object.

## Value

`time_domain()` returns a character vector the same length as `x`, of
`"discrete"` or `"continuous"`. `time_is_discrete()` and
`time_is_continuous()` return logical vectors the same length as `x`.

## Details

`time_domain()` is a generic function, so other packages can add methods
to set the domain of their time classes. It is used by
[`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md),
[`linear_time()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time.md),
[`cyclical_time()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time.md)
and
[`duration()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration.md)
to choose whether the result is discrete, unless their `discrete`
argument is provided. The result is discrete if any of the data are:
every instant is within a span, but which instant of a span is meant is
indeterminate.

The domain of common time classes is:

- `mixtime`: discrete if stored as integers, and continuous if stored as
  doubles.

- Numbers: discrete for integers (`1L`), and continuous for doubles
  (`1`).

- [base::POSIXct](https://rdrr.io/r/base/DateTimeClasses.html),
  [base::difftime](https://rdrr.io/r/base/difftime.html),
  [`lubridate::period()`](https://lubridate.tidyverse.org/reference/period.html)
  and [`hms::hms()`](https://hms.tidyverse.org/reference/hms.html):
  discrete if every value is a whole number of its unit (seconds for
  datetimes), and otherwise continuous.

- [base::Date](https://rdrr.io/r/base/Dates.html) and any other class:
  discrete.

This is not the time domain of signal processing, which is contrasted
with the frequency domain.

## See also

[`time_chronon()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_chronon.md)
and
[`time_cycle()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_cycle.md)
for the granules of time.

## Examples

``` r
time_domain(Sys.Date())
#> [1] "discrete"
time_domain(Sys.time())
#> [1] "continuous"

x <- c(year(2020L), year(2020.5))
time_domain(x)
#> [1] "discrete"   "continuous"
time_is_discrete(x)
#> [1]  TRUE FALSE
time_is_continuous(x)
#> [1] FALSE  TRUE
```

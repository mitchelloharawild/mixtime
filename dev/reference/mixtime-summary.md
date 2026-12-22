# Averages and quantiles of time

Summarise the location of linear time and durations.

## Usage

``` r
# S3 method for class '`mixtime::mixtime`'
mean(x, ..., na.rm = FALSE)

# S3 method for class '`mixtime::mixtime`'
quantile(x, probs = seq(0, 1, 0.25), na.rm = FALSE,
  names = TRUE, type = 7, ...)

# S3 method for class '`mixtime::mixtime`'
median(x, na.rm = FALSE, ...)

# S3 method for class '`mixtime::mixtime`'
summary(object, ...)
```

## Arguments

- x, object:

  A `mixtime` vector of linear time or durations.

- ...:

  Additional arguments for methods.

- na.rm:

  If `TRUE`, missing values are removed.

- probs, names, type:

  See [`stats::quantile()`](https://rdrr.io/r/stats/quantile.html).

## Value

A `mixtime` vector. [`summary()`](https://rdrr.io/r/base/summary.html)
gives a list of the minimum, quartiles, median, mean and maximum, with
the number of missing values.

## Details

The mean is always continuous time. Discrete times span their chronon,
so their mean is the average of all the time they cover: the midpoint of
each span, weighted by its duration. For example, the mean of a year is
halfway through it, and 31 days of January have more weight than 28 days
of February. Continuous times are instants, which are weighted equally.

The median and quantiles are values of `x` where possible. Quantiles
between two different values are continuous time (or durations),
interpolated between the midpoints of the values.

Cyclical time has no mean or quantiles, since its positions wrap around.

## Examples

``` r
x <- yearmonth(as.Date("2024-01-01")) + 0:3
mean(x)
#> <mixtime[1]>
#> [1] 2024 Mar 1.6%
median(x)
#> <mixtime[1]>
#> [1] 2024 Mar 1.6%
quantile(x)
#> <mixtime[5]>
#> [1] 2024 Jan       2024 Feb 24.1% 2024 Mar 1.6%  2024 Mar 74.6% 2024 Apr      
summary(x)
#>           Min.        1st Qu.         Median           Mean        3rd Qu. 
#>       2024 Jan 2024 Feb 24.1%  2024 Mar 1.6%  2024 Mar 1.6% 2024 Mar 74.6% 
#>           Max. 
#>       2024 Apr 

# A mean is weighted by the duration of each time
mean(c(year(2024L), yearmonth(as.Date("2025-01-01"))))
#> <mixtime[1]>
#> [1] 2024 Jul 53.2%

mean(days(1:4))
#> <mixtime[1]>
#> [1] 2.5 days
```

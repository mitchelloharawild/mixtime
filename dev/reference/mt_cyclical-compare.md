# Comparison operators for cyclical time (`mt_cyclical`)

A cyclical time value stores an absolute chronon count but *means* a
position within its cycle (e.g.
[`day_of_week()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md)
means a weekday, not a particular Wednesday). Comparison therefore
reduces both operands to their position within the cycle - the same
reduction [`format()`](https://rdrr.io/r/base/format.html) displays -
and compares those:

- `day_of_week(date("2020-01-15")) == day_of_week(date("2020-01-22"))`
  is `TRUE`, since both are a Wednesday.

- `day_of_year(date("2020-01-15")) == day_of_year(date("2021-01-15"))`
  is `TRUE`, since both are the 15th day of their year.

Both operands must share a `cycle`: a cycle is a modulus rather than a
unit, so there is no meaningful common cycle between (say) a weekday and
a day-of-year, and comparing them is an error. Differing *chronons*
within a shared cycle are reconciled as they are for
[mt_linear](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_linear-compare.md):
both positions are expressed in the finest common chronon, and a
discrete value spans the closed interval of its chronon, so

- `a == b` iff `start(a) == start(b)` and `end(a) == end(b)`

- `a < b`/`a > b` iff `a`/`b` ends at or before the other begins (a gap,
  or just adjacency - see
  [mt_linear-compare](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_linear-compare.md)
  for why this includes adjacency)

- `a <= b` iff `end(a) <= end(b)`, `a >= b` iff `start(a) >= start(b)`

As for `mt_linear`, this is not a total order when chronons differ.
Ordering follows the position within the cycle (so `Mon < Wed`); the
cycle's wrap-around is not treated as circular.

## Usage

``` r
# S4 method for class 'mt_cyclical'
e1 == e2
# S4 method for class 'mt_cyclical'
e1 != e2
# S4 method for class 'mt_cyclical'
e1 < e2
# S4 method for class 'mt_cyclical'
e1 <= e2
# S4 method for class 'mt_cyclical'
e1 > e2
# S4 method for class 'mt_cyclical'
e1 >= e2
```

## Arguments

- e1, e2:

  `mt_cyclical` vectors sharing a cycle (or values castable to one, such
  as strings). Plain numeric vectors are positions within the cycle, as
  displayed and as
  [`cyclical_time()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time.md)
  reads them, so `month_of_year(x) == 4` compares with April and
  `day_of_week(x) >= 6` with Saturday. Positions outside of the cycle
  are missing. Whole numbers are discrete when compared with discrete
  time. `%in%` also uses positions for numbers (from R 4.2.0), where
  positions outside of the cycle don't match.
  [`match()`](https://rdrr.io/r/base/match.html) uses labels instead.

## Value

A logical vector.

## Examples

``` r
x <- yearmonth("2020 Jan") + 0:11
x[month_of_year(x) == 4]
#> <mixtime[1]>
#> [1] 2020 Apr
x[month_of_year(x) <= month_of_year(yearmonth("1999 Mar"))]
#> <mixtime[3]>
#> [1] 2020 Jan 2020 Feb 2020 Mar
```

# Constructor for mixtime vectors

Creates a `mixtime` vector, which can contain time points of different
granularities (e.g. monthly and quarterly) in a single vector via
`vecvec`.

## Usage

``` r
new_mixtime(x = mt_linear())
```

## Arguments

- x:

  A mixtime time vector (e.g. created with
  [`mt_linear()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md))
  to wrap in a mixtime class.

## Value

A `mixtime` object. Its elements can have different granularities, but
share one [mode of
time](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_mode.md).

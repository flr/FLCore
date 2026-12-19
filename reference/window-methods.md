# Extract or extend a time window of an FLR object

Subsets an FLR object to a range of years (or cohorts, for `FLCohort`),
or extends it with missing values when the window goes beyond its range.

## Usage

``` r
# S4 method for class 'FLArray'
window(
  x,
  start = dims(x)$minyear,
  end = dims(x)$maxyear,
  extend = TRUE,
  frequency = 1
)

# S4 method for class 'FLQuantDistr'
window(x, ...)

# S4 method for class 'FLPar'
window(
  x,
  start = as.numeric(dimnames(x)$year[1]),
  end = as.numeric(dimnames(x)$year[length(dimnames(x)$year)]),
  extend = TRUE,
  frequency = 1
)

# S4 method for class 'FLComp'
window(
  x,
  start = dims(x)$minyear,
  end = dims(x)$maxyear,
  extend = TRUE,
  frequency = 1
)

# S4 method for class 'predictModel'
window(x, ...)

# S4 method for class 'FLCohort'
window(
  x,
  start = dims(x)$mincohort,
  end = dims(x)$maxcohort,
  extend = TRUE,
  frequency = 1
)

# S4 method for class 'FLlst'
window(x, ...)

# S4 method for class 'FLQuantJK'
window(x, ...)
```

## Arguments

- x:

  An object of an FLR class, such as `FLArray`, `FLComp`, `FLPar` or
  `FLQuantJK`.

- ...:

  Further arguments passed to methods.

- start:

  First year, or first cohort for `FLCohort`, of the window. Defaults to
  the first year (or cohort) of `x`.

- end:

  Last year, or last cohort for `FLCohort`, of the window. Defaults to
  the last year (or cohort) of `x`.

- extend:

  Logical or numeric; if `TRUE` (default) the object is extended when
  the window goes beyond its range. If `FALSE`, an error is raised
  instead. If numeric, it is the number of years added after `end`.

- frequency:

  Step between years (or cohorts) in the window; defaults to 1.

## See also

[`stats::window()`](https://rdrr.io/r/stats/window.html)

## Author

The FLR Team

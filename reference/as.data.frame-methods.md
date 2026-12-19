# Convert FLR objects to data frames

Converts FLR objects, such as `FLQuant`, `FLQuants`, `FLPar` or
`FLComp`, to a `data.frame`, one row per value. Optional columns can be
added for the cohort, time step, date and units.

## Usage

``` r
# S4 method for class 'FLArray,missing,missing'
as.data.frame(x)

# S4 method for class 'FLArray,ANY,missing'
as.data.frame(x, row.names = NULL)

# S4 method for class 'FLQuant,missing,missing'
as.data.frame(
  x,
  cohort = FALSE,
  timestep = FALSE,
  date = FALSE,
  drop = FALSE,
  units = FALSE
)

# S4 method for class 'FLQuant,ANY,missing'
as.data.frame(
  x,
  row.names,
  cohort = FALSE,
  timestep = FALSE,
  date = FALSE,
  drop = FALSE,
  units = FALSE
)

# S4 method for class 'FLQuantPoint,missing,missing'
as.data.frame(
  x,
  cohort = FALSE,
  timestep = FALSE,
  date = FALSE,
  drop = FALSE,
  units = FALSE
)

# S4 method for class 'FLQuantPoint,ANY,missing'
as.data.frame(
  x,
  row.names,
  cohort = FALSE,
  timestep = FALSE,
  date = FALSE,
  drop = FALSE,
  units = FALSE
)

# S4 method for class 'FLPar,ANY,ANY'
as.data.frame(x, row.names = "col", optional = FALSE, drop = FALSE)

# S4 method for class 'FLComp,missing,missing'
as.data.frame(
  x,
  row.names,
  optional,
  drop = FALSE,
  cohort = FALSE,
  units = FALSE
)

# S4 method for class 'FLQuants,ANY,missing'
as.data.frame(x, row.names, drop = FALSE, qname = "qname", ...)

# S4 method for class 'FLQuants,missing,missing'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)

# S4 method for class 'FLCohorts,missing,missing'
as.data.frame(x)

# S4 method for class 'FLComps,missing,missing'
as.data.frame(x)
```

## Arguments

- x:

  An FLR object, such as `FLArray`, `FLPar`, `FLQuant`, `FLQuants`,
  `FLQuantPoint`, `FLComp`, `FLCohorts` or `FLComps`.

- row.names:

  Row names of the data frame, as a character vector or `NULL`
  (default). For `FLPar`, defaults to `"col"`.

- optional:

  Logical; not used, included for compatibility with
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html).

- ...:

  Further arguments passed to methods.

- cohort:

  Logical; if `TRUE`, a `cohort` column (year minus age) is added.
  Defaults to `FALSE`.

- timestep:

  Logical; if `TRUE`, a `timestep` column is added. Defaults to `FALSE`.

- date:

  Logical; if `TRUE`, a `date` column is added. Defaults to `FALSE`.

- drop:

  Logical; if `TRUE`, dimensions with a single value are dropped from
  the output. Defaults to `FALSE`.

- units:

  Logical; if `TRUE`, a `units` column is added. Defaults to `FALSE`.

- qname:

  Name of the column identifying each element of an `FLQuants` object;
  defaults to `"qname"`.

## See also

[`base::as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)

## Author

The FLR Team

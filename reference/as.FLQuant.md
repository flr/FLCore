# Coerce objects to FLQuant

Creates an `FLQuant` from an array, matrix, vector, `data.frame` or
another `FLQuant`, by calling [`FLQuant()`](FLQuant.md).

## Usage

``` r
as.FLQuant(x, ...)

# S4 method for class 'array'
as.FLQuant(x, ...)

# S4 method for class 'matrix'
as.FLQuant(x, ...)

# S4 method for class 'FLQuant'
as.FLQuant(x, ...)

# S4 method for class 'vector'
as.FLQuant(x, ...)

# S4 method for class 'data.frame'
as.FLQuant(x, units = "NA", ...)
```

## Arguments

- x:

  Object to convert: an `array`, `matrix`, `vector`, `data.frame` or
  `FLQuant`.

- ...:

  Further arguments passed to [`FLQuant()`](FLQuant.md).

- units:

  For `data.frame` objects, the units of measurement, used when the data
  has no `units` column. Defaults to `"NA"`.

## See also

[`FLQuant()`](FLQuant.md)

## Author

The FLR Team

# Coerce a data.frame to FLStock

Creates an `FLStock` from a `data.frame` in long format, with one slot
per value of the `slot` column.

## Usage

``` r
as.FLStock(object, ...)

# S4 method for class 'data.frame'
as.FLStock(object, units = missing, ...)
```

## Arguments

- object:

  A `data.frame` to convert.

- ...:

  Named arguments, matching `FLStock` slots, used to set those slots of
  the returned object.

- units:

  Units of measurement to set on the returned `FLStock`. If missing, the
  units in the data are kept.

## See also

[`FLStock()`](FLStock.md)

## Author

The FLR Team

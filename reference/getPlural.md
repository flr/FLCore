# Get the plural name of an FLR class

Returns the name of the plural class that holds objects of a given
class, for example `FLQuants` for `FLQuant` objects. Used when combining
objects into lists.

## Usage

``` r
getPlural(object, ...)

# S4 method for class 'ANY'
getPlural(object)

# S4 method for class 'FLQuant'
getPlural(object)

# S4 method for class 'FLCohort'
getPlural(object)

# S4 method for class 'FLS'
getPlural(object)

# S4 method for class 'FLI'
getPlural(object)

# S4 method for class 'FLBiol'
getPlural(object)

# S4 method for class 'FLSR'
getPlural(object)

# S4 method for class 'FLModelSim'
getPlural(object)
```

## Arguments

- object:

  An object of any class, whose plural class name is required.

- ...:

  Further arguments passed to methods.

## Value

A character string with the name of the plural class, or `"list"` for
classes without one.

## See also

[FLQuants](FLQuants.md), [FLStocks](FLStocks.md)

## Author

The FLR Team

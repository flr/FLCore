# Divide an object into a list of its parts

Splits an `FLComp`, `FLPar` or `FLQuant` object into a list of objects,
one per name, along the iterations (`FLComp`), a parameter dimension
(`FLPar`) or the iteration dimension (`FLQuant`).

## Usage

``` r
divide(object, ...)

# S4 method for class 'FLQuant'
divide(object, dim = 6, names = dimnames(object)[[dim]])

# S4 method for class 'FLPar'
divide(object, dim = 1, names = setNames(nm = dimnames(object)[[dim]]))

# S4 method for class 'FLComp'
divide(object, names = dimnames(object)$iter)
```

## Arguments

- object:

  An `FLComp`, `FLPar` or `FLQuant` object to divide.

- ...:

  Further arguments passed to methods; not used by the methods.

- dim:

  Dimension along which to divide, by name or index. Defaults to 1 for
  `FLPar` and to 6 (the iterations) for `FLQuant`. Not used by `FLComp`.

- names:

  Names of the parts returned. Defaults to the iterations for `FLComp`,
  and to the dimnames along `dim` for `FLPar` and `FLQuant`.

## Value

A list of objects of the plural class (`FLPars`, `FLQuants`) or of the
same class as `object`.

## Author

The FLR Team

## Examples

``` r
divide(FLPar(FMSY=0.21, BMSY=120012), names=c(F="FMSY", B="BMSY"))
#> An object of class "FLPars"
#> [[1]]
#> An object of class "FLPar"
#> params
#> FMSY 
#> 0.21 
#> units:  NA 
#> 
#> [[2]]
#> An object of class "FLPar"
#> params
#>   BMSY 
#> 120012 
#> units:  NA 
#> 
#> Slot "names":
#> [1] "F" "B"
#> 
#> Slot "desc":
#> character(0)
#> 
#> Slot "lock":
#> [1] FALSE
#> 
```

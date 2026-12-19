# Expand an FLR object along its dimensions

Expands an object along one or more of its dimensions, by giving the new
dimension names as named arguments, for example `season=1:4`.

## Usage

``` r
expand(x, ...)

# S4 method for class 'FLArray'
expand(x, ..., fill = TRUE)

# S4 method for class 'FLPar'
expand(x, ...)

# S4 method for class 'FLComp'
expand(x, ...)

# S4 method for class 'FLStock'
expand(x, ...)

# S4 method for class 'FLIndex'
expand(x, ...)
```

## Arguments

- x:

  An object of an FLR class, such as `FLArray`, `FLComp`, `FLIndex`,
  `FLPar` or `FLStock`.

- ...:

  Named arguments giving the new dimension names to expand along, each
  named after a dimension of `x`.

- fill:

  Logical, for `FLArray` objects; if `TRUE` (default), the existing
  values are kept in the expanded object; if `FALSE`, the new elements
  are left empty.

## Value

An object of the same class as `x`, with the expanded dimensions.

## Author

The FLR Team

## Examples

``` r
data(ple4)
expand(ple4, season=1:4)
#> An object of class "FLStock"
#> 
#> Name: PLE 
#> Description: Plaice in IV. ICES WGNSSK 2018. FLAAP 
#> Quant: age 
#> Dims:  age   year    unit    season  area    iter
#>  10  61  1   4   1   1   
#> 
#> Range:  min  max pgroup  minyear maxyear minfbar maxfbar 
#>  1   10  10  1957    2017    2   6   
#> 
#> Metrics: 
#>   rec: 367450 - 4303680  (1000) 
#>   ssb: 203391 - 913290  (t) 
#>   catch: 78360 - 315245  (t) 
#>   fbar: 0.20 - 0.72  (f) 
```

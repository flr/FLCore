# Class FLStockR

An `FLStock` extended with reference points and a stock-recruitment
relationship, allowing the computation of biological reference points
and stock depletion directly from the stock object.

## Usage

``` r
FLStockR(object, ...)

# S4 method for class 'FLStock'
FLStockR(object, ...)

# S4 method for class 'ANY'
FLStockR(object, ...)

# S4 method for class 'missing'
FLStockR(object, ...)

# S4 method for class 'FLStockR'
refpts(object)

# S4 method for class 'FLStockR,FLPar'
refpts(object) <- value

# S4 method for class 'FLStockR'
sr(object, slot = "missing")

# S4 method for class 'FLStockR,predictModel'
sr(object) <- value

# S4 method for class 'FLStockR,FLPar'
sr(object) <- value

# S4 method for class 'FLStockR,formula'
sr(object) <- value

# S4 method for class 'FLStockR,FLQuants'
sr(object) <- value
```

## Arguments

- object:

  An object of class `FLStockR`, or an object from which it is built.

- ...:

  Further arguments passed to methods.

- value:

  Replacement value: an `FLPar` of reference points for `refpts<-`, or
  for `sr<-` a `predictModel`, an `FLPar` of parameters, a model
  `formula`, or `FLQuants` of values.

- slot:

  For `sr()`, name of a slot of the stock-recruitment `predictModel` to
  return; if missing, the whole `predictModel` is returned.

## Slots

- catch:

  Inherited from `FLStock`.

- catch.n:

  Inherited from `FLStock`.

- catch.wt:

  Inherited from `FLStock`.

- desc:

  Inherited from `FLStock`.

- discards:

  Inherited from `FLStock`.

- discards.n:

  Inherited from `FLStock`.

- discards.wt:

  Inherited from `FLStock`.

- harvest:

  Inherited from `FLStock`.

- harvest.spwn:

  Inherited from `FLStock`.

- landings:

  Inherited from `FLStock`.

- landings.n:

  Inherited from `FLStock`.

- landings.wt:

  Inherited from `FLStock`.

- m:

  Inherited from `FLStock`.

- m.spwn:

  Inherited from `FLStock`.

- mat:

  Inherited from `FLStock`.

- name:

  Inherited from `FLStock`.

- range:

  Inherited from `FLStock`.

- stock:

  Inherited from `FLStock`.

- stock.n:

  Inherited from `FLStock`.

- stock.wt:

  Inherited from `FLStock`.

- refpts:

  Biological reference points. `FLPar`.

- sr:

  Stock-recruitment relationship. `predictModel`.

## See also

[`FLStock`](FLStock.md), [`FLPar`](FLPar.md),
[`predictModel`](predictModel.md)

## Examples

``` r
data(ple4)
object <- FLStockR(ple4, refpts=FLPar(BMSY=150000, SB0=1.74e6),
  sr=predictModel(model=rec~a*ssb/(b+ssb), params=FLPar(a=1155334, b=56040)))
data(ple4)
stk <- FLStockR(ple4, refpts=FLPar(FMSY=0.275, SBMSY=7.33e05),
  sr=predictModel(model=rec~a*ssb/(b+ssb), params=FLPar(a=1155334, b=56040)))
refpts(stk)
#> An object of class "FLPar"
#> params
#>     FMSY    SBMSY 
#> 2.75e-01 7.33e+05 
#> units:  NA 
# Objects can be constructed from individual slots
stkc <- FLStockR(catch.n(ple4), refpts=FLPar(FMSY=0.275, SBMSY=7.33e05))
FLStockR(catch.n=catch.n(ple4), refpts=FLPar(FMSY=0.21))
#> An object of class "FLStockR"
#> 
#> Name:  
#> Description:  
#> Quant: age 
#> Dims:  age   year    unit    season  area    iter
#>  10  61  1   1   1   1   
#> 
#> Range:  min  max pgroup  minyear maxyear minfbar maxfbar 
#>  1   10  10  1957    2017    1   10  
#> 
#> Metrics: 
#>   rec: NA - NA  (NA) 
#> Warning: 'harvest' slot has no units, must be 'f' or 'hr'
#>   ssb: NA - NA  (NA) 
#>   catch: NA - NA  (NA) 
#>   fbar: NA - NA  (NA) 
```

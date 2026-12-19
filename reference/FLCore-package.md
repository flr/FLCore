# FLCore: core classes and methods of the FLR framework

FLCore provides the data structures and basic methods on which the rest
of FLR (Fisheries Librsary in R) system is built. Fisheries data, model
results and parameters, and other outputs are stored in a number of
classes that share the same general dimensional structure.

Classes and methods are defined with the S4 object system, so help for a
class is found with [`class?FLQuant`](FLQuant.md) or
[`?FLQuant`](FLQuant.md), and help for a method with
[`?"ssb,FLStock-method"`](biomass_metrics.md) or via the page of its
generic.

## Design in three layers

Most classes in the package belong to one of three layers.

1.  **Arrays.** [FLQuant](FLQuant.md) and its relatives store numeric
    data in a six-dimensional array with named dimensions (see *Shared
    conventions* below). [FLPar](FLPar.md) stores parameters in a
    similar labelled array.

2.  **Composites.** Classes inheriting from [FLComp](FLComp.md), such as
    [FLStock](FLStock.md), [FLBiol](FLBiol.md), [FLIndex](FLIndex.md) or
    [FLModel](FLModel.md), are collections of [FLQuant](FLQuant.md) (or
    [FLPar](FLPar.md)) slots together with a `name`, a `desc`ription and
    a `range` with certain dimensional information, such, as plusgroup
    age.

3.  **Containers.** Classes inheriting from [FLlst](FLlst.md), such as
    [FLQuants](FLQuants.md), [FLStocks](FLStocks.md) or
    [FLPars](FLPars.md), are named lists of objects of a single class,
    with methods to apply functions over their elements.

## Class hierarchy

Indentation shows inheritance (`is-a`). Classes marked `VIRTUAL` cannot
be instantiated; they exist to share slots and methods.

    array
     |-- FLArray
     |    |-- FLQuant
     |    |    |-- FLQuantPoint
     |    |    |-- FLQuantDistr
     |    |    `-- FLQuantJK
     |    `-- FLCohort
     `-- FLPar
          `-- FLParJK

    FLComp (VIRTUAL)
     |-- FLS (VIRTUAL)
     |    |-- FLStock
     |    |    `-- FLStockR
     |    `-- FLStockLen
     |-- FLI (VIRTUAL)
     |    |-- FLIndex
     |    `-- FLIndexBiomass
     |-- FLBiol
     |-- FLBiolcpp
     `-- FLModel
          `-- FLSR

    FLModelSim              (stand-alone; does not extend FLComp)

    list
     `-- FLlst
          |-- FLQuants
          |    `-- predictModel
          |-- FLCohorts
          |-- FLPars
          |-- FLModelSims
          `-- FLComps
               |-- FLStocks
               |-- FLIndices
               |-- FLBiols
               `-- FLSRs

### Arrays

|  |  |  |
|----|----|----|
| Class | Extends | Purpose |
| [FLArray](FLArray.md) | `array` | Base class: an array with at least six dimensions. |
| [FLQuant](FLQuant.md) | [FLArray](FLArray.md) | Quantity by quant (age, length, ...), year, unit, season, area and iter. The workhorse class. |
| [FLQuantPoint](FLQuantPoint.md) | [FLQuant](FLQuant.md) | Summary of iterations (median, mean, variance, quantiles) stored as an [FLQuant](FLQuant.md). |
| [FLQuantDistr](FLQuantDistr.md) | [FLQuant](FLQuant.md) | An [FLQuant](FLQuant.md) of means with a matching `var` slot and a named distribution. |
| [FLQuantJK](FLQuantJK.md) | [FLQuant](FLQuant.md) | Jackknife replicates with the original object in `orig`. |
| [FLCohort](FLCohort.md) | [FLArray](FLArray.md) | Same data as an [FLQuant](FLQuant.md) but indexed by cohort instead of year. |
| [FLPar](FLPar.md) | `array` | Parameters, with `params` as the first dimension and `iter` as the last. |
| [FLParJK](FLParJK.md) | [FLPar](FLPar.md) | Jackknife replicates of parameters, with `orig`. |

### Composites

|  |  |  |
|----|----|----|
| Class | Extends | Adds / purpose |
| [FLComp](FLComp.md) | VIRTUAL | `name`, `desc`, `range`. Root of all composite classes. |
| [FLS](FLS.md) | [FLComp](FLComp.md) | VIRTUAL. Catch, landings, discards and stock (each as total, `.n` and `.wt`), plus `m`, `mat`, `harvest`, `harvest.spwn` and `m.spwn`. |
| [FLStock](FLStock.md) | [FLS](FLS.md) | Age-structured fish stock. |
| [FLStockR](FLStockR.md) | [FLStock](FLStock.md) | An [FLStock](FLStock.md) with reference points (`refpts`) and a stock-recruit relationship (`sr`). |
| [FLStockLen](FLStockLen.md) | [FLS](FLS.md) | Length-structured fish stock, with `halfwidth`. |
| [FLI](FLI.md) | [FLComp](FLComp.md) | VIRTUAL. Abundance index slots: `index`, `index.var`, `catch.n`, `catch.wt`, `effort`, `sel.pattern`, `index.q`, `distribution`. |
| [FLIndex](FLIndex.md) | [FLI](FLI.md) | Index of abundance by age (adds `type`). |
| [FLIndexBiomass](FLIndexBiomass.md) | [FLI](FLI.md) | Biomass index. |
| [FLBiol](FLBiol.md) | [FLComp](FLComp.md) | Biological population: `n`, `m`, `wt`, `mat`, `fec`, `rec`, `spwn`. |
| [FLBiolcpp](FLBiol.md) | [FLComp](FLComp.md) | Variant of [FLBiol](FLBiol.md) documented on the same page. |
| [FLModel](FLModel.md) | [FLComp](FLComp.md) | Statistical model: `model` formula, `logl`, `params`, `initial`, `residuals`, `fitted`, `vcov` and more. |
| [FLSR](FLSR.md) | [FLModel](FLModel.md) | Stock-recruit model, adds `rec`, `ssb` and `covar`. See [SRModels](SRModels.md). |
| [FLModelSim](FLModelSim.md) | none | A model formula with `params`, `vcov` and `distr`, for simulating from. |

### Containers

|  |  |  |
|----|----|----|
| Class | Extends | Holds |
| [FLlst](FLlst.md) | `list` | Base class: adds `names`, `desc` and a `lock` flag. |
| [FLQuants](FLQuants.md) | [FLlst](FLlst.md) | [FLQuant](FLQuant.md) objects. |
| [predictModel](predictModel.md) | [FLQuants](FLQuants.md) | [FLQuants](FLQuants.md) plus `params` and `model`, evaluated to predict. |
| [FLCohorts](FLCohorts.md) | [FLlst](FLlst.md) | [FLCohort](FLCohort.md) objects. |
| [FLPars](FLPars.md) | [FLlst](FLlst.md) | [FLPar](FLPar.md) objects. |
| [FLModelSims](FLModelSims.md) | [FLlst](FLlst.md) | [FLModelSim](FLModelSim.md) objects. |
| [FLComps](FLComps.md) | [FLlst](FLlst.md) | Base for lists of composites. |
| [FLStocks](FLStocks.md) | [FLComps](FLComps.md) | [FLStock](FLStock.md) objects. |
| [FLIndices](FLIndices.md) | [FLComps](FLComps.md) | [FLIndex](FLIndex.md) objects. |
| [FLBiols](FLBiols.md) | [FLComps](FLComps.md) | [FLBiol](FLBiol.md) objects. |
| [FLSRs](FLSRs.md) | [FLComps](FLComps.md) | [FLSR](FLSR.md) objects. |

## Shared conventions

**Six dimensions.** Every [FLQuant](FLQuant.md) has dimensions named, in
order, *quant* (age, length or `all`, the name can be changed with
[quant()](quant.md)), *year*, *unit*, *season*, *area* and *iter*. Unit,
season and area are used to carry sex, spawning season, stock area and
similar splits, and have a length of one when not needed. Use
[dims()](dims.md) for a summary of limits and lengths.

**Iterations.** The last dimension holds replicates, whether from
stochastic simulation, bootstrap or Bayesian posterior samples. An
object with one iteration can be expanded with
[propagate()](propagate.md), and single iterations extracted with
[iter()](iter.md). Methods work over all iterations at once.

**Units.** Each [FLQuant](FLQuant.md) and [FLPar](FLPar.md) carries a
`units` string. Arithmetic and summaries check it and update it where
possible. See [units()](units-FLCore.md), [uom()](uom.md) and
[uomTable()](uomTable.md).

**Slot access.** Slots of the composite classes are read and written
with function calls of the same name, such as `catch(stk)` and
`catch(stk) <- value`, instead of `@`. See [accessors](accessors.md).

**Constructors.** Every class has a constructor function with the class
name, such as [FLQuant()](FLQuant.md) or [FLStock()](FLStock.md). For
composites it takes an [FLQuant](FLQuant.md) as a template for
dimensions and fills all slots with consistent empty values.

**Arithmetic.** `+`, `-`, `*`, `/` and `^` work between
[FLQuant](FLQuant.md) objects and follow rules for mismatched dimensions
that are described in [Arith](Arith-methods.md), with extra operators
for dimension-expanding operations in [operators](operators.md).

## Where to find things

- **Creating and coercing objects**: the class pages above, and
  [coerce-methods](coerce-methods.md).

- **Extracting and subsetting**: [Extract](Extract.md), [iter](iter.md),
  [trim](trim.md), [dims](dims.md), [simplify](simplify.md).

- **Summaries over dimensions**: [dimSummaries](dimSummaries.md)
  ([`quantSums()`](dimSummaries.md), [`yearMeans()`](dimSummaries.md),
  [`iterMedians()`](dimSummaries.md) and others),
  [quantTotals](quantTotals.md), summary-methods,
  [upperlower](upperlower-methods.md).

- **Combining and reshaping**: [dbind-methods](dbind-methods.md),
  [join](join.md), [append-FLCore](append-methods.md),
  [split](https://rdrr.io/r/base/split.html), [propagate](propagate.md),
  [sweep](sweep-methods.md), [apply](apply-methods.md).

- **Stock quantities**: [`ssb()`](ssb.md), [`fbar()`](fbar.md),
  [compute](compute.md) ([`computeCatch()`](compute.md),
  [`computeStock()`](compute.md) and related),
  [biomass_metrics](biomass_metrics.md), [survivors](survivors.md),
  [sop](sop.md), [msy-methods](msy-methods.md), [metrics](metrics.md).

- **Projection helpers**: [fwdWindow](fwdWindow.md), [ffwd](ffwd.md).

- **Stock-recruit and growth models**: [FLSR](FLSR.md),
  [SRModels](SRModels.md), [vonbert](growth-models.md),
  [FLModel](FLModel.md), [AIC](https://rdrr.io/r/stats/AIC.html),
  [BIC](https://rdrr.io/r/stats/AIC.html).

- **Uncertainty and resampling**: [jackknife](jackknife.md),
  [rnoise](rnoise.md), [rwalk](rwalk.md), [ar1rlnorm](ar1rlnorm.md).

- **Observation and indicators**: [survey](survey.md), [cpue](cpue.md),
  [indicators.len](length-based-indicators.md),
  [mohnMatrix](mohnMatrix.md), [hyperstability](hyperstability.md).

- **Plots**: [plot](https://rdrr.io/r/graphics/plot.default.html),
  [lattice](lattice.md), [bubbles](bubbles.md).

- **Units**: [units-FLCore](units-FLCore.md), [uom](uom.md),
  [uomTable](uomTable.md), [standardUnits](standardUnits-methods.md).

- **Reading external formats**:
  [readVPAIntercatch](readVPAIntercatch.md) (other readers are not yet
  documented).

## Example data

Six datasets for North Sea plaice are included, `ple4`, `ple4sex`,
`ple4.biol`, `ple4.index`, `ple4.indices` and `nsher`, and are used in
most examples. See [datasets](datasets.md).

## Related packages

FLCore is the base of the FLR project (<https://flr-project.org>).
Packages for fishery operating models, stock assessment methods and
management strategy evaluation, among others, build on the classes
defined here.

## See also

Useful starting points are [FLQuant](FLQuant.md), [FLStock](FLStock.md),
[accessors](accessors.md), [dimSummaries](dimSummaries.md) and
[datasets](datasets.md). [FLCore
DeepWiki](https://deepwiki.com/flr/FLCore)

## Author

**Maintainer**: Iago Mosqueira <iago.mosqueira@wur.nl>
([ORCID](https://orcid.org/0000-0002-3252-0591))

Authors:

- Laurence T. Kell <laurie.kell@iccat.int>

- Philippe Grosjean

## Examples

``` r
data(ple4)

# Class and its place in the hierarchy
class(ple4)
#> [1] "FLStock"
#> attr(,"package")
#> [1] "FLCore"
extends("FLStock")
#> [1] "FLStock" "FLS"     "FLComp" 
is(ple4, "FLComp")
#> [1] TRUE

# The slots, accessed with functions
catch(ple4)
#> An object of class "FLQuant"
#> , , unit = unique, season = all, area = unique
#> 
#>      year
#> age   1957   1958   1959   1960   1961   1962   1963   1964   1965   1966  
#>   all  78360  88785 105186 117975 119541 126290 140815 147540 151408 162266
#>      year
#> age   1967   1968   1969   1970   1971   1972   1973   1974   1975   1976  
#>   all 154474 149820 146178 136619 141226 149390 151515 157994 165392 175881
#>      year
#> age   1977   1978   1979   1980   1981   1982   1983   1984   1985   1986  
#>   all 165843 178166 172652 184690 184494 192439 212632 228265 247071 279228
#>      year
#> age   1987   1988   1989   1990   1991   1992   1993   1994   1995   1996  
#>   all 308480 315245 292035 250604 218184 192691 179573 151248 132629 131719
#>      year
#> age   1997   1998   1999   2000   2001   2002   2003   2004   2005   2006  
#>   all 152195 171240 170662 145998 128107 143807 154029 140056 114551 111864
#>      year
#> age   2007   2008   2009   2010   2011   2012   2013   2014   2015   2016  
#>   all 104770 113397 115703 118824 119718 131872 141055 139750 137338 131216
#>      year
#> age   2017  
#>   all 124922
#> 
#> units:  t 
dims(ple4)
#> $quant
#> [1] "age"
#> 
#> $age
#> [1] 10
#> 
#> $min
#> [1] 1
#> 
#> $max
#> [1] 10
#> 
#> $year
#> [1] 61
#> 
#> $minyear
#> [1] 1957
#> 
#> $maxyear
#> [1] 2017
#> 
#> $plusgroup
#> [1] 10
#> 
#> $unit
#> [1] 1
#> 
#> $season
#> [1] 1
#> 
#> $area
#> [1] 1
#> 
#> $iter
#> [1] 1
#> 

# Same structure, so same methods across classes
ssb(ple4)
#> An object of class "FLQuant"
#> , , unit = unique, season = all, area = unique
#> 
#>      year
#> age   1957   1958   1959   1960   1961   1962   1963   1964   1965   1966  
#>   all 342223 355375 362119 380052 391386 482245 440658 430475 383583 404516
#>      year
#> age   1967   1968   1969   1970   1971   1972   1973   1974   1975   1976  
#>   all 473938 458977 402865 370472 361610 366129 302365 298094 301757 328726
#>      year
#> age   1977   1978   1979   1980   1981   1982   1983   1984   1985   1986  
#>   all 329116 327544 302271 319090 290780 284211 339238 367251 394666 407972
#>      year
#> age   1987   1988   1989   1990   1991   1992   1993   1994   1995   1996  
#>   all 470952 424696 448230 396458 356947 311431 279962 233481 222203 203391
#>      year
#> age   1997   1998   1999   2000   2001   2002   2003   2004   2005   2006  
#>   all 204948 237863 219149 230902 234211 221902 248312 233478 253737 284447
#>      year
#> age   2007   2008   2009   2010   2011   2012   2013   2014   2015   2016  
#>   all 293330 371837 453026 554245 575459 617539 709948 823276 774157 836453
#>      year
#> age   2017  
#>   all 913290
#> 
#> units:  t 
fbar(ple4)
#> An object of class "FLQuant"
#> , , unit = unique, season = all, area = unique
#> 
#>      year
#> age   1957  1958  1959  1960  1961  1962  1963  1964  1965  1966  1967  1968 
#>   all 0.242 0.279 0.311 0.324 0.325 0.336 0.367 0.394 0.388 0.362 0.348 0.354
#>      year
#> age   1969  1970  1971  1972  1973  1974  1975  1976  1977  1978  1979  1980 
#>   all 0.364 0.363 0.367 0.399 0.452 0.480 0.461 0.437 0.449 0.488 0.526 0.542
#>      year
#> age   1981  1982  1983  1984  1985  1986  1987  1988  1989  1990  1991  1992 
#>   all 0.541 0.526 0.515 0.523 0.551 0.586 0.616 0.630 0.622 0.606 0.600 0.607
#>      year
#> age   1993  1994  1995  1996  1997  1998  1999  2000  2001  2002  2003  2004 
#>   all 0.610 0.598 0.598 0.642 0.712 0.724 0.650 0.582 0.572 0.594 0.571 0.477
#>      year
#> age   2005  2006  2007  2008  2009  2010  2011  2012  2013  2014  2015  2016 
#>   all 0.387 0.333 0.296 0.255 0.216 0.196 0.198 0.207 0.210 0.205 0.201 0.199
#>      year
#> age   2017 
#>   all 0.199
#> 
#> units:  f 

# An FLQuant is a six-dimensional array
dim(catch.n(ple4))
#> [1] 10 61  1  1  1  1
names(dimnames(catch.n(ple4)))
#> [1] "age"    "year"   "unit"   "season" "area"   "iter"  

# Parents and children of a class, from the class definitions
extends("FLSR")
#> [1] "FLSR"    "FLModel" "FLComp" 
names(getClass("FLlst")@subclasses)
#>  [1] "FLQuants"     "FLCohorts"    "FLComps"      "FLPars"       "FLModelSims" 
#>  [6] "FLStocks"     "FLIndices"    "predictModel" "FLBiols"      "FLSRs"       
```

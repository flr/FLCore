# FLCore.R - Package-level help page
# FLCore/R/FLCore.R

# Copyright 2003-2026 FLR Team. Distributed under the GPL 2 or later.
# Maintainer: Iago Mosqueira, WMR.
#
# Distributed under the terms of the EUPL-1.2

#' FLCore: core classes and methods of the FLR framework
#'
#' @description
#' FLCore provides the data structures and basic methods on which the rest of
#' FLR (Fisheries Librsary in R) system is built. Fisheries data, model results
#' and parameters, and other outputs are stored in a number of classes that share
#' the same general dimensional structure.
#'
#' Classes and methods are defined with the S4 object system, so help for a
#' class is found with `class?FLQuant` or `?FLQuant`, and help for a method
#' with `?"ssb,FLStock-method"` or via the page of its generic.
#'
#' @section Design in three layers:
#'
#' Most classes in the package belong to one of three layers.
#'
#' 1. **Arrays.** [FLQuant] and its relatives store numeric data in a
#'    six-dimensional array with named dimensions (see *Shared conventions*
#'    below). [FLPar] stores parameters in a similar labelled array.
#' 2. **Composites.** Classes inheriting from [FLComp], such as [FLStock],
#'    [FLBiol], [FLIndex] or [FLModel], are collections of [FLQuant] (or
#'    [FLPar]) slots together with a `name`, a `desc`ription and a `range`
#'    with certain dimensional information, such, as plusgroup age.
#' 3. **Containers.** Classes inheriting from [FLlst], such as [FLQuants],
#'    [FLStocks] or [FLPars], are named lists of objects of a single class,
#'    with methods to apply functions over their elements.
#'
#' @section Class hierarchy:
#'
#' Indentation shows inheritance (`is-a`). Classes marked `VIRTUAL` cannot be
#' instantiated; they exist to share slots and methods.
#'
#' ```
#' array
#'  |-- FLArray
#'  |    |-- FLQuant
#'  |    |    |-- FLQuantPoint
#'  |    |    |-- FLQuantDistr
#'  |    |    `-- FLQuantJK
#'  |    `-- FLCohort
#'  `-- FLPar
#'       `-- FLParJK
#'
#' FLComp (VIRTUAL)
#'  |-- FLS (VIRTUAL)
#'  |    |-- FLStock
#'  |    |    `-- FLStockR
#'  |    `-- FLStockLen
#'  |-- FLI (VIRTUAL)
#'  |    |-- FLIndex
#'  |    `-- FLIndexBiomass
#'  |-- FLBiol
#'  |-- FLBiolcpp
#'  `-- FLModel
#'       `-- FLSR
#'
#' FLModelSim              (stand-alone; does not extend FLComp)
#'
#' list
#'  `-- FLlst
#'       |-- FLQuants
#'       |    `-- predictModel
#'       |-- FLCohorts
#'       |-- FLPars
#'       |-- FLModelSims
#'       `-- FLComps
#'            |-- FLStocks
#'            |-- FLIndices
#'            |-- FLBiols
#'            `-- FLSRs
#' ```
#'
#' ## Arrays
#'
#' | Class | Extends | Purpose |
#' |:------|:--------|:--------|
#' | [FLArray] | `array` | Base class: an array with at least six dimensions. |
#' | [FLQuant] | [FLArray] | Quantity by quant (age, length, ...), year, unit, season, area and iter. The workhorse class. |
#' | [FLQuantPoint] | [FLQuant] | Summary of iterations (median, mean, variance, quantiles) stored as an [FLQuant]. |
#' | [FLQuantDistr] | [FLQuant] | An [FLQuant] of means with a matching `var` slot and a named distribution. |
#' | [FLQuantJK] | [FLQuant] | Jackknife replicates with the original object in `orig`. |
#' | [FLCohort] | [FLArray] | Same data as an [FLQuant] but indexed by cohort instead of year. |
#' | [FLPar] | `array` | Parameters, with `params` as the first dimension and `iter` as the last. |
#' | [FLParJK] | [FLPar] | Jackknife replicates of parameters, with `orig`. |
#'
#' ## Composites
#'
#' | Class | Extends | Adds / purpose |
#' |:------|:--------|:---------------|
#' | [FLComp] | VIRTUAL | `name`, `desc`, `range`. Root of all composite classes. |
#' | [FLS] | [FLComp] | VIRTUAL. Catch, landings, discards and stock (each as total, `.n` and `.wt`), plus `m`, `mat`, `harvest`, `harvest.spwn` and `m.spwn`. |
#' | [FLStock] | [FLS] | Age-structured fish stock. |
#' | [FLStockR] | [FLStock] | An [FLStock] with reference points (`refpts`) and a stock-recruit relationship (`sr`). |
#' | [FLStockLen] | [FLS] | Length-structured fish stock, with `halfwidth`. |
#' | [FLI] | [FLComp] | VIRTUAL. Abundance index slots: `index`, `index.var`, `catch.n`, `catch.wt`, `effort`, `sel.pattern`, `index.q`, `distribution`. |
#' | [FLIndex] | [FLI] | Index of abundance by age (adds `type`). |
#' | [FLIndexBiomass] | [FLI] | Biomass index. |
#' | [FLBiol] | [FLComp] | Biological population: `n`, `m`, `wt`, `mat`, `fec`, `rec`, `spwn`. |
#' | [FLBiolcpp] | [FLComp] | Variant of [FLBiol] for C++ code. |
#' | [FLModel] | [FLComp] | Statistical model: `model` formula, `logl`, `params`, `initial`, `residuals`, `fitted`, `vcov` and more. |
#' | [FLSR] | [FLModel] | Stock-recruit model, adds `rec`, `ssb` and `covar`. See [SRModels]. |
#' | [FLModelSim] | none | A model formula with `params`, `vcov` and `distr`, for simulating from. |
#'
#' ## Containers
#'
#' | Class | Extends | Holds |
#' |:------|:--------|:------|
#' | [FLlst] | `list` | Base class: adds `names`, `desc` and a `lock` flag. |
#' | [FLQuants] | [FLlst] | [FLQuant] objects. |
#' | [predictModel] | [FLQuants] | [FLQuants] plus `params` and `model`, evaluated to predict. |
#' | [FLCohorts] | [FLlst] | [FLCohort] objects. |
#' | [FLPars] | [FLlst] | [FLPar] objects. |
#' | [FLModelSims] | [FLlst] | [FLModelSim] objects. |
#' | [FLComps] | [FLlst] | Base for lists of composites. |
#' | [FLStocks] | [FLComps] | [FLStock] objects. |
#' | [FLIndices] | [FLComps] | [FLIndex] objects. |
#' | [FLBiols] | [FLComps] | [FLBiol] objects. |
#' | [FLSRs] | [FLComps] | [FLSR] objects. |
#'
#' @section Shared conventions:
#'
#' **Six dimensions.** Every [FLQuant] has dimensions named, in order, *quant*
#' (age, length or `all`, the name can be changed with [quant()][quant]),
#' *year*, *unit*, *season*, *area* and *iter*. Unit, season and area are used
#' to carry sex, spawning season, stock area and similar splits, and have a
#' length of one when not needed. Use [dims()][dims] for a summary of limits
#' and lengths.
#'
#' **Iterations.** The last dimension holds replicates, whether from
#' stochastic simulation, bootstrap or Bayesian posterior samples. An object
#' with one iteration can be expanded with [propagate()][propagate], and single
#' iterations extracted with [iter()][iter]. Methods work over all iterations at
#' once.
#'
#' **Units.** Each [FLQuant] and [FLPar] carries a `units` string. Arithmetic
#' and summaries check it and update it where possible. See [units()][units-FLCore],
#' [uom()][uom] and [uomTable()][uomTable].
#'
#' **Slot access.** Slots of the composite classes are read and written with
#' function calls of the same name, such as `catch(stk)` and
#' `catch(stk) <- value`, instead of `@`. See [accessors].
#'
#' **Constructors.** Every class has a constructor function with the class
#' name, such as [FLQuant()][FLQuant] or [FLStock()][FLStock]. For composites it
#' takes an [FLQuant] as a template for dimensions and fills all slots with
#' consistent empty values.
#'
#' **Arithmetic.** `+`, `-`, `*`, `/` and `^` work between [FLQuant] objects and
#' follow rules for mismatched dimensions that are described in \link[=Arith,FLArray,FLArray-method]{Arith},
#' with extra operators for dimension-expanding operations in [operators].
#'
#' @section Where to find things:
#'
#' * **Creating and coercing objects**: the class pages above, and
#'   [coerce-methods].
#' * **Extracting and subsetting**: [Extract], [iter], [trim], [dims],
#'   [simplify].
#' * **Summaries over dimensions**: [dimSummaries] (`quantSums()`,
#'   `yearMeans()`, `iterMedians()` and others), [quantTotals], [summary-methods],
#'   [upperlower].
#' * **Combining and reshaping**: [dbind-methods], [join], [append-FLCore],
#'   [split], [propagate], \link[=sweep,FLArray-method]{sweep}, \link[=apply,FLArray,numeric,function-method]{apply}.
#' * **Stock quantities**: [ssb()], [fbar()], [compute] (`computeCatch()`,
#'   `computeStock()` and related), [biomass_metrics], [survivors], [sop],
#'   [msy-methods], [metrics].
#' * **Projection helpers**: [fwdWindow], [ffwd].
#' * **Stock-recruit and growth models**: [FLSR], [SRModels], [vonbert],
#'   [FLModel], [AIC], [BIC].
#' * **Uncertainty and resampling**: [jackknife], [rnoise], [rwalk],
#'   [ar1rlnorm].
#' * **Observation and indicators**: [survey], [cpue], [indicators.len],
#'   [mohnMatrix], [hyperstability].
#' * **Plots**: [plot], [lattice], [bubbles].
#' * **Units**: [units-FLCore], [uom], [uomTable], [standardUnits].
#' * **Reading external formats**: [readVPAIntercatch] (other readers are not
#'   yet documented).
#'
#' @section Example data:
#' Six datasets for North Sea plaice are included, `ple4`, `ple4sex`,
#' `ple4.biol`, `ple4.index`, `ple4.indices` and `nsher`, and are used in most
#' examples. See [datasets].
#'
#' @section Related packages:
#' FLCore is the base of the FLR project (<https://flrproject.org>). Packages
#' for fishery operating models, stock assessment methods and management
#' strategy evaluation, among others, build on the classes defined here.
#'
#' @seealso
#' Useful starting points are [FLQuant], [FLStock], [accessors], [dimSummaries]
#' and [datasets]. [FLCore DeepWiki](https://deepwiki.com/flr/FLCore). [FLCore tutorials](https://flrproject.org/#tutorials).
#'
#' @examples
#' data(ple4)
#'
#' # Class and its place in the hierarchy
#' class(ple4)
#' extends("FLStock")
#' is(ple4, "FLComp")
#'
#' # The slots, accessed with functions
#' catch(ple4)
#' dims(ple4)
#'
#' # Same structure, so same methods across classes
#' ssb(ple4)
#' fbar(ple4)
#'
#' # An FLQuant is a six-dimensional array
#' dim(catch.n(ple4))
#' names(dimnames(catch.n(ple4)))
#'
#' # Parents and children of a class, from the class definitions
#' extends("FLSR")
#' names(getClass("FLlst")@subclasses)
#'
#' @name FLCore-package
#' @aliases FLCore
"_PACKAGE"

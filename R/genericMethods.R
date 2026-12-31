# genericMethods - S4 generics
# FLCore/R/genericMethods

# Copyright 2003-2016 FLR Team. Distributed under the GPL 2 or later
# Maintainer: Iago Mosqueira, EC JRC

globalVariables(c("qname"))

# -- OVERLOADED methods/functions {{{

setGeneric("AIC", useAsDefault = stats::AIC)
setGeneric("append", useAsDefault = append)
setGeneric("apply", useAsDefault = apply)

# as.data.frame {{{

#' Convert FLR objects to data frames
#'
#' Converts FLR objects, such as `FLQuant`, `FLQuants`, `FLPar` or `FLComp`, to
#' a `data.frame`, one row per value. Optional columns can be added for the
#' cohort, time step, date and units.
#'
#' @name as.data.frame-methods
#' @rdname as.data.frame-methods
#' @usage NULL
#' @param x An FLR object, such as `FLArray`, `FLPar`, `FLQuant`, `FLQuants`,
#'   `FLQuantPoint`, `FLComp`, `FLCohorts` or `FLComps`.
#' @param row.names Row names of the data frame, as a character vector or `NULL`
#'   (default). For `FLPar`, defaults to `"col"`.
#' @param optional Logical; not used, included for compatibility with
#'   [as.data.frame()].
#' @param drop Logical; if `TRUE`, dimensions with a single value are dropped
#'   from the output. Defaults to `FALSE`.
#' @param cohort Logical; if `TRUE`, a `cohort` column (year minus age) is added.
#'   Defaults to `FALSE`.
#' @param timestep Logical; if `TRUE`, a `timestep` column is added. Defaults to
#'   `FALSE`.
#' @param date Logical; if `TRUE`, a `date` column is added. Defaults to `FALSE`.
#' @param units Logical; if `TRUE`, a `units` column is added. Defaults to
#'   `FALSE`.
#' @param qname Name of the column identifying each element of an `FLQuants`
#'   object; defaults to `"qname"`.
#' @param ... Further arguments passed to methods.
#' @author The FLR Team
#' @seealso [base::as.data.frame()]
#' @keywords methods
#' @md
setGeneric("as.data.frame", useAsDefault = as.data.frame)
# }}}

setGeneric("barchart", useAsDefault = lattice::barchart)
setGeneric("bwplot", useAsDefault = lattice::bwplot)
setGeneric("coef", useAsDefault = coef)
setGeneric("cor", useAsDefault = cov)
setGeneric("cov", useAsDefault = cov)
setGeneric("densityplot", useAsDefault = densityplot)
setGeneric("drop", useAsDefault = drop)
setGeneric("dotplot", useAsDefault = dotplot)

# expand {{{

#' Expand an FLR object along its dimensions
#'
#' Expands an object along one or more of its dimensions, by giving the new
#' dimension names as named arguments, for example `season=1:4`.
#'
#' @name expand
#' @rdname expand
#' @param x An object of an FLR class, such as `FLArray`, `FLComp`, `FLIndex`,
# #'   `FLPar` or `FLStock`.
#' @param ... Named arguments giving the new dimension names to expand along,
#'   each named after a dimension of `x`.
#' @param fill Logical, for `FLArray` objects; if `TRUE` (default), the existing
#'   values are kept in the expanded object; if `FALSE`, the new elements are
#'   left empty.
#' @return An object of the same class as `x`, with the expanded dimensions.
#' @author The FLR Team
#' @keywords methods
#' @examples
#' data(ple4)
#' expand(ple4, season=1:4)
#' @md
setGeneric("expand", useAsDefault=Matrix::expand)
# }}}

setGeneric("head", useAsDefault = utils::head)
setGeneric("histogram", useAsDefault = histogram)
setGeneric("ifelse", useAsDefault = ifelse)
setGeneric("intersect", useAsDefault = intersect)
setGeneric("lapply", useAsDefault = lapply)
setGeneric("lm", useAsDefault = lm)
setGeneric("lowess", useAsDefault = lowess)
setGeneric("mean", useAsDefault = mean)
setGeneric("median", useAsDefault = median)
setGeneric("merge", useAsDefault = merge)

# model.frame {{{

#' Convert FLR objects to a model data.frame
#'
#' Methods that turn FLR objects into a `data.frame` in wide format, with one
#' column per variable or parameter, for use in modelling and plotting. For any
#' other class, [stats::model.frame()] is called.
#'
#' The first argument is called `formula` because the generic takes its
#' arguments from [stats::model.frame()]. For the FLR methods it is the object
#' to be converted, not a formula.
#'
#' @param formula An object of class `FLComp`, `FLlst` or `FLPar`.
#' @param ... Further arguments, used as described for each method.
#'
#' @return A `data.frame`.
#'
#' @name model.frame-methods
#' @rdname model.frame-methods
#' @aliases model.frame
#' @seealso [stats::model.frame()], [FLQuants()], [FLPar()]
#' @keywords methods
#' @md
setGeneric("model.frame", useAsDefault = model.frame)

# }}}

# mvrnorm {{{

#' Multivariate normal random deviates
#'
#' Generates samples from a multivariate normal distribution, as
#' [MASS::mvrnorm()], for numeric vectors and for the FLR classes `FLPar`,
#' `FLQuant` and `FLModelSim`, whose parameters are sampled from the covariance
#' matrix given or estimated from the mean.
#'
#' @name mvrnorm
#' @rdname mvrnorm
#' @param n Number of samples to generate, or for `FLModelSim` the object to
#'   sample from.
#' @param mu Mean vector, as a numeric vector, `FLPar`, `FLQuant` or `FLModelSim`.
#' @param Sigma Covariance matrix. For `FLQuant`, if missing, it is estimated
#'   from `mu`.
#' @param tol Argument of [MASS::mvrnorm()]; not used by the FLR methods.
#' @param empirical Argument of [MASS::mvrnorm()]; not used by the FLR methods.
#' @param EISPACK Argument of [MASS::mvrnorm()]; not used by the FLR methods.
#' @return The samples, as a numeric matrix or an object of the class of `mu`.
#' @author The FLR Team
#' @keywords distribution
#' @md
setGeneric("mvrnorm", useAsDefault = mvrnorm)
# }}}

setGeneric("names")
setGeneric("names<-")
setGeneric("nls", useAsDefault = nls)
setGeneric("plot")
setGeneric("predict", useAsDefault = predict)
setGeneric("print", useAsDefault = print)
setGeneric("profile", useAsDefault = profile)
setGeneric("quantile", useAsDefault = quantile)
setGeneric('residuals', useAsDefault = stats::residuals)

# rgamma {{{
setGeneric("rgamma", useAsDefault = rgamma)
#' Random log-normal deviates
#'
#' Generates log-normal random deviates, as [stats::rlnorm()], for numeric
#' parameters and for the FLR classes `FLQuant`, `FLPar` and `FLQuantPoint`. The
#' result has the dimensions and dimnames of the `FLQuant` or `FLPar` supplied.
#'
#' @name rlnorm-methods
#' @rdname rlnorm-methods
#' @usage NULL
#' @param n Number of samples to draw, or an `FLQuant` or `FLPar` whose
#'   dimensions and dimnames are used for the result.
#' @param meanlog Mean of the log-normal distribution, as a numeric value,
#'   `FLQuant` or `FLPar`. For `FLQuantPoint`, its mean is used. If missing, 0.
#' @param sdlog Standard deviation of the log-normal distribution, as a numeric
#'   value, `FLQuant` or `FLPar`. If missing, 1; for `FLQuantPoint`, the square
#'   root of its variance.
#' @return An object of the class of the `FLQuant`, `FLPar` or `FLQuantPoint`
#'   supplied, or a numeric vector.
#' @author The FLR Team
#' @seealso [rlnormar1()]
#' @keywords distribution
#' @md

setGeneric("rlnorm", useAsDefault=rlnorm)
#' Random normal deviates
#'
#' Generates normal random deviates, as [stats::rnorm()], for numeric parameters
#' and for the FLR classes `FLQuant`, `FLPar` and `FLQuantPoint`. The result has
#' the dimensions and dimnames of the `FLQuant` or `FLPar` supplied.
#'
#' @name rnorm-methods
#' @rdname rnorm-methods
#' @usage NULL
#' @param n Number of samples to draw, or an `FLQuant` or `FLPar` whose
#'   dimensions and dimnames are used for the result.
#' @param mean Mean of the normal distribution, as a numeric value, `FLQuant` or
#'   `FLPar`. For `FLQuantPoint`, its mean is used. If missing, 0.
#' @param sd Standard deviation of the normal distribution, as a numeric value,
#'   `FLQuant` or `FLPar`. If missing, 1; for `FLQuantPoint`, the square root of
#'   its variance.
#' @return An object of the class of the `FLQuant`, `FLPar` or `FLQuantPoint`
#'   supplied, or a numeric vector.
#' @author The FLR Team
#' @keywords distribution
#' @md
# }}}

setGeneric("rnorm", useAsDefault=rnorm)
#' Random deviates with mean lambda
#'
#' Generates random deviates for an `FLQuant` of values `lambda`, with the
#' dimensions and dimnames of `lambda`. The deviates are drawn with [stats::rnorm()]
#' using `lambda` as mean and a standard deviation of 1.
#'
#' @name rpois-methods
#' @rdname rpois-methods
#' @usage NULL
#' @param n Number of samples to draw, or an `FLQuant` whose dimensions and
#'   dimnames are used for the result.
#' @param lambda Mean of the deviates, as an `FLQuant` with a single iteration.
#' @return An `FLQuant` of random deviates.
#' @author The FLR Team
#' @keywords distribution
#' @md
setGeneric("rpois", useAsDefault=rpois)
setGeneric("scale", useAsDefault = scale)
setGeneric("sd", useAsDefault = sd)
setGeneric("split", useAsDefault = split)
setGeneric("splom", useAsDefault = splom)
setGeneric("stripplot", useAsDefault = stripplot)
setGeneric("subset", useAsDefault = subset)
setGeneric("summary", useAsDefault = summary)
setGeneric("sweep", useAsDefault = sweep)
setGeneric("tail", useAsDefault = utils::tail)
setGeneric("transform", useAsDefault = transform)
setGeneric("tsp", useAsDefault = tsp)
setGeneric("units", useAsDefault = units)
setGeneric("units<-", useAsDefault = `units<-`)
setGeneric("update", useAsDefault = update)
setGeneric("var", useAsDefault = var)
setGeneric("vcov", useAsDefault = vcov)
#' Extract or extend a time window of an FLR object
#'
#' Subsets an FLR object to a range of years (or cohorts, for `FLCohort`), or
#' extends it with missing values when the window goes beyond its range.
#'
#' @name window-methods
#' @rdname window-methods
#' @usage NULL
#' @param x An object of an FLR class, such as `FLArray`, `FLComp`, `FLPar` or
#'   `FLQuantJK`.
#' @param start First year, or first cohort for `FLCohort`, of the window.
#'   Defaults to the first year (or cohort) of `x`.
#' @param end Last year, or last cohort for `FLCohort`, of the window. Defaults
#'   to the last year (or cohort) of `x`.
#' @param extend Logical or numeric; if `TRUE` (default) the object is extended
#'   when the window goes beyond its range. If `FALSE`, an error is raised
#'   instead. If numeric, it is the number of years added after `end`.
#' @param frequency Step between years (or cohorts) in the window; defaults to 1.
#' @param ... Further arguments passed to methods.
#' @author The FLR Team
#' @seealso [stats::window()]
#' @keywords methods
#' @md
setGeneric("window", useAsDefault = window)
setGeneric("wireframe", useAsDefault = wireframe)
setGeneric("xyplot", useAsDefault = xyplot) # }}}

# -- CONSTRUCTORS, documented with each class {{{

# FLBiol
#' @rdname FLBiol
#' @aliases FLBiol FLBiol-methods
setGeneric('FLBiol', function(object, ...) standardGeneric('FLBiol'))

# FLBiols
#' @rdname FLBiols
#' @aliases FLBiols FLBiols-methods
setGeneric("FLBiols", function(object, ...) standardGeneric("FLBiols"))

# FLCohort
#' @rdname FLCohort
#' @aliases FLCohort FLCohort-methods
setGeneric("FLCohort", function(object, ...) standardGeneric("FLCohort"))

# FLCohorts
#' @rdname FLCohorts
#' @aliases FLCohorts FLCohorts-methods
setGeneric("FLCohorts", function(object, ...) standardGeneric("FLCohorts"))

# FLIndex
#' @rdname FLIndex
#' @aliases FLIndex FLIndex-methods
#' @param object An object from which the FLIndex is built, or missing for an empty object.
#' @param ... Further arguments passed to methods.
setGeneric('FLIndex', function(object, ...) standardGeneric('FLIndex'))

# FLIndexBiomass
#' @rdname FLIndexBiomass
#' @aliases FLIndexBiomass FLIndexBiomass-methods
setGeneric('FLIndexBiomass', function(object, ...)
  standardGeneric('FLIndexBiomass'))

# FLIndices
#' @rdname FLIndices
#' @aliases FLIndices FLIndices-methods
setGeneric("FLIndices", function(object, ...) standardGeneric("FLIndices"))

# FLlst
#' @rdname FLlst
#' @aliases FLlst FLlst-methods
setGeneric("FLlst", function(object, ...) standardGeneric("FLlst"))

# FLModel
#' @rdname FLModel
#' @aliases FLModel FLModel-methods
#' @param model Model definition: a formula, a function, or the name of a model, or missing for an empty object.
#' @param ... Further arguments passed to methods.
setGeneric('FLModel', function(model, ...) standardGeneric('FLModel'))

# FLModelSim
#' @rdname FLModelSim
#' @aliases FLModelSim FLModelSim-methods 
#' @param object An object from which the FLModelSim is built, or missing for an empty object.
#' @param ... Further arguments passed to methods.
setGeneric("FLModelSim", function(object, ...)
	standardGeneric("FLModelSim"))

# FLPar
#' @rdname FLPar
#' @aliases FLPar FLPar-methods
#' @param object An object from which the FLPar is built, or missing for an empty object.
#' @param ... Further arguments passed to methods.
setGeneric("FLPar", function(object, ...) standardGeneric("FLPar"))

# FLPars
#' @rdname FLPars
#' @aliases FLPars FLPars-methods
setGeneric("FLPars", function(object, ...) standardGeneric("FLPars"))

# FLQuant
#' @rdname FLQuant
#' @aliases FLQuant FLQuant-methods
setGeneric("FLQuant", function(object, ...) standardGeneric("FLQuant"))

# FLQuant
#' @rdname FLQuants
#' @aliases FLQuants FLQuants-methods
setGeneric("FLQuants", function(object, ...) standardGeneric("FLQuants"))

# FLQuantDistr
#' @rdname FLQuantDistr
#' @aliases FLQuantDistr FLQuantDistr-methods
setGeneric("FLQuantDistr", function(object, var, ...)
	standardGeneric("FLQuantDistr"))

# FLQuantPoint
#' @rdname FLQuantPoint
#' @aliases FLQuantPoint FLQuantPoint-methods
setGeneric("FLQuantPoint", function(object, ...)
  standardGeneric("FLQuantPoint"))

# FLSR
#' @rdname FLSR
#' @aliases FLSR FLSR-methods
#' @param model Model definition passed to [FLModel()], or missing for an empty object.
#' @param ... Further arguments passed to methods.
setGeneric("FLSR", function(model, ...) standardGeneric("FLSR"))

# FLSRs
#' @rdname FLSRs
#' @aliases FLSRs FLSRs-methods
#' @param object An object from which the FLSRs is built, or missing for an empty object.
#' @param ... Further arguments passed to methods.
setGeneric("FLSRs", function(object, ...) standardGeneric("FLSRs"))

# FLStock
#' @rdname FLStock
#' @aliases FLStock FLStock-methods
setGeneric('FLStock', function(object, ...) standardGeneric('FLStock'))

# FLStockLen
#' @rdname FLStockLen
#' @aliases FLStockLen FLStockLen-methods
#' @param object An object from which the FLStockLen is built, or missing for an empty object.
#' @param ... Further arguments passed to methods.
setGeneric('FLStockLen', function(object, ...) standardGeneric('FLStockLen'))

# FLStocks
#' @rdname FLStocks
#' @aliases FLStocks FLStocks-methods
setGeneric("FLStocks", function(object, ...) standardGeneric("FLStocks"))
# }}}

# -- ACCESSORS {{{

#' accessor and replacement methods for FLCore classes
#'
#' All S4 classes defined in FLCore have methods for accessing and replacing any
#' of their slots. These methods are named as the slot, and will return the
#' content of the slot, for the accessor method, or modify it with the provided
#' value.
#'
#' Accessors and replacement methods, with some exception, are created at build
#' time by calls to the \code{createFLAccessors} function. An accessor method is
#' created for each slot, with simply calls \code{slot()} on the relevant slot
#' name. For slots of class \code{\link{FLQuant}}, or \code{FLArray}-based, two
#' methods are created: one if \code{value} is of class \code{FLQuant}, and
#' another for \code{value} being a numeric vector. The later would insert the
#' vector into the slot structure, using R's recycling rules.
#'
#' Users are encouraged to use the accessor methods, rather than the '@' operator
#' or the \code{slot()} method, to isolate code from the internal structure of
#' the class. If a slot was to be altered or deleted in the future, a method
#' would be provided to return the same value, computed from other slots.
#'
#' Some of these methods might already not access directly an slot, and instead
#' carry out a calculation to return the requested value, depending on the class
#' being called with. Please refer to the particular method implementation to
#' see if this is the case.
#'
#' Accessor methods for slots of class \code{\link{predictModel}} behave
#' differently depending on the \code{compute} argument. Please refer to the
#' relevant help page for further clarification.
#'
#' @param object The object from which a slot is to be extracted or replaced
#' @param value Object to be inserted into the relevant slot
#' @param ... Further arguments passed to methods.
#' @param catch Catch numbers, as an FLQuant, from which the harvest is computed.
#' @param metier Metier (fishery) identifier. Only methods that do not use it are defined.
#' @param x An object of class FLComp, or with a `range` slot.
#' @param i Name or names of the range elements to replace, e.g. `"min"`.
#'
#' @return The required slot, for an accessor method, or invisible modifies the
#'   object, for the replacement one.
#'
#' @name accessors
#' @rdname accessors
#'
#' @author The FLR Team
#' @seealso \code{\link{FLQuant}}, \code{\link{FLStock}}, \code{\link{FLIndex}},
#' \code{\link{FLBiol}}, \code{\link{predictModel}}
#' @keywords methods
#' @examples
#'
#' data(ple4)
#'
#' # To access the catch slot in an FLStock, use
#' catch(ple4)
#'
#' # while to modify it, do
#' catch(ple4) <- catch(ple4) * 2
#'
#' # A number can be used as input, to be recycled
#' m(ple4) <- 0.3
#' # same as a longer vector, by age
#' m(ple4) <- 0.4^(seq(1, 2, length=10))
#'
#' # To see the methods defined by createFLAccessors, run, for example
#' getMethod('catch', 'FLS')
#'
NULL

# name, name<-
#' @rdname accessors
#' @aliases name, name<- name, name<-<-
setGeneric('name', function(object, ...) standardGeneric('name'))
setGeneric('name<-', function(object, ..., value) standardGeneric('name<-'))

# desc
#' @rdname accessors
#' @aliases desc desc<-
setGeneric('desc', function(object, ...) standardGeneric('desc'))
setGeneric('desc<-', function(object, ..., value) standardGeneric('desc<-'))

# range<-
#' @rdname accessors
#' @aliases range<-
setGeneric("range<-", function(x, i, value) standardGeneric("range<-"))

# catch
#' @rdname accessors
#' @aliases catch catch<-
setGeneric('catch', function(object, ...) standardGeneric('catch'))
setGeneric('catch<-', function(object, ..., value) standardGeneric('catch<-'))

# catch.n
setGeneric('catch.n', function(object, ...) standardGeneric('catch.n'))
#' @rdname accessors
#' @aliases catch.n<-
setGeneric('catch.n<-', function(object, ..., value) standardGeneric('catch.n<-'))

# catch.wt
#' @rdname accessors
#' @aliases catch.wt catch.wt<-
setGeneric('catch.wt', function(object, ...) standardGeneric('catch.wt'))
setGeneric('catch.wt<-', function(object, ..., value) standardGeneric('catch.wt<-'))

# discards
#' @rdname accessors
#' @aliases discards discards<-
setGeneric('discards', function(object, ...) standardGeneric('discards'))
setGeneric('discards<-', function(object, ..., value) standardGeneric('discards<-'))

# discards.n
#' @rdname accessors
#' @aliases discards.n discards.n<-
setGeneric('discards.n', function(object, ...) standardGeneric('discards.n'))
setGeneric('discards.n<-', function(object, ..., value) standardGeneric('discards.n<-'))

# discards.wt
#' @rdname accessors
#' @aliases discards.wt discards.wt<-
setGeneric('discards.wt', function(object, ...) standardGeneric('discards.wt'))
setGeneric('discards.wt<-', function(object, ..., value) standardGeneric('discards.wt<-'))

# landings
#' @rdname accessors
#' @aliases landings landings<-
setGeneric('landings', function(object, ...) standardGeneric('landings'))
setGeneric('landings<-', function(object, ..., value) standardGeneric('landings<-'))

# landings.n
#' @rdname accessors
#' @aliases landings.n landings.n<-
setGeneric('landings.n', function(object, ...) standardGeneric('landings.n'))
setGeneric('landings.n<-', function(object, ..., value) standardGeneric('landings.n<-'))

# landings.wt
#' @rdname accessors
#' @aliases landings.wt landings.wt<-
setGeneric('landings.wt', function(object, ...) standardGeneric('landings.wt'))
setGeneric('landings.wt<-', function(object, ..., value) standardGeneric('landings.wt<-'))

# m
#' @rdname accessors
#' @aliases m m<-
setGeneric('m', function(object, ...) standardGeneric('m'))
setGeneric('m<-', function(object, ..., value) standardGeneric('m<-'))

# stock
#' @rdname accessors
#' @aliases stock stock<-
setGeneric('stock', function(object, ...) standardGeneric('stock'))
setGeneric('stock<-', function(object, ..., value) standardGeneric('stock<-'))

# stock.n
#' @rdname accessors
#' @aliases stock.n stock.n<-
setGeneric('stock.n', function(object, ...) standardGeneric('stock.n'))
setGeneric('stock.n<-', function(object, ..., value) standardGeneric('stock.n<-'))

# stock.wt
#' @rdname accessors
#' @aliases stock.wt stock.wt<-
setGeneric('stock.wt', function(object, ...) standardGeneric('stock.wt'))
setGeneric('stock.wt<-', function(object, ..., value) standardGeneric('stock.wt<-'))

# m.spwn
#' @rdname accessors
#' @aliases m.spwn m.spwn<-
setGeneric('m.spwn', function(object, ...) standardGeneric('m.spwn'))
setGeneric('m.spwn<-', function(object, ..., value) standardGeneric('m.spwn<-'))

# harvest
#' @rdname accessors
#' @aliases harvest harvest<-
setGeneric('harvest', function(object, catch, ...) standardGeneric('harvest'))
setGeneric('harvest<-', function(object, ..., value) standardGeneric('harvest<-'))

# harvest.spwn
#' @rdname accessors
#' @aliases harvest.spwn harvest.spwn<-
setGeneric('harvest.spwn', function(object, ...) standardGeneric('harvest.spwn'))
setGeneric('harvest.spwn<-', function(object, ..., value) standardGeneric('harvest.spwn<-'))

# mat
#' @rdname accessors
#' @aliases mat mat<-
setGeneric('mat', function(object, ...) standardGeneric('mat'))
setGeneric('mat<-', function(object, ..., value) standardGeneric('mat<-'))

# n
#' @rdname accessors
#' @aliases n n<-
setGeneric('n', function(object, ...) standardGeneric('n'))
setGeneric('n<-', function(object, ..., value) standardGeneric('n<-'))

# m
#' @rdname accessors
#' @aliases m m<-
setGeneric('m', function(object, ...) standardGeneric('m'))
setGeneric('m<-', function(object, ..., value) standardGeneric('m<-'))

# wt
#' @rdname accessors
#' @aliases wt wt<-
setGeneric('wt', function(object, ...) standardGeneric('wt'))
setGeneric('wt<-', function(object, ..., value) standardGeneric('wt<-'))

# fec
#' @rdname accessors
#' @aliases fec fec<-
setGeneric('fec', function(object, ...) standardGeneric('fec'))
setGeneric('fec<-', function(object, ..., value) standardGeneric('fec<-'))

# spwn
#' @rdname accessors
#' @aliases spwn spwn<-
setGeneric('spwn', function(object, ...) standardGeneric('spwn'))
setGeneric('spwn<-', function(object, ..., value) standardGeneric('spwn<-'))

# effort
#' @rdname accessors
#' @aliases effort effort<-
setGeneric("effort", function(object, metier, ...) standardGeneric("effort"))
setGeneric("effort<-", function(object, ..., value) standardGeneric("effort<-"))

# type
#' @rdname accessors
#' @aliases type type<-
setGeneric('type', function(object, ...) standardGeneric('type'))
setGeneric('type<-', function(object, ..., value) standardGeneric('type<-'))

# distr
#' @rdname accessors
#' @aliases distr distr<-
setGeneric('distr', function(object, ...) standardGeneric('distr'))
setGeneric('distr<-', function(object, ..., value) standardGeneric('distr<-'))

# distribution
#' @rdname accessors
#' @aliases distribution distribution<-
setGeneric('distribution', function(object, ...)
		standardGeneric('distribution'))
setGeneric('distribution<-', function(object, ..., value)
		standardGeneric('distribution<-'))

# index
#' @rdname accessors
#' @aliases index index<-
setGeneric('index', function(object, ...)
		standardGeneric('index'))
setGeneric('index<-', function(object, ..., value)
		standardGeneric('index<-'))

# index.var
#' @rdname accessors
#' @aliases index.var index.var<-
setGeneric('index.var', function(object, ...)
		standardGeneric('index.var'))
setGeneric('index.var<-', function(object, ..., value)
		standardGeneric('index.var<-'))

# catch.n
#' @rdname accessors
#' @aliases catch.n catch.n<-
setGeneric('catch.n', function(object, ...)
		standardGeneric('catch.n'))
setGeneric('catch.n<-', function(object, ..., value)
		standardGeneric('catch.n<-'))

# catch.wt
#' @rdname accessors
#' @aliases catch.wt catch.wt<-
setGeneric('catch.wt', function(object, ...)
		standardGeneric('catch.wt'))
setGeneric('catch.wt<-', function(object, ..., value)
		standardGeneric('catch.wt<-'))

# sel.pattern
#' @rdname accessors
#' @aliases sel.pattern sel.pattern<-
setGeneric('sel.pattern', function(object, ...)
		standardGeneric('sel.pattern'))
setGeneric('sel.pattern<-', function(object, ..., value)
		standardGeneric('sel.pattern<-'))

# index.q
#' @rdname accessors
#' @aliases index.q index.q<-
setGeneric('index.q', function(object, ...)
		standardGeneric('index.q'))
setGeneric('index.q<-', function(object, ..., value)
		standardGeneric('index.q<-'))

# model
#' @rdname accessors
#' @aliases model model<-
setGeneric('model', function(object, ...)
		standardGeneric('model'))
setGeneric('model<-', function(object, ..., value)
		standardGeneric('model<-'))

# logl
#' @rdname accessors
#' @aliases logl logl<-
setGeneric('logl', function(object, ...)
		standardGeneric('logl'))
setGeneric('logl<-', function(object, ..., value)
		standardGeneric('logl<-'))

# gr
#' @rdname accessors
#' @aliases gr gr<-
setGeneric('gr', function(object, ...)
		standardGeneric('gr'))
setGeneric('gr<-', function(object, ..., value)
		standardGeneric('gr<-'))

# initial
#' @rdname accessors
#' @aliases initial initial<-
setGeneric('initial', function(object, ...)
		standardGeneric('initial'))
setGeneric('initial<-', function(object, ..., value)
		standardGeneric('initial<-'))

# logLik
setGeneric('logLik', function(object, ...)
		standardGeneric('logLik'))
#' @rdname accessors
#' @aliases logLik<-
setGeneric('logLik<-', function(object, ..., value)
		standardGeneric('logLik<-'))

# vcov
#' @rdname accessors
#' @aliases vcov<-
setGeneric('vcov<-', function(object, ..., value)
		standardGeneric('vcov<-'))

# hessian
#' @rdname accessors
#' @aliases hessian hessian<-
setGeneric('hessian', function(object, ...)
		standardGeneric('hessian'))
setGeneric('hessian<-', function(object, ..., value)
		standardGeneric('hessian<-'))

# logerror
#' @rdname accessors
#' @aliases logerror logerror<-
setGeneric('logerror', function(object, ...)
		standardGeneric('logerror'))
setGeneric('logerror<-', function(object, ..., value)
		standardGeneric('logerror<-'))

# details
#' @rdname accessors
#' @aliases details details<-
setGeneric('details', function(object, ...)
		standardGeneric('details'))
setGeneric('details<-', function(object, ..., value)
		standardGeneric('details<-'))

# residuals
#' @rdname accessors
#' @aliases residuals<-
setGeneric('residuals<-', function(object, ..., value)
		standardGeneric('residuals<-'))

# fitted
setGeneric('fitted', function(object, ...)
		standardGeneric('fitted'))
#' @rdname accessors
#' @aliases fitted<-
setGeneric('fitted<-', function(object, ..., value)
		standardGeneric('fitted<-'))

# rec
#' @rdname accessors
#' @aliases rec rec<-
setGeneric('rec', function(object, ...)
		standardGeneric('rec'))
setGeneric('rec<-', function(object, ..., value)
		standardGeneric('rec<-'))

# rec.obs
#' @rdname accessors
#' @aliases rec.obs rec.obs<-
setGeneric('rec.obs', function(object, ...)
		standardGeneric('rec.obs'))

# catch.q
#' @rdname accessors
#' @aliases catch.q catch.q<-
setGeneric('catch.q', function(object, ...)
		standardGeneric('catch.q'))
setGeneric('catch.q<-', function(object, ..., value)
		standardGeneric('catch.q<-'))

# discards.sel
#' @rdname accessors
#' @aliases discards.sel discards.sel<-
setGeneric('discards.sel', function(object, ...)
		standardGeneric('discards.sel'))
setGeneric('discards.sel<-', function(object, ..., value)
		standardGeneric('discards.sel<-'))

# landings.sel
#' @rdname accessors
#' @aliases landings.sel landings.sel<-
setGeneric('landings.sel', function(object, ...)
		standardGeneric('landings.sel'))
setGeneric('landings.sel<-', function(object, ..., value)
		standardGeneric('landings.sel<-'))

# params, params<-
#' @rdname accessors
#' @aliases params, params<- params, params<-<-
setGeneric("params", function(object, ...)
  standardGeneric("params"))
setGeneric("params<-", function(object, value)
  standardGeneric("params<-"))

# }}}

# -- METHODS

# quant, quant<- {{{

#' Method quant
#' 
#' Function to get or set the name of the first dimension (quant) in an object
#' of any FLArray-based class, like \code{\link{FLQuant}} or \code{\link{FLCohort}}.
#'
#' @name quant
#' @rdname quant
#' @aliases quant quant-methods
#' @docType methods
#' @section Generic function: quant(object) quant<-(object,value)
#' @param object An object of any FLArray-based class.
#' @param value New name for the first dimension, as a character string.
#' @param ... Further arguments passed to methods.
#' @author The FLR Team
#' @seealso \linkS4class{FLQuant}, \linkS4class{FLCohort}
#' @keywords methods
#' @examples
#' 
#' # quant is 'quant' by default
#'   quant(FLQuant())
#'
#' flq <- FLQuant(rnorm(80), dim=c(4,20), quant='age')
#' quant(flq)
#' quant(flq) <- 'length'
#' summary(flq)
#'

setGeneric("quant", function(object, ...)
  standardGeneric("quant"))
setGeneric("quant<-", function(object, value)
  standardGeneric("quant<-")) # }}}

# iter, iter<- {{{

#' Methods iter
#'
#' Select or modify iterations of an FLR object
#' 
#' To extract or modify a subset of the iterations contained in an FLR object,
#' the \code{iter} and \code{iter<-} methods can be used.
#' 
#' In complex objects with various \code{FLQuant} slots, the \code{iter} method
#' checks whether individual slots contain more than one iteration, i.e.
#' \code{dims(object)[6] > 1}. If a particular slot contains a single
#' iteration, that is returned, otherwise the chosen iteration is selected.
#' This is in contrast with the subset operator \code{[}, which does not carry
#' out this check.
#' 
#' For objects of class \code{\link{FLModel}}, iters are extracted for slots of
#' classes \code{FLQuant}, \code{FLCohort} and \code{FLPar}.
#'
#' @name iter
#' @aliases iter iter-methods iter<-
#' @docType methods
#' @section Generic function: iter(object) iter<-(object,value)
#' @param obj Object from which iterations are selected.
#' @param object Object in which iterations are replaced, for `iter<-`.
#' @param value Replacement object or values, for `iter<-`.
#' @param iter Iteration or iterations to select, as an integer index.
#' @param ... Further arguments passed to methods.
#' @author The FLR Team
#' @seealso \linkS4class{FLComp}, \linkS4class{FLQuant}
#' @keywords methods

setGeneric("iter", function(obj, ...)
  standardGeneric("iter"))
#setGeneric("iter", useAsDefault = iterators::iter)
setGeneric("iter<-", function(object, ..., value)
  standardGeneric("iter<-"))

#' @rdname iter
#' @aliases iter,ANY-method
#' @param i Index for a subset call; a numeric `i` raises an error, as no `iter` method is defined for the class.
setMethod("iter", "ANY", function(obj, i, ...) {
  # if called with a numeric/integer second arg, it's a subset call
  # that missed all FLR methods - return NULL or error informatively  
  if (!missing(i) && is.numeric(i)) {
    stop("no iter method for class ", class(obj))
  }
  # otherwise it's an iterator request
  checkFunc <- list(...)$checkFunc %||% function(...) TRUE
  recycle   <- list(...)$recycle   %||% FALSE
  state <- new.env()
  state$i <- 0L
  state$obj <- obj
  n <- length(obj)
  it <- list(state=state, length=n, checkFunc=checkFunc, recycle=recycle)
  class(it) <- c('containeriter', 'iter')
  it
})


# }}}

# lower & upper {{{

#' Extract and modify the *lower* and *upper* FLModel attibutes
#'
#' Description: Lorem ipsum dolor sit amet, consectetur adipiscing elit.
#'
#' Details: Aliquam sagittis feugiat felis eget consequat.
#'
#' @param object Object to extract from or modify
#' @param ... Other arguments
#'
#' @return RETURN Lorem ipsum dolor sit amet
#'
#' @name upperlower
#' @rdname upperlower-methods
#' @aliases upper upper-methods upper<- upper<--methods
#' @aliases lower lower-methods lower<- lower<--methods
#'
#' @author The FLR Team
#' @seealso [`FLModel`]
#' @keywords methods
#' @md

setGeneric("lower", function(object, ...)
  standardGeneric("lower"))
setGeneric("lower<-", function(object, ..., value)
    standardGeneric("lower<-"))

setGeneric("upper", function(object, ...)
  standardGeneric("upper"))
setGeneric("upper<-", function(object, ..., value)
  standardGeneric("upper<-"))
# }}}

# ssb {{{

#' Calculate or return the Spawning Stock Biomass
#'
#' The calculated Spawning Stock Biomass (SSB) of a fish population is returned
#' by this method. SSB is the combined weight of all individuals in a fish stock
#' that are capable of reproducing. In some classes this is calculated from
#' information stored in different slots, while in others \code{ssb()} is simply
#' an slot accessor. When the later is the case, the corresponding replacement
#' method also exists.
#'
#' @param object Object on which \code{ssb} is calculated or extracted.
#' @param ... Further arguments passed to methods.
#'
#' @return An object, generally of class \code{\link{FLQuant}}.
#'
#' @name ssb
#' @rdname ssb
#' @aliases ssb ssb-methods
#'
#' @author The FLR Team
#' @seealso \link{FLComp}
#' @keywords methods
#' @examples
#' data(ple4)
setGeneric('ssb', function(object, ...)
		standardGeneric('ssb'))
setGeneric('ssb<-', function(object, ..., value)
		standardGeneric('ssb<-')) # }}}

setGeneric('ssf', function(object, ...)
		standardGeneric('ssf'))

# dims {{{

#' Method dims
#'
#' List with information on object dimensions
#' 
#' Method \code{dims} returns a named list with information on the dimensions
#' and dimension names of a given object. The list returned could be
#' extended in the future and currently contains, depending on the class of the
#' object, some of the following:
#' \describe{
#'   \item{quant}{Length of the first dimension}
#'   \item{min}{First quant}
#'   \item{max}{Last quant}
#'   \item{year}{Number of years}
#'   \item{minyear}{First year in series}
#'   \item{maxyear}{Last year in series}
#'   \item{cohort}{Number of cohorts}
#'   \item{mincohort}{First cohort in series}
#'   \item{maxcohort}{Last cohort in series}
#'   \item{unit}{Length of the third (\code{unit}) dimension}
#'   \item{season}{Length of the fourth (\code{season}) dimension}
#'   \item{area}{Length of the fifth (\code{area}) dimension}
#'   \item{iter}{Length of the sixth (\code{iter}) dimension} }
#' Values in the returned list are of class \code{numeric}, unless dimnames are
#' strings with no numeric translation, in which case the result is \code{NA}.
#' 
#' Please note that the name of the first element in the returned list changes
#' with the name of the first dimension in the input object. Use
#' \code{\link{quant}} to obtain the name and extract the relevant element from
#' the result list.
#'
#' @name dims
#' @aliases dims dims-methods
#' @docType methods
#' @section Generic function: dims(obj)
#' @author The FLR Team
#' @seealso \code{\link[base]{dimnames}}, \code{\link{FLQuant}}
#' @keywords methods

setGeneric("dims", function(obj, ...) standardGeneric("dims")) # }}}

# compute {{{

#' Methods to compute quantities
#'
#' Methods to compute total quant-aggregated catch, landings, discards and
#' stock biomass from age or length-structured numbers and mean weights.
#' 
#' These methods compute the total catch, landings, discards and stock biomass
#' from the quant-structured values in numbers and weight per individual. The
#' calculation for landings, discards and stock involves the product of the
#' landings/discards/stock in numbers (\code{landings.n}, \code{discards.n} or
#' \code{stock.n}) by the individual weight-at-quant (\code{landings.wt},
#' \code{discards.wt} or \code{stock.wt}), as in
#' 
#' \deqn{L=L_n * L_{wt}}{landings = landings.n * landings.wt}
#' 
#' By selecting \code{slot="catch"}, \code{computeCatch} can calculate in the
#' same way the total catch from the catch-at-quant and weight in the catch.
#' Those two values (in slots \code{catch.n} and \code{catch.wt}) can also be
#' calculated (from landings and discards) by specifying \code{slot="n"} and
#' \code{slot="wt"} respectively. Calling \code{computeCatch} with option
#' \code{slot="all"} will carry out the three calculations. In this case, the
#' returned object will be of class \code{\link{FLQuants}}, with element names
#' \code{catch}, \code{catch.n} and \code{catch.wt}, which can then be passed
#' directly to the \code{\link{catch<-}} replacement method.
#' 
#' @name compute
#' @docType methods
#' @section Generic function:
#' computeCatch(object, ...)
#' 
#' computeLandings(object, ...)
#' 
#' computeDiscards(object, ...)
#' 
#' computeStock(object, ...)
#'
#' @author The FLR Team
#' @seealso \link{FLComp}
#' @keywords methods
#' @examples
#' 
#' data(ple4)
#' summary(computeLandings(ple4))
#' summary(computeCatch(ple4, slot="all"))
#' stock(ple4) <- computeStock(ple4)
#' landings(ple4) <- computeLandings(ple4)
#' catch.n(ple4) <- computeCatch(ple4, slot="n")
#' catch(ple4) <- computeCatch(ple4, slot="all")
#'
NULL

#' @rdname compute
#' @aliases computeLandings computeLandings-methods
setGeneric("computeLandings", function(object, ...)
		standardGeneric("computeLandings"))

#' @rdname compute
#' @aliases computeDiscards computeDiscards-methods
	setGeneric("computeDiscards", function(object, ...)
		standardGeneric("computeDiscards"))

#' @rdname compute
#' @aliases computeCatch computeCatch-methods
	setGeneric("computeCatch", function(object, ...)
		standardGeneric("computeCatch"))

#' @rdname compute
#' @aliases computeStock computeStock-methods
setGeneric("computeStock", function(object, ...)
		standardGeneric("computeStock"))

#' @rdname compute
#' @aliases computeHarvest computeHarvest-methods
#' @param catch Not used by the defined method, which is for an `FLStock` with `catch` missing.
setGeneric("computeHarvest", function(object, catch, ...)
		standardGeneric("computeHarvest"))

# }}}

# tsb
	setGeneric("tsb", function(object, ...)
		standardGeneric("tsb"))

# tep
	setGeneric("tep", function(object, ...)
		standardGeneric("tep"))

# tb
	setGeneric("tb", function(object, ...)
		standardGeneric("tb"))

# fbar {{{

#' Mean fishing mortality over a selected age range
#'
#' Computes the arithmetic mean of the [FLCore::harvest()] slot over a
#' contiguous range of ages.
#'
#' @param object An [FLCore::FLStock-class] object.
#' @param min Integer. Minimum age to include in the mean. Defaults to the
#'   value stored in `range(object, "minfbar")`; if that value is `NA`, the
#'   smallest age in the object (`range(object, "min")`) is used instead.
#' @param max Integer. Maximum age to include in the mean. Defaults to the
#'   value stored in `range(object, "maxfbar")`; if that value is `NA`, the
#'   largest age in the object (`range(object, "max")`) is used instead.
#'
#' @param ... Further arguments passed to methods.
#' @return An [FLCore::FLQuant] with the `quant` dimension collapsed to
#'   one, containing the arithmetic mean of [FLCore::harvest()] over ages
#'   `min` to `max` inclusive, as computed by [FLCore::quantMeans()].
#'
#' @details
#'  Overriding `min` and `max` directly allows a one-off calculation over a
#' different age range without modifying the object.
#'
#' The method accepts both `"f"` and `"hr"` as valid units for the
#' [FLCore::harvest()] slot and applies [FLCore::quantMeans()] identically in
#' both cases.
#'
#' @seealso [FLCore::harvest()], [FLCore::quantMeans()], [base::range()]
#' @author FLR Team
#' @keywords methods

	setGeneric("fbar", function(object, ...)
		standardGeneric("fbar"))

# mbar
	setGeneric("mbar", function(object, ...)
		standardGeneric("mbar"))

# zbar
	setGeneric("zbar", function(object, ...)
		standardGeneric("zbar"))
# }}}

# ssbpurec
	setGeneric("ssbpurec", function(object, ...)
		standardGeneric("ssbpurec"))

# meanLifespan
setGeneric("meanLifespan", function(x, ...)
	standardGeneric("meanLifespan"))

# hr {{{

#' Harvest Rate
#'
#' Computes the harvest rate (HR) as the ratio of catch to selectively-available
#' biomass, capped at a maximum value to handle cases where catch composition
#' exceeds population composition.
#'
#' @param object The object to compute the harvest rate from.
#' @param ... Further arguments, defined by each method.
#'
#' @return An [FLQuant] with units "hr" containing the overall harvest rate by
#' year, season and/or unit.
#'
#' @name hr
#' @rdname hr
#' @author The FLR Team
#' @seealso [fbar()]
#' @keywords methods

	setGeneric("hr", function(object, ...)
		standardGeneric("hr"))
# }}}

# ssbpurec
	setGeneric("ssbpurec", function(object, ...)
		standardGeneric("ssbpurec"))

# meanLifespan
setGeneric("meanLifespan", function(x, ...)
	standardGeneric("meanLifespan"))

# ssn
setGeneric("ssn", function(object, ...)
  standardGeneric("ssn"))

#' Build a Leslie projection matrix
#'
#' Constructs a Leslie matrix from survival and fecundity-at-age. The first row
#' contains the fecundities, the sub-diagonal the survival rates, and the last
#' element is the plus group.
#'
#' @name leslie
#' @rdname leslie
#' @param object A numeric vector of survivors, an `FLQuant` of numbers-at-age,
#'   or an `FLStock` from which the survivors at spawning time are computed.
#' @param fec Fecundity-at-age, as a numeric vector or `FLQuant`. For `FLStock`
#'   it defaults to the fecundity of the object.
#' @param ... Further arguments passed to methods.
#' @return A Leslie matrix, or for `FLQuant` objects an array with one matrix per
#'   year and iteration.
#' @author The FLR Team
#' @keywords methods
#' @md
setGeneric("leslie", function(object, fec, ...)
	standardGeneric("leslie"))

# r
setGeneric("r", function(m, fec, ...)
  standardGeneric("r"))

# survprob
setGeneric("survprob", function(object, ...)
  standardGeneric("survprob"))

# covar
setGeneric('covar', function(object, ...)
		standardGeneric('covar'))
setGeneric('covar<-', function(object, ..., value)
		standardGeneric('covar<-'))

# spr0
#' Spawners per recruit at zero fishing mortality
#'
#' Calculates `spr0`, the spawners per recruit at F=0, as the intercept of a
#' linear regression of spawners per recruit (`ssb/rec`) on fishing mortality
#' (`fbar`), computed separately for each iteration. The `FLStock` and `FLSR`
#' methods extract the required inputs and call the `FLQuant` method.
#'
#' @name spr0
#' @aliases spr0 spr0-methods
#' @aliases spr0,FLQuant,FLQuant,FLQuant-method
#' @aliases spr0,FLStock,missing,missing-method
#' @aliases spr0,FLSR,missing,FLQuant-method
#' @param ssb Spawning stock, as an `FLQuant`, `FLStock` or `FLSR` object.
#' @param rec Recruitment, as an `FLQuant`.
#' @param fbar Mean fishing mortality, as an `FLQuant`.
#' @param ... Further arguments passed to methods.
#' @return An `FLPar` with element `spr0` for each iteration.
#' @author The FLR Team
#' @keywords methods
NULL

setGeneric("spr0", function(ssb, rec, fbar, ...)
	  standardGeneric("spr0"))

# ab
setGeneric('ab', function(object, ...)
		standardGeneric('ab'))

# trim {{{

#' Method trim
#'
#' Trim FLR objects using named dimensions
#' 
#' Subsetting of FLR objects can be carried out with dimension names by using
#' \code{trim}. A number of dimension names and selected dimensions are passed
#' to the method and those are used to subset the input object.
#' 
#' Exceptions are made for those classes where certain slots might differ in
#' one or more dimensions. If trim is applied to an FLQuant object of length 1
#' in its first dimension and with dimension name equal to 'all', values to
#' \code{trim} specified for that dimension will be ignored. For example,
#' \code{\link{FLStock}} objects contain slots with length=1 in their first
#' dimension. Specifying values to trim over the first dimension will have no
#' effect on those slots (\code{catch}, \code{landings}, \code{discards}, and
#' \code{stock}). Calculations might need to be carried out to recalculate
#' those slots (e.g. using \code{computeCatch}, \code{computeLandings},
#' \code{computeDiscards} and \code{computeStock}) if their quant-structured
#' counterparts are modified along the first dimension.
#'
#' @name trim
#' @rdname trim
#' @aliases trim trim-methods
#' @docType methods
#' @section Generic function: trim(x)
#' @param x An object to trim.
#' @param ... Further arguments passed to methods.
#' @author The FLR Team
#' @seealso \linkS4class{FLQuant}, \linkS4class{FLStock},
#' \linkS4class{FLCohort}, \linkS4class{FLIndex}
#' @keywords methods

setGeneric("trim", function(x, ...)
	standardGeneric("trim")) # }}}

# catch.sel
setGeneric('catch.sel', function(object, ...)
		standardGeneric('catch.sel'))

# ccplot
setGeneric("ccplot", function(x, data, ...)
	standardGeneric("ccplot"))

# qapply {{{

#' Apply a function over the data slots of an FLR object
#'
#' Calls a function on each of the data slots, mostly `FLQuant`, of an object of
#' class `FLComp` or one of its subclasses, such as `FLStock`, `FLIndex` or
#' `FLBiol`.
#'
#' @param X An object of class `FLComp` or one of its subclasses.
#' @param FUN A function, whose first argument receives the contents of a slot.
#'   It must be given as a function, not as a character string.
#' @param ... Further arguments passed to `FUN`.
#'
#' @return Depends on the output of `FUN`. See the section for each class.
#'
#' @name qapply
#' @rdname qapply
#' @aliases qapply
#' @keywords methods
#' @md

setGeneric("qapply", function(X, FUN, ...) standardGeneric("qapply"))
# }}}

# mcf
setGeneric("mcf", function(object, ...)
	standardGeneric("mcf"))

# autoParscale
setGeneric("autoParscale", function(object, ...)
  standardGeneric("autoParscale"))

# sigma
setGeneric("sigma", function(object, ...)
  standardGeneric("sigma"))

# gradient
setGeneric("gradient", function(func, x, ...)
  standardGeneric("gradient"))

# surface
setGeneric("surface", function(fitted, ...)
  standardGeneric("surface"))

# parscale
setGeneric("parscale", function(object, ...)
  standardGeneric("parscale"))

#' Hessian of the log-likelihood of an FLModel
#'
#' Computes the numerical Hessian matrix of the log-likelihood of an `FLModel`
#' with respect to its parameters, using the derivative code adapted from the
#' numDeriv package.
#'
#' @name computeHessian
#' @rdname computeHessian
#' @param object An `FLModel` object.
#' @param eps Step size for the numerical derivatives; not used by the method,
#'   included for compatibility with numDeriv.
#' @param d Relative step size for the numerical derivatives; not used by the
#'   method, included for compatibility with numDeriv.
#' @param zero.tol Tolerance below which values are treated as zero; not used by
#'   the method, included for compatibility with numDeriv.
#' @param r Number of Richardson extrapolation steps; not used by the method,
#'   included for compatibility with numDeriv.
#' @param v Reduction factor for the step size; not used by the method, included
#'   for compatibility with numDeriv.
#' @param ... Further arguments passed to methods; not used by the method.
#' @return A square matrix, named by the parameters of the model, with the
#'   Hessian.
#' @author The FLR Team
#' @keywords methods
#' @md
# computeHessian
setGeneric("computeHessian", function(object, ...)
  standardGeneric("computeHessian"))

# computeD
setGeneric("computeD", function(object, ...)
  standardGeneric("computeD"))

#' Log-likelihood of an AR(1) process for stock-recruitment residuals
#'
#' Computes the concentrated log-likelihood of the residuals between observed and
#' predicted values, assumed to follow a first-order autoregressive (AR(1))
#' process. Used by the stock-recruitment models in [SRModels] to fit parameters
#' by maximum likelihood.
#'
#' @name loglAR1
#' @rdname loglAR1
#' @param obs Observed values, as a numeric vector or `FLQuant`, e.g. log recruitment.
#' @param hat Predicted values on the same scale as `obs`, e.g. log of the model prediction.
#' @param rho Autoregressive parameter of the AR(1) process; defaults to 0.
#' @param ... Further arguments passed to methods.
#' @return The log-likelihood, as a numeric value.
#' @author The FLR Team
#' @keywords methods
#' @md
setGeneric("loglAR1", function(obs, hat, ...)
  standardGeneric("loglAR1"))

# rSq
setGeneric("rSq", function(obs, hat, ...)
  standardGeneric("rSq"))

# ab
setGeneric("ab", function(x, model, ...)
  standardGeneric("ab"))

# sv
setGeneric("sv", function(x, model, ...)
  standardGeneric("sv"))

# fapex
setGeneric("fapex", function(x, ...)
  standardGeneric("fapex"))

# qmax
setGeneric("qmax", function(x, ...)
  standardGeneric("qmax"))

# qmin
setGeneric("qmin", function(x, ...)
  standardGeneric("qmin"))

# sp
setGeneric('sp', function(stock, catch, harvest, ...)
		standardGeneric('sp'))

# propagate {{{

#' Method propagate
#' 
#' Methods to extend objects of various FLR classes along the `iter`
#' (6th FLQuant) dimension. Objects must generally have a single
#' `iter` to be extended. The new iterations can be filled with copies
#' of the existing, or remain as `NA`.
#'
#' @name propagate
#' @rdname propagate
#' @aliases propagate propagate-methods
#' @docType methods
#' @section Generic function: propagate(object, ...)
#' @param ... Further arguments passed to methods.
#' @author The FLR Team
#' @seealso \linkS4class{FLQuant}
#' @keywords methods

setGeneric("propagate", function(object, ...)
    standardGeneric("propagate")) # }}}

# Sums
setGeneric('Sums', function(object, ...)
		standardGeneric('Sums'))

# Products
setGeneric('Products', function(object, ...)
		standardGeneric('Products'))

# catches
setGeneric('catches', function(object, ...)
		standardGeneric('catches'))
setGeneric('catches<-', function(object, catch, ..., value)
		standardGeneric('catches<-'))

# mass
setGeneric('mass', function(object, ...)
  standardGeneric('mass'))

# readMFCL
setGeneric("readMFCL", function(file, ...)
  standardGeneric("readMFCL"))

# as.FLQuant
#' Coerce objects to FLQuant
#'
#' Creates an `FLQuant` from an array, matrix, vector, `data.frame` or another
#' `FLQuant`, by calling [FLQuant()].
#'
#' @name as.FLQuant
#' @rdname as.FLQuant
#' @param x Object to convert: an `array`, `matrix`, `vector`, `data.frame` or
#'   `FLQuant`.
#' @param units For `data.frame` objects, the units of measurement, used when
#'   the data has no `units` column. Defaults to `"NA"`.
#' @param ... Further arguments passed to [FLQuant()].
#' @author The FLR Team
#' @seealso [FLQuant()]
#' @keywords methods
#' @md
	setGeneric("as.FLQuant", function(x, ...)
		standardGeneric("as.FLQuant"))

# jackknife
setGeneric("jacknife", function(object, ...)
	standardGeneric("jacknife"))

# jackSummary
setGeneric("jackSummary", function(object, ...)
	standardGeneric("jackSummary"))

# catchSel
setGeneric("catchSel", function(object, ...){
	standardGeneric("catchSel")})

# %+%
#' @rdname operators
#' @aliases %+% % %+%-methods
setGeneric("%+%", function(e1, e2)
  standardGeneric("%+%"))

# %-%
#' @rdname operators
#' @aliases %-% %-%-methods
setGeneric("%-%", function(x, y)
  standardGeneric("%-%"))

# %^%
#' @rdname operators
#' @aliases %^% %^%-methods
setGeneric("%^%", function(x, y)
  standardGeneric("%^%"))

# bubbles
setGeneric("bubbles", function(x, data, ...)
    standardGeneric("bubbles"))

# readASPIC
setGeneric("readASPIC", function(x, type, scen, ...)
  standardGeneric("readASPIC"))

# distribution
setGeneric("distribution", function(object, ...)
	standardGeneric("distribution"))
setGeneric("distribution<-", function(object, ..., value)
	standardGeneric("distribution<-"))

# combine {{{

#' Combine objects of the same class
#'
#' Combines two objects of the same class, or a list of objects, into a single
#' object along the `iter` dimension. Methods are defined for the FLCore classes
#' and basic R types. Two objects with dimension 10 over the last (`iter`) 
#' dimensions will be merged into a single one with length 20. All other
#' dimensions must match. Dimensions names are taken from the first object, if
#' they differ.
#'
#' @rdname combine-methods
#' @aliases combine combine-methods
#' @aliases combine,FLBiol,FLBiol-method
#' @aliases combine,FLComp,FLComp-method
#' @aliases combine,FLlst,FLlst-method
#' @aliases combine,FLlst,missing-method
#' @aliases combine,FLModel,FLModel-method
#' @aliases combine,FLPar,FLPar-method
#' @aliases combine,FLQuant,FLQuant-method
#' @aliases combine,FLQuants,FLQuants-method
#' @aliases combine,FLQuants,missing-method
#' @aliases combine,list,list-method
#' @aliases combine,NULL,NULL-method
#' @aliases combine,predictModel,predictModel-method
#' @param x First object to combine.
#' @param y Second object to combine, or `missing` where the method accepts a
#'   single argument.
#' @param ... Further arguments passed to methods.
#' @return An object of the same class as `x` and `y`, combining both.
#' @author The FLR Team
#' @keywords methods

setGeneric('combine', function(x, y, ...)
  standardGeneric('combine'))

#' @rdname combine-methods
setMethod('combine', signature(x='NULL', y='NULL'),
  function(x, y, ...) {
    return(NULL)
  })

#' @rdname combine-methods
setMethod('combine', signature(x='list', y='list'),
  function(x, y, ...) 
    c(x, y, list(...))
)
# }}}

# jackknife
setGeneric("jackknife", function(object, ...)
	standardGeneric("jackknife"))

# orig
setGeneric("orig", function(object, ...)
	standardGeneric("orig"))

# cv
setGeneric("cv", function(x, ...)
	standardGeneric("cv"))

#' Log-likelihood of an FLModel at its current parameters
#'
#' Evaluates the log-likelihood function of an `FLModel` at the parameter values
#' stored in its `params` slot, and returns it with its degrees of freedom.
#'
#' @name computeLogLik
#' @rdname computeLogLik
#' @param object An `FLModel` object.
#' @param ... Further arguments passed to methods; not used by the method.
#' @return An object of class `logLik`, with the `df` attribute set to the number
#'   of parameters.
#' @author The FLR Team
#' @keywords methods
#' @md
# computeLogLik
setGeneric("computeLogLik", function(object, ...)
  standardGeneric("computeLogLik"))

# fmle
setGeneric('fmle', function(object, start, ...)
    standardGeneric('fmle'))

# quantTotals {{{

#' Methods quantTotals
#' 
#' Methods to compute totals over selected dimensions of \code{FLQuant} objects
#' These methods return an object of same dimensions as the input but with the
#' sums along the first (\code{yearTotals}) or second dimension
#' (\code{quantTotals}). Although the names might appear contradictory, it must
#' be noted that what each method really returns are the totals over the
#' selected dimension.
#' 
#' 
#' @name quantTotals
#' @aliases quantTotals quantTotals-methods yearTotals yearTotals-methods
#' @docType methods
#' @section Generic function: quantTotals(x)
#' @param x An object.
#' @param ... Further arguments passed to methods.
#' 
#' yearTotals(x)
#' @author The FLR Team
#' @seealso \link{FLQuant}
#' @keywords methods
#' @examples
#' 
#' flq <- FLQuant(rlnorm(100), dim=c(10,10))
#' quantTotals(flq)
#' # See how the values obtained by yearSums are being replicated
#'   yearSums(flq)
#' # Get the proportions by quant
#'   flq / quantTotals(flq)
#' # or year
#'   flq / yearTotals(flq)
# quantTotals
setGeneric("quantTotals", function(x, ...)
    standardGeneric("quantTotals"))
# yearTotals
setGeneric("yearTotals", function(x, ...)
    standardGeneric("yearTotals"))

# }}}

# dim Sums, Means, Medians & CVs {{{

#' Summaries by dimension
#' 
#' Methods to compute various summary calculations (sum, mean, variance) over
#' selected dimensions of objects from any array-based classes
#' (e.g. \code{FLQuant}). These methods return an object of the
#' same dimensions as the input but with length one in the dimension chosen
#' to operate along.
#'
#' This set of methods computes three different summaries (sum, mean and
#' variance) of an \code{FLQuant} object along each of the six dimensions
#' (quant, year, unit, season, area, or iter). Medians and CVs can also be
#' computed along the sixth dimension, \code{iter}.
#' 
#' These methods encapsulate a call to \code{\link[base]{apply}} with
#' the corresponding dimensions and function: \code{\link[base]{mean}}, 
#' \code{\link[stats]{median}}, \code{\link[stats]{var}}, and
#' \code{\link[base]{sum}}, while \code{iterCVs} are computed as
#' \code{sqrt(iterVars) / iterMeans}.
#'
#' In contrast with R standard behaviour, the sum of a dimension where all
#' elements are \code{NA} will be \code{NA} and not 0. See example below.
#' 
#' Methods working along the iter dimension are also defined for objects of class
#' \code{FLPar}.
#' 
#' Methods to operate over the first dimension refer to it as the \code{quant}
#' dimension, regardless of the actual name used in the object.
#' 
#' @name dimSummaries
#' @docType methods
#' @aliases quantSums quantSums-methods quantSums,FLQuant-method
#' @section Generic methods:
#' quantSums(x), quantMeans(x), quantVars(x)
#' yearSums(x), yearMeans(x), yearVars(x)
#' unitSums(x), unitMeans(x), unitVars(x)
#' seasonSums(x), seasonMeans(x), seasonVars(x)
#' areaSums(x), areaMeans(x), areaVars(x)
#' iterMeans(x), iterVars(x), iterMedians(x), iterSums(x)
#' dimSums(x), dimMeans(x), dimVars(x)
#' @param x An object.
#' @param na.rm Should NAs be removed before calculation? Defaults to TRUE.
#' @param ... Further arguments passed to methods.
#' @author The FLR Team
#' @seealso \link{FLQuant}, \link[base]{sum}, \link[base]{mean},
#' \link[stats]{var}
#' @keywords methods
#' @examples
#' 
#' flq <- FLQuant(rnorm(4000), dim=c(5,10,2,2,2,10), quant='age')
#'
#' quantSums(flq)
#' quantMeans(flq)
#' yearSums(flq)
#' iterMeans(flq)
#' dim(quantSums(flq))
#'
#' # NA dims stay as NA when summed along
#' x <- FLQuant(c(NA, NA, NA, rnorm(6)), dim=c(3, 3))
#' quantSums(x)
#' # although in fact a sum of no elements (as na.rm=TRUE) is zero
#' apply(x, 2:6, sum, na.rm=TRUE)

#' @rdname dimSummaries
setGeneric("quantSums", function(x, ...) standardGeneric("quantSums"))
#' @rdname dimSummaries
setGeneric("yearSums", function(x, ...) standardGeneric("yearSums"))
#' @rdname dimSummaries
setGeneric("unitSums", function(x, ...) standardGeneric("unitSums"))
#' @rdname dimSummaries
setGeneric("seasonSums", function(x, ...) standardGeneric("seasonSums"))
#' @rdname dimSummaries
setGeneric("areaSums", function(x, ...) standardGeneric("areaSums"))
#' @rdname dimSummaries
setGeneric("iterSums", function(x, ...) standardGeneric("iterSums"))
#' @rdname dimSummaries
setGeneric("dimSums", function(x, ...) standardGeneric("dimSums"))

#' @rdname dimSummaries
setGeneric("quantMeans", function(x, ...) standardGeneric("quantMeans"))
#' @rdname dimSummaries
setGeneric("yearMedians", function(x, ...) standardGeneric("yearMedians"))
#' @rdname dimSummaries
setGeneric("yearMeans", function(x, ...) standardGeneric("yearMeans"))
#' @rdname dimSummaries
setGeneric("unitMeans", function(x, ...) standardGeneric("unitMeans"))
#' @rdname dimSummaries
setGeneric("seasonMeans", function(x, ...) standardGeneric("seasonMeans"))
#' @rdname dimSummaries
setGeneric("areaMeans", function(x, ...) standardGeneric("areaMeans"))
#' @rdname dimSummaries
setGeneric("iterMeans", function(x, ...) standardGeneric("iterMeans"))
#' @rdname dimSummaries
setGeneric("dimMeans", function(x, ...) standardGeneric("dimMeans"))

#' @rdname dimSummaries
setGeneric("quantVars", function(x, ...) standardGeneric("quantVars"))
#' @rdname dimSummaries
setGeneric("yearVars", function(x, ...) standardGeneric("yearVars"))
#' @rdname dimSummaries
setGeneric("unitVars", function(x, ...) standardGeneric("unitVars"))
#' @rdname dimSummaries
setGeneric("seasonVars", function(x, ...) standardGeneric("seasonVars"))
#' @rdname dimSummaries
setGeneric("areaVars", function(x, ...) standardGeneric("areaVars"))
#' @rdname dimSummaries
setGeneric("iterVars", function(x, ...) standardGeneric("iterVars"))
#' @rdname dimSummaries
setGeneric("dimVars", function(x, ...) standardGeneric("dimVars"))

#' @rdname dimSummaries
setGeneric("iterMedians", function(x, ...) standardGeneric("iterMedians"))
#' @rdname dimSummaries
setGeneric("iterCVs", function(x, ...) standardGeneric("iterCVs"))

#' @rdname dimSummaries
setGeneric("iterProb", function(x, ...) standardGeneric("iterProb"))
# }}}

# z {{{

#' Total mortality z
#'
#' Returns the calculation of total mortality, *z*, usually as the sum of
#' fishing mortality, *f*, and natural mortality, *m*.
#'
#' @param object Object to calculate on.
#' @param ... Any extra arguments.
#'
#' @return An object of the corresponding class, usually *FLQuant*.
#'
#' @name z
#' @rdname z-methods
#' @aliases z z-methods
#'
#' @author The FLR Team
#' @seealso [`FLQuant`]
#' @keywords methods
#' @md


setGeneric("z", function(object, ...)
    standardGeneric("z"))
# }}}

# breaks
setGeneric("breaks", function(object, ...) standardGeneric("breaks"))

# halfwidth
setGeneric("halfwidth", function(object, ...) standardGeneric("halfwidth"))
setGeneric("halfwidth<-", function(object, ..., value) standardGeneric("halfwidth<-"))

# leftbound
setGeneric("leftbound", function(object, ...) standardGeneric("leftbound"))

# rightbound
setGeneric("rightbound", function(object, ...) standardGeneric("rightbound"))

# mids
setGeneric("mids", function(object, ...) standardGeneric("mids"))

# vecs and rngs
setGeneric("rngyear", function(object, ...) standardGeneric("rngyear"))
setGeneric("rngyear<-", function(object,value) standardGeneric("rngyear<-"))
setGeneric("rngage", function(object, ...) standardGeneric("rngage"))
setGeneric("rngage<-", function(object,value) standardGeneric("rngage<-"))
setGeneric("vecyear", function(object, ...) standardGeneric("vecyear"))
setGeneric("vecage", function(object, ...) standardGeneric("vecage"))

# wide.frame
setGeneric("wide.frame", function(data, formula, ...) standardGeneric("wide.frame"))

# tS
setGeneric("tS", function(object, step, ...) standardGeneric("tS"))
setGeneric("tS<-", function(object, step, ..., value) standardGeneric("tS<-"))

# sr
setGeneric("sr", function(object, ...) standardGeneric("sr"))

# sr<-
setGeneric("sr<-", function(object, ..., value) standardGeneric("sr<-"))

# slots
setGeneric("slots", function(object, name, ...) standardGeneric("slots"))

# var<-
setGeneric("var<-", function(x, ..., value) standardGeneric("var<-"))

# mean<-
setGeneric("mean<-", function(x, value) standardGeneric("mean<-"))

# median<-
setGeneric("median<-", function(x, value) standardGeneric("median<-"))

# uppq
setGeneric("uppq", function(x, ...) standardGeneric("uppq"))
setGeneric("uppq<-", function(x, value) standardGeneric("uppq<-"))

# lowq
setGeneric("lowq", function(x, ...) standardGeneric("lowq"))
setGeneric("lowq<-", function(x, value) standardGeneric("lowq<-"))

#' Get the plural name of an FLR class
#'
#' Returns the name of the plural class that holds objects of a given class,
#' for example `FLQuants` for `FLQuant` objects. Used when combining objects
#' into lists.
#'
#' @name getPlural
#' @rdname getPlural
#' @param object An object of any class, whose plural class name is required.
#' @param ... Further arguments passed to methods.
#' @return A character string with the name of the plural class, or `"list"`
#'   for classes without one.
#' @author The FLR Team
#' @seealso \linkS4class{FLQuants}, \linkS4class{FLStocks}
#' @keywords methods
#' @md
setGeneric("getPlural", function(object, ...) standardGeneric("getPlural"))

# e, e<-
setGeneric("e", function(x, ...) standardGeneric("e"))
setGeneric("e<-", function(x, value) standardGeneric("e<-"))

# predictModel
setGeneric("predictModel", function(object, model, ...)
  standardGeneric("predictModel"))

# bkey
setGeneric("bkey", function(object, ...)
	standardGeneric("bkey"))

# COERCION

# as.FLStock
#' Coerce a data.frame to FLStock
#'
#' Creates an `FLStock` from a `data.frame` in long format, with one slot per
#' value of the `slot` column.
#'
#' @name as.FLStock
#' @rdname as.FLStock
#' @param object A `data.frame` to convert.
#' @param units Units of measurement to set on the returned `FLStock`. If
#'   missing, the units in the data are kept.
#' @param ... Named arguments, matching `FLStock` slots, used to set those slots
#'   of the returned object.
#' @author The FLR Team
#' @seealso [FLStock()]
#' @keywords methods
#' @md
	setGeneric("as.FLStock", function(object, ...)
		standardGeneric("as.FLStock"))

# as.FLBiol
setGeneric("as.FLBiol", function(object, ...)
  standardGeneric("as.FLBiol"))

# as.FLindex
setGeneric("as.FLIndex", function(object, ...)
  standardGeneric("as.FLIndex"))

# as.FLSR
setGeneric("as.FLSR", function(object, ...)
  standardGeneric("as.FLSR"))

# GENERICS for methods shared by multiple packages

# vcost
setGeneric("vcost", function(object, ...)
  standardGeneric("vcost"))
setGeneric("vcost<-", function(object, ..., value)
  standardGeneric("vcost<-"))

# fcost
setGeneric("fcost", function(object, ...)
  standardGeneric("fcost"))
setGeneric("fcost<-", function(object, ..., value)
  standardGeneric("fcost<-"))

# cost
setGeneric("cost", function(object, ...)
  standardGeneric("cost"))

# ccost
setGeneric("ccost", function(object, ...)
  standardGeneric("ccost"))

# profit
setGeneric("profit", function(object, ...)
  standardGeneric("profit"))

# price
setGeneric("price", function(object, ...)
  standardGeneric("price"))
setGeneric("price<-", function(object, ..., value)
  standardGeneric("price<-"))

# revenue
setGeneric("revenue", function(object, ...)
  standardGeneric("revenue"))

# fwd {{{

#' Project an FLR object forward in time
#'
#' `fwd()` is the FLR generic for projection: moving a population forward in
#' time, usually under some assumption or target about recruitment and fishing.
#' `FLCore` defines the generic only; methods are provided by other packages.
#'
#' Other packages, such as FLasher, define their own methods, for example to
#' project stocks or fleets so that management targets are met. Any package can
#' extend `fwd()` by calling [methods::setMethod()] on its own combination of
#' classes for `object`, `fishery` and `control`. What a method needs, does and
#' returns is described in the documentation of the package that defines it.
#'
#' @param object The object to be projected.
#' @param fishery Description of the fishery or fisheries, if the method needs
#'   one.
#' @param control Targets or other instructions for the projection, if the
#'   method needs them.
#' @param ... Further arguments, defined by each method.
#'
#' @return Depends on the method.
#'
#' @name fwd
#' @rdname fwd
#' @aliases fwd fwd-methods
#' @author The FLR Team
#' @seealso [ffwd()], [fwdWindow()]
#' @keywords methods

setGeneric("fwd", function(object, fishery, control, ...)
  standardGeneric("fwd"))

# }}}

# metrics {{{

#' Extract simply-defined metrics from complex objects
#'
#' Time series summaries of complex objects are commonly needed, for example for
#' plotting the inputs and outputs of a class like \code{\link{FLStock}}. These
#' methods allow for simple specification of those metrics by means of function
#' calls and formulas.
#'
#' A set of default metrics are defined for each class, as listed below. A call to
#' the metrics method with no 'metrics' argument will return the default ones. Extra 
#' metrics can be computed by passing them as named arguments, like in ther examples
#' below.
#'
#' @param object A complex **FLR** object from which to extract time series metrics.
#' @param metrics A named list of function, expressions or function names.
#' @param ... Extra definitions for metrics to be added to the class defaults
#'
#' @return An object, generally of class \code{\link{FLQuants}}.
#'
#' @name metrics
#' @rdname metrics
#' @aliases metrics metrics-methods
#'
#' @author The FLR Team
#' @seealso \link{FLComp}, \link{FLStock}, \link{FLBiol}
#' @keywords methods
#' @md
setGeneric("metrics", function(object, metrics, ...)
  standardGeneric("metrics")) # }}}

# srparams, srmodel for FLBiolcpp
setGeneric("srmodel", function(object, ...)
  standardGeneric("srmodel"))
setGeneric("srmodel<-", function(object, ..., value)
  standardGeneric("srmodel<-"))

setGeneric("srparams", function(object, ...)
  standardGeneric("srparams"))
setGeneric("srparams<-", function(object, ..., value)
  standardGeneric("srparams<-"))

setGeneric("vb", function(x, sel, ...) stadardGeneric("vb"))

setGeneric("bias", function(x) standardGeneric("bias"))

setGeneric("corrected", function(x) standardGeneric("corrected"))

setGeneric("FLQuantJK", function(object, orig) standardGeneric("FLQuantJK"))

setGeneric("FLParJK", function(object, orig) standardGeneric("FLParJK"))

#' @rdname operators
#' @aliases %=%
#' @param object An object whose values are replaced.
#' @param value The replacement value, a `numeric`, `FLPar` or `FLArray`.
setGeneric("%=%", function(object, value) standardGeneric("%=%"))

# msy {{{

#' msy: A series of methods to extract or compute MSY-based reference points
#'
#' Reference points based on equilibirum calculations of Maximum Sustainable
#' Yield (MSY) are computed by various FLR packages. The methods' generics are
#' defined here for convenience. Please refer to the help pages of particular
#' methods for further details
#'
#' @details The four methods provide the following parameter estimates:
#'   * `msy` Maximum Sustainable Yield (MSY)
#'   * `fmsy` Fishing mortality level expected to produce on average MSY
#'   * `bmsy` Total biomass that should produce MSY
#'   * `sbmsy` Spawning biomass that should produce MSY
#'
#' @param x An input object from which to extract or compute a reference point
#' @param ... Further arguments passed to methods.
#'
#' @return A value for the requested reference point, 'FLPar'
#'
#' @name msy
#' @rdname msy-methods
#' @aliases msy msy-methods
#' @md
#'
#' @author The FLR Team
#' @seealso [`FLPar`]
#' @keywords methods

setGeneric("msy", function(x, ...) standardGeneric("msy"))

#' @rdname msy-methods
#' @aliases bmsy bmsy-methods
setGeneric("bmsy", function(x, ...) standardGeneric("bmsy"))

#' @rdname msy-methods
#' @aliases sbmsy sbmsy-methods
setGeneric("sbmsy", function(x, ...) standardGeneric("sbmsy"))

#' @rdname msy-methods
#' @aliases fmsy fmsy-methods
setGeneric("fmsy", function(x, ...) standardGeneric("fmsy")) # }}}

setGeneric("rnoise", function(n, len, ...) standardGeneric("rnoise"))
setGeneric("rlnoise", function(n, len, ...) standardGeneric("rlnoise"))

# slim {{{

#' Drop unnecesary 'iters'
#'
#' Objects of FLR classes can vary in the length along the sixth dimension
#' in any slot of class [FLQuant]. This reduces object size and memory
#' usage. If an object has been extended fully, for example by using 
#' \code{\link[=propagate]{propagate}}, we can slim down the object by reducing
#' any slot where all iters are identical and keeping only yhe first *iter*.
#'
#' The test for whether an slot can be slimmed is based on checking if the sum
#' of the variance along the 6th dimensions is equal to zero.
#'
#' @param object A complex **FLR** object to slim down.
#' @param ... Further arguments passed to methods.
#'
#' @return An object of the same class as the input.
#'
#' @name slim
#' @rdname slim
#' @aliases slim slim-methods
#'
#' @author The FLR Team
#' @seealso [FLQuant] \code{\link[=propagate]{propagate}}
#' @keywords methods
#' @md

setGeneric("slim", function(object, ...) standardGeneric("slim")) # }}}

# simplify {{{

#' Aggregate or select along unwanted dimensions
#'
#' Objects of many FLR classes might be aggregated along the "unit", "season",
#' and/or "area" dimensions according to the type of data they contain.
#' @param object A complex **FLR** object to aggregate.
#' @param dims Dimensions to remove, among `"unit"`, `"season"` and `"area"`.
#' @param harvest Logical; if `TRUE`, the harvest slot is recomputed from catch and stock numbers.
#' @param ... Further arguments passed to methods.
#'
#' @return An object of the same class as the input.
#'
#' @name simplify
#' @rdname simplify
#' @aliases simplify simplify-methods
#'
#' @author The FLR Team
#' @keywords methods
#' @md

setGeneric("simplify", function(object, ...) standardGeneric("simplify")) # }}}

# verify {{{

#' Verify FLR objects
#'
#' Verifies the content of FLR objects according to a set of rules
#'
#' Classes' validity functions generally check the structure and dimensions of
#' objects and their component slots. But some checks on the data content of
#' objects is often required. The various verify methods implement both a system
#' to create *rules* that an object is expected to pass, and a minimum standard
#' set of rules for each defined class
#'
#' The data.frame output by the method when `report=TRUE` contains one row per
#' rule and the following columns:
#' - *name*, the rule name
#' - *items*, number of comparisons carried out
#' - *passes*, number of *TRUE* values
#' - *fails*, number of *FALSE* values
#' - *NAs*, number of logical NAs
#' - *valid*, are all values *TRUE*?
#' - *rule*, the expression being evaluated 
#'
#' Additional rules can be specify in a call to *verify*, in one of two forms.
#' Simple rules can be defined as a formula involving methods defined for the
#' class. A rule such as `highm = ~ m < 2` will check if values in the *m* slot are
#' higher than 2 and return a logical *FLQuant*.
#'
#' Some rules cannot simply use existing methods or functions, for example those
#' operating on all slots of the object, or requiring additional computations.
#' In this case, the argument to *verify* can be a list, with an element named
#' *rule* of class *formula* and where test is defined. The test then calls for
#' a new function, defined as another element of the list, and which will be used
#' by verify when evaluating the set of rules. See below for examples.
#'
#' @name verify
#' @rdname verify
#' @param object An object of any FLR class for which the method has been defined
#' @param ... Additional rules to be tested, as a formula or list. See details
#' @param report Should the standard data.frame report be output (if TRUE) or a single logical value for all tests?
#' @return A data.frame with the results of applying those rules, or a single logical value, if report=FALSE
#' @author The FLR Team
#' @keywords methods
#' @md
#' @examples
#' # Verifying a new rule for an FLSR object
#' data(nsher)
#' # rule: are all recruitment values greater than 0?
#' verify(nsher, rec=~rec > 0)
#'
#' # Define rule calling its own function
#' data(ple4)
#' # rule: ssb is less
#' verify(ple4, ssbstock = ~ssb < stock)

setGeneric("verify", function(object, ...) standardGeneric("verify"))
# }}}

# ruleset {{{

#' Set of verify rules for an FLR class
#'
#' Returns a set of standard rules to be used by the verify method for an
#' object of a given class.
#'
#' @name ruleset
#' @rdname ruleset
#' @param object An object of any FLR class for which the method has been defined.
#' @param ... Names of positions in the standard list to subset.
#' @return A named list containing the rules defined for for the class object belongs to.
#' @author The FLR Team
#' @keywords methods
#' @md
setGeneric("ruleset", function(object, ...) standardGeneric("ruleset"))
# }}}

# fwdWindow {{{

#' Extend a FLR object along the year dimension and set future assumed values
#'
#' Objects to be projected into the future are extended until an end year, and
#' the values of certain quantities, usually assume constant, are set following
#' different mechanisms.
#'
#' @name fwdWindow
#' @rdname fwdWindow
#' @param x The FLR object to extend.
#' @param y A second object from which information is taken.
#' @param ... Further arguments passed to methods.
#' @return An object of the same class as 'x'.
#' @seealso [window()]
#' @author The FLR Team.
#' @keywords methods
#' @md
setGeneric("fwdWindow", function(x, y, ...) standardGeneric("fwdWindow"))
# }}}

# refpts
setGeneric("refpts", function(object, ...)
		standardGeneric("refpts"))

setGeneric("refpts<-", function(object, ..., value)
		standardGeneric("refpts<-"))

# dbind {{{

#' Methods for binding objects of array classes along a given dimension
#'
#' These methods can bind two or more objects of array-based classes
#' (e.g. FLQuant), along the specified dimension.
#'
#' The objects to bind must contain the same dimmames in all dimensions other
#' than that used to bind, while dimnames in the selected one must differ. See
#' the examples below for correct and incorrect uses.
#'
#' Object are bound in the order they are provided, with no attempt to sort
#' according to the dimnames of the chosen dimension.
#'
#' The implementation is based around a single method (*dbind*), that operates
#' along the dimension position or name indicated by the *dim* argument. A
#' series of shortcut functions call the method for specific dimensions, with
#' names related to the dimensions name they operate on (e.g. ybind for *year*).
#'
#' @param x First object to bind
#' @param y Second object to bind
#' @param ... Other objects to bind
#'
#' @return An object of the same class as the inputs
#'
#' @name dbind
#' @rdname dbind-methods
#' @aliases dbind dbind-methods
#'
#' @author Iago Mosqueira (EC JRC)
#' @seealso [`FLQuant`] [`FLArray`]
#' @keywords methods
#' @md

setGeneric("dbind", function(x, y, ...)
		standardGeneric("dbind")) # }}}

# compare {{{

#' A method for comparing FLR objects
#'
#' Comparisons of complete objects of FLR classes can be carried out and
#' a report table is generated to better identify differences. Comparisons
#' do not substitute but complement those provided by R's all.equal and
#' identical.
#'
#' @param result First element in comparison, result of method or operation.
#' @param target Second element, desired output.
#' @param ... Further arguments passed to methods.
#'
#' @return A table of comparisons, of class data.frame.
#'
#' @name compare
#' @rdname compare-methods
#'
#' @author Iago Mosqueira (WMR)
#' @keywords methods
#' @md
setGeneric("compare", function(result, target, ...)
  standardGeneric("compare")) # }}}

# standardUnits {{{

#' @title Standard units of measurement for a complex class object
#'
#' @description Returns values for the *units* of each *FLQuant* slot according to the
#' standard adopted by the FLR Team for the supplied class.
#'
#' @param object for which the standard *units* are to be returned
#' @param ... Further arguments passed to methods.
#' @return A list with the corresponding *units* value for each slot
#'
#' @name standardUnits
#' @rdname standardUnits-methods
#' @author The FLR Team
#' @seealso [`units-FLCore`]
#' @keywords methods
#' @md

setGeneric("standardUnits", function(object, ...)
  standardGeneric("standardUnits"))

#' @rdname standardUnits-methods

setMethod("standardUnits", signature(object="character"),
  function(object, ...) {
    standardUnits(new(object))
  })

# }}}

# setPlusGroup
setGeneric("setPlusGroup", function(x, plusgroup, ...)
standardGeneric("setPlusGroup"))

#' Divide an object into a list of its parts
#'
#' Splits an `FLComp`, `FLPar` or `FLQuant` object into a list of objects, one
#' per name, along the iterations (`FLComp`), a parameter dimension (`FLPar`) or
#' the iteration dimension (`FLQuant`).
#'
#' @name divide
#' @rdname divide
#' @param object An `FLComp`, `FLPar` or `FLQuant` object to divide.
#' @param dim Dimension along which to divide, by name or index. Defaults to 1
#'   for `FLPar` and to 6 (the iterations) for `FLQuant`. Not used by `FLComp`.
#' @param names Names of the parts returned. Defaults to the iterations for
#'   `FLComp`, and to the dimnames along `dim` for `FLPar` and `FLQuant`.
#' @param ... Further arguments passed to methods; not used by the methods.
#' @return A list of objects of the plural class (`FLPars`, `FLQuants`) or of
#'   the same class as `object`.
#' @author The FLR Team
#' @keywords methods
#' @md
# divide
setGeneric("divide", function(object, ...)
		standardGeneric("divide"))

# join {{{

#' Joins objects along a dimensions where dimnames differ
#'
#' FLQuant objects are joined along a single dimension, on which dimnames
#' are different. This is the reverse operation to divide.
#'
#' @param x An object to join
#' @param y An object to join
#' @param ... Further arguments passed to methods.
#' @return A single object
#' @author Iago Mosqueira (WMR)
#' @keywords methods
#' @md

setGeneric("join", function(x, y, ...)
		standardGeneric("join"))

# }}}

# production {{{

#' Returns the computed yearly production
#'
#' @param object An object with biomass and catch data.
#' @param ... Further arguments passed to methods.
#' @return The production by year, of class FLQuant.
#' @name production
#' @author Laurie Kell (Sea++), Iago Mosqueira (WMR)
#' @keywords methods
#' @md

setGeneric("production", function(object, ...)
  standardGeneric("production"))
# }}}

# properties {{{

#' Returns a series of properties of the fisheries element represented by the class.
#'
#' @param object An object from which properties can be extracted.
#' @param ... Further arguments passed to methods.
#' @return The correspodning properties, an FLPar.
#' @name properties
#' @author Laurie Kell (Sea++), Iago Mosqueira (WMR)
#' @keywords methods
#' @md

setGeneric("properties", function(object, ...)
  standardGeneric("properties"))
# }}}`

# adjust
setGeneric("adjust", function(object, ...)
		standardGeneric("adjust"))

# computeQ
setGeneric("computeQ", function(indices, stock, fit, ...)
  standardGeneric('computeQ'))

# rec.hat
setGeneric("rec.hat", function(object, ...)
  standardGeneric('rec.hat'))

# group {{{

#' Group objects over some index by applying a function over a single dimension
#'
#' Array objects (e.g. FLQuant or FLQuants) are divided along a single
#' dimnension following a given index or expression, an aggregating
#' function is applied to each subset, and the results are joined again.
#' Data can be added, for example, by decade or for two age groups.
#'
#' @param x An object to group.
#' @param FUN A function to apply along the chosen dimension, defaults to 'sum'.
#' @param ... An expression or indexing vector, named as the chosen dimension. Extra arguments to FUN can also be provided, but cannmot match names in x.
#' @return A single object with reduced dimensionality.
#' @author Iago Mosqueira (WMR)
#' @keywords methods
#' @md
#' @examples
#' data(ple4)

setGeneric("group", function(x, FUN, ...)
		standardGeneric("group"))
# }}}

# acc {{{

#' Catch curve estimates of total mortality at age (Z)
#'
#' @rdname aac
#' @param object An input object of the right class
#' @param ... Further arguments passed to methods.
#' @examples
#' data(ple4)

setGeneric("acc", function(object, ...)
		standardGeneric("acc"))
# }}}

setGeneric("ages", function(object, ...)
		standardGeneric("ages"))

setGeneric("ageopt", function(object, ...)
  standardGeneric("ageopt"))

setGeneric("deviances", function(object, ...) standardGeneric("deviances"))
setGeneric("deviances<-", function(object, ..., value)
  standardGeneric("deviances<-"))

setGeneric("discards.ratio", function(object, ...) standardGeneric("discards.ratio"))
setGeneric("discards.ratio<-", function(object, ..., value) standardGeneric("discards.ratio<-"))

setGeneric("control", function(object, ...) standardGeneric("control"))
setGeneric("control<-", function(object, ..., value) standardGeneric("control<-"))

setGeneric("se", function(x, ...) standardGeneric("se"))

setGeneric("biomass", function(x, ...) standardGeneric("biomass"))

setGeneric("depletion", function(x, ...) standardGeneric("depletion"))

setGeneric("exb", function(x, ...) standardGeneric("exb"))

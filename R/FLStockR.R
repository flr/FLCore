# FLStockR.R - DESC
# FLCore/R/FLStockR.R

# Copyright 2003-2026 FLR Team. Distributed under the GPL 2 or later
# Maintainer: Iago MOSQUEIRA (WMR) <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2

# FLStockR class {{{

#' Class FLStockR
#'
#' An \code{FLStock} extended with reference points and a stock-recruitment
#' relationship, allowing the computation of biological reference points and
#' stock depletion directly from the stock object.
#'
#' @name FLStockR
#' @aliases FLStockR-class
#' @aliases catch,FLStockR-method catch<-,FLStockR,FLQuant-method catch<-,FLStockR,FLQuants-method catch<-,FLStockR,numeric-method
#' @aliases catch.n,FLStockR-method catch.n<-,FLStockR,FLQuant-method catch.n<-,FLStockR,numeric-method
#' @aliases catch.wt,FLStockR-method catch.wt<-,FLStockR,FLQuant-method catch.wt<-,FLStockR,numeric-method
#' @aliases discards,FLStockR-method discards<-,FLStockR,FLQuant-method discards<-,FLStockR,numeric-method
#' @aliases discards.n,FLStockR-method discards.n<-,FLStockR,FLQuant-method discards.n<-,FLStockR,numeric-method
#' @aliases discards.wt,FLStockR-method discards.wt<-,FLStockR,FLQuant-method discards.wt<-,FLStockR,numeric-method
#' @aliases landings,FLStockR-method landings<-,FLStockR,FLQuant-method landings<-,FLStockR,numeric-method
#' @aliases landings.n,FLStockR-method landings.n<-,FLStockR,FLQuant-method landings.n<-,FLStockR,numeric-method
#' @aliases landings.wt,FLStockR-method landings.wt<-,FLStockR,FLQuant-method landings.wt<-,FLStockR,numeric-method
#' @aliases stock,FLStockR-method stock<-,FLStockR,FLQuant-method stock<-,FLStockR,numeric-method
#' @aliases stock.n,FLStockR-method stock.n<-,FLStockR,FLQuant-method stock.n<-,FLStockR,numeric-method
#' @aliases stock.wt,FLStockR-method stock.wt<-,FLStockR,FLQuant-method stock.wt<-,FLStockR,numeric-method
#' @aliases m,FLStockR-method m<-,FLStockR,FLQuant-method m<-,FLStockR,numeric-method
#' @aliases mat,FLStockR-method mat<-,FLStockR,FLQuant-method mat<-,FLStockR,numeric-method
#' @aliases harvest<-,FLStockR,character-method harvest<-,FLStockR,FLQuant-method harvest<-,FLStockR,numeric-method
#' @aliases harvest.spwn,FLStockR-method harvest.spwn<-,FLStockR,FLQuant-method harvest.spwn<-,FLStockR,numeric-method
#' @aliases m.spwn,FLStockR-method m.spwn<-,FLStockR,FLQuant-method m.spwn<-,FLStockR,numeric-method
#' @aliases name,FLStockR-method name<-,FLStockR,character-method desc,FLStockR-method desc<-,FLStockR,character-method range,FLStockR-method
#' @docType class
#' @section Slots: \describe{
#'  \item{catch}{Inherited from \code{FLStock}.}
#'  \item{catch.n}{Inherited from \code{FLStock}.}
#'  \item{catch.wt}{Inherited from \code{FLStock}.}
#'  \item{desc}{Inherited from \code{FLStock}.}
#'  \item{discards}{Inherited from \code{FLStock}.}
#'  \item{discards.n}{Inherited from \code{FLStock}.}
#'  \item{discards.wt}{Inherited from \code{FLStock}.}
#'  \item{harvest}{Inherited from \code{FLStock}.}
#'  \item{harvest.spwn}{Inherited from \code{FLStock}.}
#'  \item{landings}{Inherited from \code{FLStock}.}
#'  \item{landings.n}{Inherited from \code{FLStock}.}
#'  \item{landings.wt}{Inherited from \code{FLStock}.}
#'  \item{m}{Inherited from \code{FLStock}.}
#'  \item{m.spwn}{Inherited from \code{FLStock}.}
#'  \item{mat}{Inherited from \code{FLStock}.}
#'  \item{name}{Inherited from \code{FLStock}.}
#'  \item{range}{Inherited from \code{FLStock}.}
#'  \item{stock}{Inherited from \code{FLStock}.}
#'  \item{stock.n}{Inherited from \code{FLStock}.}
#'  \item{stock.wt}{Inherited from \code{FLStock}.}
#'  \item{refpts}{Biological reference points. \code{FLPar}.}
#'  \item{sr}{Stock-recruitment relationship. \code{predictModel}.}
#' }
#' @seealso \code{\link{FLStock}}, \code{\link{FLPar}}, \code{\link{predictModel}}
#' @examples
#' data(ple4)
#' object <- FLStockR(ple4, refpts=FLPar(BMSY=150000, SB0=1.74e6),
#'   sr=predictModel(model=rec~a*ssb/(b+ssb), params=FLPar(a=1155334, b=56040)))
setClass("FLStockR", representation(
  "FLStock",
  refpts="FLPar",
  sr="predictModel"))

# }}}

# Constructors {{{

#' @rdname FLStockR
#' @aliases FLStockR FLStockR-methods
#' @param object An object of class `FLStockR`, or an object from which it is built.
#' @param ... Further arguments passed to methods.
#' @param slot For `sr()`, name of a slot of the stock-recruitment `predictModel` to return; if missing, the whole `predictModel` is returned.
#' @param value Replacement value: an `FLPar` of reference points for `refpts<-`, or for `sr<-` a `predictModel`, an `FLPar` of parameters, a model `formula`, or `FLQuants` of values.
setGeneric('FLStockR', function(object, ...) standardGeneric('FLStockR'))

#' @examples
#' data(ple4)
#' stk <- FLStockR(ple4, refpts=FLPar(FMSY=0.275, SBMSY=7.33e05),
#'   sr=predictModel(model=rec~a*ssb/(b+ssb), params=FLPar(a=1155334, b=56040)))
#' refpts(stk)
#' @rdname FLStockR
#' @aliases FLStockR,FLStock-method

setMethod("FLStockR", signature(object="FLStock"),
  function(object, ...) {

    args <- list(...)

    if(!is.null(args$sr) & is(args$sr, "FLSR"))
      args$sr <- as(args$sr, "predictModel")

    do.call("new", c(list(Class="FLStockR"), c(object, args)))

  }
)

#' @examples
#' # Objects can be constructed from individual slots
#' stkc <- FLStockR(catch.n(ple4), refpts=FLPar(FMSY=0.275, SBMSY=7.33e05))
#' @rdname FLStockR
#' @aliases FLStockR,ANY-method

setMethod("FLStockR", signature(object="ANY"),
  function(object, ...) {

    args <- c(list(object=object), list(...))
    
    if(!is.null(args$sr) & is(args$sr, "FLSR"))
      args$sr <- as(args$sr, "predictModel")
    
    idr <- names(args) %in% c("refpts", "sr")

    stk <- do.call("FLStock", args[!idr])

    out <- do.call("new", c(list(Class="FLStockR", stk), args[idr]))

    return(out)

  }
)

#' @examples
#' FLStockR(catch.n=catch.n(ple4), refpts=FLPar(FMSY=0.21))
#' @rdname FLStockR
#' @aliases FLStockR,missing-method

setMethod("FLStockR", signature(object="missing"),
  function(...) {

    args <- list(...)
    
    idr <- names(args) %in% c("refpts", "sr")

    stk <- do.call("FLStock", args[!idr])

    out <- do.call("new", c(list(Class="FLStockR", stk), args[idr]))

    return(out)

  }
)

# }}}

# Accessors {{{

#' @rdname FLStockR
#' @aliases refpts,FLStockR-method

setMethod("refpts", signature(object="FLStockR"),
  function(object) {
    return(object@refpts)
  }
)

#' @rdname FLStockR
#' @aliases refpts<-,FLStockR,FLPar-method

setReplaceMethod("refpts", signature(object="FLStockR", value="FLPar"),
  function(object, value) {
    object@refpts <- value
    return(object)
  }
)

#' @rdname FLStockR
#' @details If `refpts<-` is called on an `FLStock` object, it will be coerced to an `FLStockR` object with the specified reference points.
#' @examples
#' refpts(ple4) <- FLPar(FMSY=0.275, SBMSY=7.33e05)
#' is(ple4, "FLStockR")
#' refpts(ple4)

setReplaceMethod("refpts", signature(object="FLStock", value="FLPar"),
  function(object, value) {
    object <- FLStockR(object, refpts=value)
    return(object)
  }
)
#' @rdname FLStockR
#' @aliases sr,FLStockR-method

setMethod("sr", signature(object="FLStockR"),
  function(object, slot="missing") {
    if(missing(slot))
      return(object@sr)
    else
      return(slot(object@sr, slot))
  }
)

#' @rdname FLStockR
#' @aliases sr<-,FLStockR,predictModel-method

setReplaceMethod("sr", signature(object="FLStockR", value="predictModel"),
  function(object, value) {
      object@sr <- value
    return(object)
  }
)

#' @rdname FLStockR
#' @details If `sr<-` is called on an `FLStock` object with a `predictModel`, it will be coerced to an `FLStockR` object with the specified `sr` slot.

setReplaceMethod("sr", signature(object="FLStock", value="predictModel"),
  function(object, value) {
    object <- FLStockR(object, sr=value)
    return(object)
  }
)

#' @rdname FLStockR
#' @aliases sr<-,FLStockR,FLPar-method

setReplaceMethod("sr", signature(object="FLStockR", value="FLPar"),
  function(object, value) {
      object@sr@params <- value
    return(object)
  }
)

#' @rdname FLStockR
#' @aliases sr<-,FLStockR,formula-method
setReplaceMethod("sr", signature(object="FLStockR", value="formula"),
  function(object, value) {
      object@sr@model <- value
    return(object)
  }
)

#' @rdname FLStockR
#' @aliases sr<-,FLStockR,FLQuants-method
setReplaceMethod("sr", signature(object="FLStockR", value="FLQuants"),
  function(object, value) {
    
    object@sr@.Data <- value
    names(object@sr) <- names(value)

    return(object)
  }
)
# }}}

# coerce {{{
setAs('FLStockR', 'FLStock',
  function(from) {

    res <- FLStock()
    for(i in slotNames(res))
      slot(res, i) <- slot(from, i)

    return(res)
  })
# }}}

# depletion {{{

setMethod("depletion", signature(x="FLStockR"),
  function(x, B0=refpts(x)$B0) {
    if(is.character(B0))
      B0 <- refpts(x)[B0,]

    return(unitSums(ssb(x)) / c(B0))
  }
)
# }}}

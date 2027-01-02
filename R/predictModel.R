# predictModel.R - DESC
# FLCore/R/predictModel.R

# Copyright 2015-2023 Iago Mosqueira. Distributed under the GPL 2.
# Maintainer: Iago Mosqueira, EC JRC G03

# class predictModel: model + data + params {{{

#' A model and its inputs for prediction
#'
#' A `predictModel` object stores a model formula, its parameters and optional
#' input data. It can be used directly with [predict()] or stored in another
#' FLR object to represent a process such as recruitment, maturity or
#' fecundity.
#'
#' The class extends [FLQuants], with its elements representing named
#' [FLQuant] model inputs. Model parameters are stored separately in an
#' [FLPar]. The formula can refer to names from both the inputs and
#' parameters. When evaluated in the context of another FLR object, it can
#' also use values supplied by that object through [evalPredictModel()].
#'
#' @name predictModel
#' @rdname predictModel
#' @aliases predictModel-class predictModel-methods
#' @docType class
#'
#' @param object For `predictModel()`, an [FLQuants] containing model inputs,
#'   or missing. For accessors, replacement methods and `predict()`, a
#'   `predictModel` object.
#' @param model A formula defining the model; a character string naming a
#'   model-generating function; a function returning a list with a `model`
#'   element; or such a list. If `object` is supplied and `model` is missing,
#'   the constructor uses `~NA`.
#' @param params An [FLPar] containing model parameters. Defaults to
#'   `FLPar()` in the constructor methods that accept this argument.
#' @param ... Additional arguments. For construction without `object`,
#'   named [FLQuant] objects are collected as model inputs and remaining
#'   arguments are passed to the selected constructor method. For `predict()`,
#'   additional model inputs and parameters can be supplied.
#' @param value Replacement value. A formula for `model<-` or an [FLPar]
#'   for `params<-`.
#'
#' @slot .Data A list of [FLQuant] model inputs, inherited from [FLQuants].
#'   Elements are normally named to match variables used in the model formula.
#' @slot model A formula defining the model expression. Its environment is
#'   set to `emptyenv()` by the constructor and replacement method.
#' @slot params An [FLPar] containing the parameters used by the model.
#' @slot names Names associated with the elements of the inherited [FLQuants]
#'   list.
#' @slot desc Descriptions associated with the elements of the inherited
#'   [FLQuants] list.
#' @slot lock Lock information inherited from [FLQuants].
#'
#' @return `predictModel()` returns a `predictModel` object.
#'   `model()` returns the stored formula and `params()` returns the stored
#'   [FLPar]. `predict()` evaluates the model and normally returns an
#'   [FLQuant]. Replacement methods return the modified object.
#'
#' @section Construction:
#'
#' Model inputs can be supplied as an [FLQuants] through `object`, or as
#' named [FLQuant] arguments when `object` is missing.
#'
#' A formula can be supplied directly through `model`. Alternatively, a
#' character string or function can identify a model-generating function.
#' These are called without arguments and are expected to return a list
#' containing a `model` element. A list with a `model` element can also be
#' supplied directly.
#'
#' Other elements returned by a model-generating function or supplied in
#' its list are not used to initialise `params`. Parameters must be
#' supplied separately through `params`.
#'
#' The formula environment is set to `emptyenv()` during construction
#' and when replacing the formula. Consequently, evaluation must rely on
#' the model inputs, parameters and additional values supplied at
#' evaluation time rather than variables captured in the original
#' formula environment.
#'
#' @section Accessors and prediction:
#'
#' Use `model()` and `params()` to retrieve the stored formula and
#' parameters. They can be replaced independently using
#' `model(object) <- value` and `params(object) <- value`.
#'
#' Model inputs are stored as elements of the inherited [FLQuants] list
#' and can be inspected using `names()` and `[[`.
#'
#' `predict()` evaluates the right-hand side of the stored formula using
#' the model inputs, parameters and supported additional arguments.
#' Evaluation is performed separately for each iteration, and the
#' resulting [FLQuant] objects are combined.
#'
#' [evalPredictModel()] provides a separate mechanism for evaluating a
#' `predictModel` in the context of an enclosing FLR object.
#'
#' @section Validity:
#'
#' `predictModel` inherits the validity checks of [FLQuants], which
#' require its list elements to be valid [FLQuant] objects.
#' The class additionally declares `model` as a formula and `params`
#' as an [FLPar].
#'
#' No class-specific validity check ensures that every variable in
#' the formula has a corresponding input or parameter. Therefore,
#' an object can be structurally valid without necessarily being
#' ready for prediction.
#'
#' @section Related methods:
#'
#' `show()` displays the model inputs, formula and parameters.
#' Other inherited operations include subsetting, `summary()`,
#' `iter()`, `propagate()`, `window()` and `trim()`. See the
#' corresponding documentation for method-specific behaviour.
#'
#' @examples
#' # A model with two parameters
#' bh <- predictModel(model=~a*b*ssb/(b+ssb),
#'   params=FLPar(a=0.5, b=1000))
#' 
#' predict(bh, ssb=FLQuant(rlnorm(10, 12, 0.2)))
#' 
#' params(bh)
#' 
#' model(bh)
#' 
#' # Replacement of parameters
#' params(bh) <- FLPar(a=2, b=1200)
#' predict(bh, ssb=FLQuant(rlnorm(10, 12, 20)))
#' @seealso
#' [FLQuants()], [FLPar()], [FLBiol()]
#' @author The FLR Team
#' @keywords classes

setClass('predictModel',
	contains='FLQuants',
	representation(params='FLPar', model='formula'),
    prototype(FLQuants(), params=FLPar(), model=as.formula("~NA",
    env=emptyenv()))) # }}}

# predictModel() {{{

#' @rdname predictModel
#' @examples
#' # predictModel, signature(object="FLQuants", model="formula")
#' inp <- FLQuants(ssb=FLQuant(c(100, 200, 400), dimnames=list(year=2000:2002)))
#' pm <- predictModel(inp, model=rec~a*ssb, params=FLPar(a=2))
#' predict(pm)

setMethod('predictModel', signature(object='FLQuants', model="formula"),
	function(object, model, params=FLPar()) {
	
  # CREATE object
	res <- new("predictModel", object, model=model, params=params)

  # DROP model environment
  environment(res@model) <- emptyenv()  # changed
	
	return(res)
	}
)

#' @rdname predictModel
#' @examples
#' # predictModel, signature(object="FLQuants", model="missing")
#' # Inputs only, the model is ~NA
#' predictModel(inp)

setMethod('predictModel', signature(object='FLQuants', model="missing"),
	function(object, params=FLPar()) {

	# CREATE object
  return(predictModel(object=object, model=~NA, params=params))
	}
)

#' @rdname predictModel
#' @examples
#' # predictModel, signature(object="FLQuants", model="character")
#' pm <- predictModel(inp, model="bevholt", params=FLPar(a=500, b=100))
#' predict(pm)

setMethod('predictModel', signature(object='FLQuants', model="character"),
	function(object, model, params=FLPar()) {

  # GET model from function
  model <- do.call(model, list())$model

	# CREATE object
  return(predictModel(object=object, model=model, params=params))
	}
)

#' @rdname predictModel
#' @examples
#' # predictModel, signature(object="FLQuants", model="function")
#' pm <- predictModel(inp, model=ricker, params=FLPar(a=2, b=0.001))
#' predict(pm)

setMethod('predictModel', signature(object='FLQuants', model="function"),
	function(object, model, params=FLPar()) {

  # GET model from function
  model <- do.call(model, list())$model

	# CREATE object
  return(predictModel(object=object, model=model, params=params))
	}
)

#' @rdname predictModel
#' @examples
#' # predictModel, signature(object="FLQuants", model="list")
#' pm <- predictModel(inp, model=bevholt(), params=FLPar(a=500, b=100))
#' model(pm)

setMethod('predictModel', signature(object='FLQuants', model="list"),
	function(object, model, params=FLPar()) {

  model <- model$model
	# CREATE object
  return(predictModel(object=object, model=model, params=params))
	}
)

#' @rdname predictModel
#' @examples
#' # predictModel, signature(object="missing", model="ANY")
#' # Named FLQuant objects become the inputs
#' pm <- predictModel(ssb=inp$ssb, model=rec~a*ssb, params=FLPar(a=2))
#' names(pm)
#' # No inputs at all
#' predictModel(model=bevholt, params=FLPar(a=500, b=100))

setMethod('predictModel', signature(object="missing", model="ANY"),
  function(object, model, ...) {

    args <- list(...)

    # PARSE for named FLQuant(s)
    if(length(args) > 0) {
      cls <- unlist(lapply(args, is, 'FLQuant'))
      fqs <- do.call('FLQuants', args[cls])
      args <- c(list(object=fqs), args[!cls])
    } else {
      args <- list(object=FLQuants())
    }

    # CREATE object
    res <- do.call('predictModel', c(args, list(model=model)))  # changed

    return(res)
  }
) 

#' @rdname predictModel
setMethod('predict', signature(object='predictModel'),
	function(object, ...) {

    # SPLIT params in FLPars  
    pars <- dimnames(params(object))$params
    if(!all(pars == character(1)))
      args <- setNames(lapply(pars, function(x) params(object)[x,]), nm=pars)
    else
      args <- pars

    # ADD FLQuant(s)
    args <- c(args, object)

    # ADD extra arguments
    extra <- list(...)

    # EXTRACT FLQuant elements
    exflq <- extra[unlist(lapply(extra, is, "FLQuant"))]

    # PARSE any FLPar to list
    expar <- extra[unlist(lapply(extra, is, "FLPar"))]
    if(length(expar))
      expar <- Reduce("c", lapply(expar, as, 'list'))

    # PARSE any numeric to FLQuant
    exnum <- extra[unlist(lapply(extra, is, "numeric"))]
    if(length(exnum))
      exnum <- lapply(exnum, as, 'FLQuant')

    args <- c(args, exflq, expar, exnum)

    # SUBSET args in formula
    fargs <- all.vars(object@model[[length(object@model)]])
    args <- args[fargs]

    # No. iters
    nits <- unlist(lapply(args, function(x) dims(x)$iter))

    if(length(unique(nits[nits > 1])) > 1)
      warning("objects have different number of iters")

    # lapply eval(model) along iters, then combine
    return(Reduce(combine, lapply(seq(max(nits)), function(i)
      eval(object@model[[length(object@model)]], lapply(args, iter, i))))
    )
	}
)
# }}}

# model, model<- {{{
#' @rdname predictModel
setMethod('model', signature(object='predictModel'),
	function(object) {
		return(object@model)
	}
)

#' @rdname predictModel
setReplaceMethod('model', signature(object='predictModel', value='formula'),
	function(object, value) {
    environment(value) <- emptyenv()
    object@model <- value
		return(object)
	}
) # }}}

# params, params<- {{{
#' @rdname predictModel
setMethod('params', signature(object='predictModel'),
	function(object) {
		return(object@params)
	}
)

#' @rdname predictModel
setReplaceMethod('params', signature(object='predictModel', value='FLPar'),
	function(object, value) {
		object@params  <- value
		return(object)
	}
) # }}}

# summary {{{
#' @rdname summary-methods
#' @aliases summary,predictModel-method
setMethod('summary', signature(object='predictModel'),
	function(object) {

    cat('An object of class "predictModel":\n')

    # model
    cat(as.character(object@model), "\n")
    # FLQuants
    if(length(names(object)) > 0) {
      for(j in names(object)) {
        cat(substr(paste0("  ", j, "          "), start=1, stop=12),
          " : [", dim(object[[j]]),"], units = ",
          object[[j]]@units, "\n")
      }
    }
    # params
    cat("params:\n")
    par <- object@params
    cat(substr(paste0("  ", ifelse(all(sum(!is.na(par)) == 0 & dimnames(par)[[1]] == ""),
      "NA", paste(dimnames(par)[[1]], collapse=", ")),
      "           "), start=1, stop=12), " : [", dim(object@params),
      "], units = ", object@params@units, "\n")
	}
) # }}}

# [ {{{
#' @rdname Extract
#' @aliases [,predictModel,ANY,missing,ANY-method
setMethod('[', signature(x="predictModel", j="missing"),
	function(x, i, k, l, m, n, ..., drop=FALSE) {

    if(!missing(i) && missing(k) && missing(l) && missing(m) && missing(n) &&
      drop) {
      if(is.character(i)) {
        res <- FLQuants(x@.Data[match(i, names(x))])
        names(res) <- i
      } else {
        res <- FLQuants(x@.Data[i])
        names(res) <- names(x)[i]
      }
      return(res)
    }
    
    foo <- selectMethod("[", c("predictModel", "ANY", "ANY", "ANY"))

    args <- list()

		if (!missing(i))
      args <- c(args, list(i=i))
		if (!missing(k))
      args <- c(args, list(k=k))
		if (!missing(l))
      args <- c(args, list(l=l))
		if (!missing(m))
      args <- c(args, list(m=m))
		if (!missing(n))
      args <- c(args, list(n=n))

    return(do.call(foo, c(list(x=x), args)))
  })

#' @rdname Extract
setMethod('[', signature(x="predictModel"),
	function(x, i, j, k, l, m, n, ..., drop=FALSE) {
    
   args <- list()

		if (!missing(i))
      args <- c(args, list(i=i))
		if (!missing(j))
      args <- c(args, list(j=j))
		if (!missing(k))
      args <- c(args, list(k=k))
		if (!missing(l))
      args <- c(args, list(l=l))
		if (!missing(m))
      args <- c(args, list(m=m))
		if (!missing(n))
      args <- c(args, list(n=n))
    
    # SUBSET FLQuants
		x@.Data <- lapply(x@.Data, function(p) do.call("[", c(list(x=p), args)))

    # SUBSET FLPar
    dns <- names(x@.Data[[1]])
    pns <- names(x@params)[-c(1,length(dim(x@params)))]
    
    # IF subset dimnames in params
    idx <- letters[seq(9, 9+6)][match(pns, dns)]
    if(length(idx) > 0)
      x@params <- do.call("[", c(list(x=x@params),
        args[idx]))

		return(x)
	}
) # }}}

# show {{{
#' @rdname predictModel
setMethod('show', signature(object='predictModel'),
	function(object) {
		
		callNextMethod()
		cat("model: ", "\n")
		show(object@model)
		cat("\nparams: ", "\n")
		show(object@params)
	}
) # }}}

# evalPredictModel {{{

#' Evaluates a predictModel slot inside the object cointaining it
#'
#' Models in objects of the \link{predictModel} class can make use of slots and
#' methods of the FLR class in which it is contained as a slot. This function can
#' be used by methods wishing to evaluate a single `predictModel` slot in the
#' context of the class it is part of.
#'
#' @param object The FLR S4 over which the predictModel evaluation should take place
#' @param slot The predictModel object to be evaluated
#' @param ... Additional named values used when evaluating the model expression.
#'
#' @return The result of evaluating the model, usually an `FLQuant`
#'
#' @name evalPredictModel
#' @rdname evalPredictModel
#' @aliases evalPredictModel
#'
#' @author The FLR Team
#' @seealso \link{predictModel}
#' @keywords utilities
# data(ple4.biol)
# evalPredictModel(ple4.biol, slot="rec", ssb=ssb(ple4.biol))

evalPredictModel <- function(object, slot, ...) {

  # EVALUATING list
  lis <- list()

  # EXTRACT expression to evaluate
  args <- unique(all.names(slot@model[[length(slot@model)]],
    functions=FALSE))

  # (1) EXTRACT from FLQuants

  # MATCH names
  idx <- names(slot) %in% args
  
  # EXTRACT
  if(any(idx)) {
    lis <- slot@.Data[idx]
    names(lis) <- names(slot)[idx]
    
    # DROP extracted args
    args <- args[!args %in% names(lis)]
  }

  # (2) FLPar
  parnms <- dimnames(slot@params)$params
  idx <- parnms %in% args

  if(any(idx)) {
    pars <- lapply(parnms, function(x) params(slot)[x,])
    names(pars) <- parnms
    
    lis <- c(lis, pars[idx])
    
    # DROP extracted args
    args <- args[!args %in% names(lis)]
  }

  # (3) CALL methods on object (inc. accessors)
  if(length(args) > 0)
    for(i in args)
      lis[[i]] <- do.call(i, list(object))
  
  # (4) SUBSTITUTE from list(...)
  extra <- list(...)
  lis[names(extra)] <- extra

  # RETURN
  return(eval(slot@model[[length(slot@model)]], lis))
} # }}}

# .returnPredictModelSlot {{{

.returnPredictModelSlot <- function(object, what=TRUE, slot, ...) {

    # TRUE, compute
    if(isTRUE(what))
      return(evalPredictModel(object, slot=slot(object, slot), ...))
    # character, extract
    else if(is.character(what)) {
      # @model, @param
      if(any(what %in% c("model", "params")))
        return(slot(slot(object, slot), what))
      # FLQuants elements
      else if(length(what) == 1)
        return(slot(object, slot)@.Data[[names(slot(object, slot)) == what]])
      # FLQuants element
      else {
        res <- slot(object, slot)@.Data[names(slot(object, slot)) == what]
        names(res) <- what
        return(res)
      }
    } else {
      # RETURN whole predictModel
      return(slot(object, slot))
    }
} # }}}

# dims {{{
#' @rdname dims
setMethod("dims", signature(obj="predictModel"),
  function(obj) {

    dims(predict(obj))
  
  }
)# }}}

# window {{{
#' @rdname window-methods
setMethod("window", signature(x="predictModel"),
  function(x, ...) {
    x@.Data <- window(FLQuants(x@.Data), ...)
    return(x)
  }
) # }}}

# trim {{{
#' @rdname trim-methods
setMethod("trim", signature(x="predictModel"),
  function(x, ...) {
    x@.Data <- lapply(FLQuants(x@.Data), trim, ...)
    return(x)
  }
) # }}}

# propagate {{{
#' @rdname propagate
setMethod("propagate", signature(object="predictModel"),
  function(object, iter, fill.iter=TRUE) {

    # FLQuants iter
    fqi <- unlist(lapply(lapply(object, dim), "[", 6), use.names=FALSE)

    # FLPar iter
    fpi <- dim(params(object))
    fpi <- fpi[length(fpi)]

    # RETURN object if all equal to iter
    if(all(c(fqi, fpi) == iter))
      return(object)

    # CHECK single iters in object
    if(any(!c(fqi, fpi) %in% c(1, iter)))
      stop("Existing slots contain iters != to 'iter'")

    # EXPAND FLQs, if not empty
    if(!is.null(fqi)) {
      object@.Data <- lapply(object@.Data, propagate, iter, fill.iter=fill.iter)
    }

    # EXPAND FLP, if not empty
    params(object) <- propagate(params(object), iter=iter, fill.iter=fill.iter)
#    params(object) <- expand(params(object), iter=seq(1, iter),
#      fill.iter=fill.iter)

    return(object)
  }
) # }}}

# iter {{{
#' @rdname iter
setMethod("iter", signature(obj="predictModel"),
	  function(obj, iter) {
    
      res <- callNextMethod()
      obj@.Data <- res@.Data
      params(obj) <- iter(params(obj), iter)
      
      return(obj)
	  }
) # }}}

# iter<- {{{
#' @rdname iter
setMethod("iter<-", signature(object="predictModel", value="predictModel"),
	  function(object, iter, value) {
      
      # FLQuants
      object@.Data <- mapply(function(x, y) {
          iter(x, iter) <- y
          return(x)
        }, object, value, SIMPLIFY=FALSE)

      # FLPar
      iter(object@params, iter) <- value@params

      return(object)
	  }
) # }}}

# combine {{{

#' @rdname combine-methods
setMethod('combine', signature(x='predictModel', y='predictModel'),
  function(x, y, ...) {

    args <- c(list(x=x, y=y), list(...))

    x@.Data <- do.call(Map, c(f=combine, lapply(args, slot, ".Data")))
    
    x@params <- Reduce(combine, lapply(args, slot, 'params'))

    return(x)

  }
)
# }}}

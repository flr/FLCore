# FLQuantDistr - 
# FLCore/R/FLQuantDistr.R

# Copyright 2003-2016 FLR Team. Distributed under the GPL 2 or later
# Maintainer: Iago Mosqueira, EC JRC G03


# FLQuantDistr {{{

#' @rdname FLQuantDistr
#' @aliases FLQuantDistr,FLQuant,FLQuant-method
#' @param var Variance, or other measure of dispersion, as an `FLQuant` or object coercible to one.
#' @param units Units of measurement of the mean.
#' @param distr Name of the probability distribution, e.g. `"norm"`.
setMethod("FLQuantDistr", signature(object="FLQuant", var="FLQuant"),
  function(object, var, units=object@units, distr='norm') {

    res <- new('FLQuantDistr', FLQuant(object@.Data), var=var, distr=distr)
    
    # OVERRIDE 'methods' attribute assigment from object
    res@units <- units
    
    return(res)
	}
)

#' @aliases FLQuantDistr,ANY,ANY-method
setMethod("FLQuantDistr", signature(object="ANY", var="ANY"),
	function(object, var, ...) {

		# object
		object <- FLQuant(object)
		# var
		var <- FLQuant(var)

		return(FLQuantDistr(object=object, var=var, ...))
	}
)

# }}}

## show     {{{
# TODO show median(var) or [lowq-uppq]
setMethod("show", signature(object="FLQuantDistr"),
	function(object){
		cat("An object of class \"FLQuantDistr\":\n")

    v3 <- paste(format(object@.Data,digits=5),"(", format(object@var, digits=3), ")", sep="")
    print(array(v3, dim=dim(object)[1:5], dimnames=dimnames(object)[1:5]), quote=FALSE)

		cat("units: ", object@units, "\n")
		cat("distr: ", object@distr, "\n")
	}
)   # }}}

## accesors	{{{
setMethod("e", signature(x="FLQuantDistr"),
	function(x)
		return(FLQuant(x@.Data, units=units(x)))
)

setMethod("e<-", signature(x="FLQuantDistr", value="FLQuant"),
	function(x, value) {
		x@.Data <- value
		return(x)
	}
)

setMethod("var", signature(x="FLQuantDistr"),
	function(x)
		return(x@var)
)

setMethod("var<-", signature(x="FLQuantDistr", value="FLArray"),
	function(x, value) {
		x@var <- value
		return(x)
	}
)

setMethod("distr", signature(object="FLQuantDistr"),
	function(object)
		return(object@distr)
)

setMethod("distr<-", signature(object="FLQuantDistr", value="character"),
	function(object, value) {
		object@distr <- value
		return(object)
	}
) # }}}

# sd, cv {{{
setMethod("sd", signature(x="FLQuantDistr"),
	function(x, na.rm=TRUE)
		return(sqrt(var(x)))
)

setMethod("cv", signature(x="FLQuantDistr"),
	function(x)
		return(sd(x) / e(x))
) # }}}

# Arith {{{

# FLQuantDistr, FLArray
setMethod("+",
	signature(e1 = "FLQuantDistr", e2 = "FLArray"),
	function(e1, e2) {
		e1@.Data <- e1@.Data + e2
		units(e1) <- uom('+', units(e1), units(e2))
		return(e1)
	}
)

setMethod("-",
	signature(e1 = "FLQuantDistr", e2 = "FLArray"),
	function(e1, e2) {
		e1@.Data <- e1@.Data - e2
		units(e1) <- uom('-', units(e1), units(e2))
		return(e1)
	}
)
setMethod("*",
	signature(e1 = "FLQuantDistr", e2 = "FLArray"),
	function(e1, e2) {
		e1@.Data <- e1@.Data * e2@.Data
		e1@var@.Data <- e2@.Data^2 * e1@var
		units(e1) <- uom('*', units(e1), units(e2))
		return(e1)
	}
)
setMethod("/",
	signature(e1 = "FLQuantDistr", e2 = "FLArray"),
	function(e1, e2) {
		e1@.Data <- e1@.Data / e2@.Data
		e1@var@.Data <- 1/e2@.Data^2 * e1@var
		units(e1) <- uom('/', units(e1), units(e2))
		return(e1)
	}
) 

# FLQuantDistr, FLQuantDistr
setMethod("*",
	signature(e1 = "FLQuantDistr", e2 = "FLQuantDistr"),
	function(e1, e2) {

		dis <- unique(c(distr(e1), distr(e2)))

		# Both distr must be equal
		if(length(dis) > 1)
			stop ("Both objects must be of same 'distr': ", dis)

		# Both objects must be either 'norm' or 'lnorm'
		if(dis %in% c('norm', 'lnorm')) {
			var(e1)[] <- e1@.Data^2 * var(e2) + e2@.Data^2 * var(e1)
		} else {
			stop("Operation only defined for distr='norm' or 'lnorm'")
		}
		e1@.Data <- e1@.Data * e2@.Data
		units(e1) <- uom('*', units(e1), units(e2))
		
		return(e1)
	}
)

setMethod("+",
	signature(e1 = "FLQuantDistr", e2 = "FLQuantDistr"),
	function(e1, e2) {

		dis <- unique(c(distr(e1), distr(e2)))

		# Both distr must be equal
		if(length(dis) > 1)
			stop ("Both objects must be of same 'distr': ", dis)

		# Both objects must be either 'norm' or 'lnorm'
		if(dis %in% c('norm', 'lnorm')) {
			e1@var[] <- var(e1) + var(e2)
		} else {
			stop("Operation only defined for distr='norm' or 'lnorm'")
		}
		e1@.Data <- e1@.Data + e2@.Data
		units(e1) <- uom('+', units(e1), units(e2))
		
		return(e1)
	}
)

setMethod("-",
	signature(e1 = "FLQuantDistr", e2 = "FLQuantDistr"),
	function(e1, e2) {

		dis <- unique(c(distr(e1), distr(e2)))

		# Both distr must be equal
		if(length(dis) > 1)
			stop ("Both objects must be of same 'distr': ", dis)

		# Both objects must be either 'norm' or 'lnorm'
		if(dis %in% c('norm', 'lnorm')) {
			var(e1)[] <- var(e1) + var(e2)
		} else {
			stop("Operation only defined for distr='norm' or 'lnorm'")
		}
		e1@.Data <- e1@.Data - e2@.Data
		units(e1) <- uom('+', units(e1), units(e2))
		
		return(e1)
	}
) # }}}

# [ {{{

#' @rdname Extract
#' @aliases [,FLQuantDistr,ANY,ANY,ANY-method
setMethod("[", signature(x="FLQuantDistr"),
    function(x, i, j, k, l, m, n, drop=FALSE) {
	  	
			dx <- dim(x)

		  if (missing(i))
        i  <-  seq(1, dx[1])
      if (missing(j))
        j  <-  seq(1, dx[2])
      if (missing(k))
        k  <-  seq(1, dx[3])
      if (missing(l))
        l  <-  seq(1, dx[4])
      if (missing(m))
        m  <-  seq(1, dx[5])
      if (missing(n))
        n  <-  seq(1, dx[6])
			
			res <- x

			res@.Data <- do.call('[', list(x=x@.Data, i=i, j=j, k=k, l=l,
				m=m, n=n, drop=FALSE))
			res@var <- do.call('[', list(x=x@var, i=i, j=j, k=k, l=l,
				m=m, n=n, drop=FALSE))
      
      return(res)
	}
) 

#' @rdname Extract
#' @aliases [,FLQuantDistr,array,missing,missing-method
setMethod("[", signature(x="FLQuantDistr", i="array", j="missing", drop="missing"),
  function(x, i)
  {
		res <- x
		
		res@.Data <- do.call('[', list(x=e(x), i=i))
		res@var <- do.call('[', list(x=var(x), i=i))

		return(res)
  }
)


# }}}

# [<- {{{

setMethod("[<-", signature(x="FLQuantDistr", value="FLQuant"),
  function(x, i, j, k, l, m, n, ..., value) {
    x@.Data[i,j,k,l,m,n] <- value
    return(x)
  }
)
# }}}

# sums         {{{
#' @rdname dimSummaries
setMethod('yearSums', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
	return(apply(e(x),c(1,3,4,5,6), function(x, NA.RM=na.rm){ 
		z <- x[!is.na(x)]; ifelse(length(z), sum(z, na.rm=NA.RM), NA)
	}))
})

#' @rdname dimSummaries
setMethod('unitSums', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
	return(apply(e(x),c(1,2,4,5,6), function(x, NA.RM=na.rm){ 
		z <- x[!is.na(x)]; ifelse(length(z), sum(z, na.rm=NA.RM), NA)
	}))
})

#' @rdname dimSummaries
setMethod('seasonSums', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
	return(apply(e(x),c(1,2,3,5,6), function(x, NA.RM=na.rm){ 
		z <- x[!is.na(x)]; ifelse(length(z), sum(z, na.rm=NA.RM), NA)
	}))
})

#' @rdname dimSummaries
setMethod('areaSums', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
	return(apply(e(x),c(1,2,3,4,6), function(x, NA.RM=na.rm){ 
		z <- x[!is.na(x)]; ifelse(length(z), sum(z, na.rm=NA.RM), NA)
	}))
}) # }}}

# means         {{{
#' @rdname dimSummaries
setMethod('yearMeans', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
  return(apply(e(x), c(1,3:6), mean, na.rm=na.rm))
})

#' @rdname dimSummaries
setMethod('unitMeans', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
  return(apply(e(x), c(1:2,4:6), mean, na.rm=na.rm))
})

#' @rdname dimSummaries
setMethod('seasonMeans', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
  return(apply(e(x), c(1:3,6), mean, na.rm=na.rm))
})

#' @rdname dimSummaries
setMethod('areaMeans', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
  return(apply(e(x), c(1:4,6), mean, na.rm=na.rm))
})

#' @rdname dimSummaries
setMethod('iterMeans', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
  return(apply(e(x), c(1:5), mean, na.rm=na.rm))
}) # }}}

# medians {{{
#' @rdname dimSummaries
setMethod('iterMedians', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
  return(apply(e(x), c(1:5), median, na.rm=na.rm))
}) # }}}

# vars         {{{
#' @rdname dimSummaries
setMethod('quantVars', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
  return(apply(e(x), 2:6, var, na.rm=na.rm))
})

#' @rdname dimSummaries
setMethod('yearVars', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
  return(apply(e(x), c(1,3:6), var, na.rm=na.rm))
})

#' @rdname dimSummaries
setMethod('unitVars', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
  return(apply(e(x), c(1:2,4:6), var, na.rm=na.rm))
})

#' @rdname dimSummaries
setMethod('seasonVars', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
  return(apply(e(x), c(1:3,5:6), var, na.rm=na.rm))
})

#' @rdname dimSummaries
setMethod('areaVars', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
  return(apply(e(x), c(1:4,6), var, na.rm=na.rm))
})

#' @rdname dimSummaries
setMethod('iterVars', signature(x='FLQuantDistr'), function(x, na.rm=TRUE) {
  return(apply(e(x), c(1:5), var, na.rm=na.rm))
}) # }}}

# propagate {{{
#' @rdname propagate
#' @aliases propagate,FLQuantDistr-method
setMethod("propagate", signature(object="FLQuantDistr"),
  function(object, iter, fill.iter=TRUE)
  {
		dob <- dim(object)

		if(iter == dob[6])
			return(object)
		
		# CHECK no iters in object
		if(dob[6] > 1)
			stop("propagate can only extend objects with no iters")

		# fill.iter
		if(fill.iter) {
			return(FLQuantDistr( 
				array(rep(object@.Data, iter), dim=c(dob[-6], iter), dimnames=c(dimnames(object)[-6], list(iter=seq(iter)))),
				array(rep(object@var, iter), dim=c(dob[-6], iter), dimnames=c(dimnames(object)[-6], list(iter=seq(iter)))),				
				units=units(object)))
		# or NAs
		} else {
			return(FLQuantDistr( 
				array(c(object, rep(NA, prod(dob)*(iter-1))), dim=c(dim(object)[-6], iter), dimnames=c(dimnames(object)[-6], list(iter=seq(iter)))), 
				array(c(object, rep(NA, prod(dob)*(iter-1))), dim=c(dim(object)[-6], iter), dimnames=c(dimnames(object)[-6], list(iter=seq(iter)))), 
				units=units(object)))
		}
  }
) # }}}

# window           {{{
#' @rdname window-methods
#' @aliases window,FLQuantDistr-method
setMethod("window", signature(x="FLQuantDistr"),
  function(x, ...) {

    x@.Data  <- window(FLQuant(x@.Data), ...)
    x@var <- window(x@var, ...)

    return(x)
}) # }}}

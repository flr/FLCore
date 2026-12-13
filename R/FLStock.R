# FLStock.R - FLStock class and methods
# FLCore/R/FLStock.R

# Copyright 2003-2023 FLR Team. Distributed under the GPL 2 or later.
# Maintainer: Iago Mosqueira, WMR.

# FLStock()   {{{

#' @rdname FLStock
#' @aliases FLStock,FLQuant-method
setMethod('FLStock', signature(object='FLQuant'),
  function(object, plusgroup=dims(object)$max, ...) {

    args <- list(...)

    # empty object
    object[] <- NA
    units(object) <- 'NA'
    quant(object) <- 'age'
    qobject <- quantSums(object)
    dims <- dims(object)

    res <- new("FLStock",
    catch=qobject, catch.n=object, catch.wt=object,
    landings=qobject, landings.n=object, landings.wt=object,
    discards=qobject, discards.n=object, discards.wt=object,
    stock=qobject, stock.n=object, stock.wt=object,
    harvest=object, harvest.spwn=FLQuant(object, units=""),
		m=FLQuant(object, units='m'), m.spwn=FLQuant(object, units=""),
		mat=FLQuant(object, units=""),
		range = unlist(list(min=dims$min, max=dims$max, plusgroup=plusgroup,
		minyear=dims$minyear, maxyear=dims$maxyear, minfbar=dims$min,
    maxfbar=dims$max)))

    # Load given slots
  	for(i in names(args))
			slot(res, i) <- args[[i]]

		if(validObject(res))
			return(res)
		else
			stop("Invalid object created, check input FLQuant(s)")
  }
)

#' @rdname FLStock
#' @aliases FLStock,missing-method
setMethod('FLStock', signature(object='missing'),
  function(...)
  {
    args <- list(...)

    # if no FLQuant argument given, then use empty FLQuant

    slots <- unlist(lapply(args, is, 'FLQuant'))
    slots <- names(slots)[slots]
    
    flqs <- unlist(lapply(args, is, 'FLQuants'))
    flqs <- names(flqs)[flqs]

    if(length(flqs) != 0) {
       for (i in args[[flqs]])
          for (j in names(i))
             object <- i[[j]]
    }

    if(length(slots) == 0) {
      object <- FLQuant()
    } else{
      qslots <- slots[!slots %in% c('catch','stock','landings','discards')]
      if(length(qslots) > 0)
        object <- args[[qslots[1]]]
      else
        object <- args[[slots[1]]]
    }
    return(FLStock(iter(object, 1), ...))
  }
)

#' @rdname FLStock
#' @aliases FLStock,FLQuants-method
setMethod('FLStock', signature(object='FLQuants'),
  function(object, ...)
  {
    return(do.call('FLStock', object))
  }
)
# }}}

# is.FLStock	{{{

#' Is this an FLStock object?
#'
#' Checks whether an object inherits from the FLStock class.
#'
#' @param x An object to test
#'
#' @return A logical value, TRUE if x inherits from FLStock
#'
#' @author FLR Team
#' @seealso \linkS4class{FLStock}
#' @keywords classes
#' @examples
#' data(ple4)
#' is.FLStock(ple4)
#' is.FLStock(stock.n(ple4))

is.FLStock <- function(x)
	return(inherits(x, "FLStock"))
# }}}

# biomass metrics: ssb, tsb, vb, exb, biomass, _end, _start {{{

#' Biomass metrics for FLStock
#'
#' A family of functions and methods to compute different biomass quantities
#' from an \linkS4class{FLStock} object, varying in which component of the
#' stock is selected and at what point in the time step mortality is evaluated.
#'
#' All calculations use the internal \code{.biomass} workhorse, which applies
#' fishing mortality (F or harvest rate) and natural mortality proportionally
#' according to the \code{harvest.spwn} and \code{m.spwn} timing fractions.
#'
#' \describe{
#'   \item{\code{ssb}}{Spawning stock biomass at the spawning fraction of the
#'     time step, weighted by maturity-at-age. Mortality applied up to
#'     \code{harvest.spwn} and \code{m.spwn}.}
#'   \item{\code{ssb_end}}{Spawning stock biomass at the \emph{end} of the
#'     time step (\code{ph = pm = 1}): full annual F and M applied before
#'     weighting by maturity.}
#'   \item{\code{ssb_start}}{Spawning stock biomass at the \emph{start} of the
#'     time step (\code{ph = pm = 0}): no mortality applied, numbers weighted
#'     by maturity and stock weight only.}
#'   \item{\code{ssb_next}}{Projected SSB for the year immediately following
#'     the last year in the object, calculated from survivors and an assumed
#'     \code{fbar}. Weights-at-age and maturity are averaged over the last
#'     \code{wts.nyears} years; selectivity, M and spawning fractions over the
#'     last \code{fbar.nyears} years.}
#'   \item{\code{tsb}}{Total stock biomass (all ages, \code{sel = 1}) at the
#'     spawning fraction of the time step.}
#'   \item{\code{biomass_end}}{Total stock biomass at the end of the time step
#'     (\code{ph = pm = 1}, \code{sel = 1}).}
#'   \item{\code{biomass_spawn}}{Total stock biomass surviving to the spawning
#'     fraction, using the stored \code{harvest.spwn} and \code{m.spwn}
#'     slots directly.}
#'   \item{\code{vb}}{Vulnerable biomass at the \emph{start} of the time step
#'     (\code{ph = pm = 0}), using a user-supplied or default
#'     (\code{catch.sel}) selectivity.}
#'   \item{\code{exb}}{Exploitable biomass at the start of the time step,
#'     using \code{catch.sel} and \code{catch.wt} by default, or
#'     user-supplied \code{sel} and \code{wt}.}
#' }
#'
#' @param object,x An object of class \linkS4class{FLStock}.
#' @param byage Logical; if \code{TRUE} return values by age rather than
#'   summing over ages. Default \code{FALSE} (except \code{biomass_end}
#'   where it is \code{TRUE}).
#' @param byunit Logical; if \code{TRUE} return values by unit rather than
#'   summing over units. Default \code{FALSE}.
#' @param sel Selectivity-at-age as an \linkS4class{FLQuant}. Defaults to
#'   \code{catch.sel(x)} in \code{vb} and \code{exb}.
#' @param wt Weight-at-age as an \linkS4class{FLQuant}. Defaults to
#'   \code{catch.wt(x)} in \code{exb}.
#' @param time Fraction of year at which biomass is evaluated in \code{tsb};
#'   defaults to \code{m.spwn(object)}.
#' @param fbar Assumed mean fishing mortality for the projected extra year in
#'   \code{ssb_next}. Default \code{0}.
#' @param wts.nyears Number of years over which to average weights-at-age and
#'   maturity for the projected year in \code{ssb_next}. Default \code{3}.
#' @param fbar.nyears Number of years over which to average selectivity, M and
#'   spawning fractions for the projected year in \code{ssb_next}. Default \code{3}.
#' @param ... Named slot–value pairs to temporarily override slots of
#'   \code{object} before calculation (e.g. \code{m = 0.2}).
#'
#' @return An \linkS4class{FLQuant} with the requested biomass quantity.
#'   Dimensions depend on \code{byage} and \code{byunit}.
#'
#' @author FLR Team
#' @seealso \code{\link{fbar}}, \code{\link{catch}}, \linkS4class{FLStock}
#' @keywords manip
#' @name biomass_metrics
#'
#' @examples
#' data(ple4)
#'
#' # SSB at spawning fraction of the year
#' ssb(ple4)
#'
#' # SSB at start and end of the time step
#' ssb_start(ple4)
#' ssb_end(ple4)
#'
#' # Projected SSB for year after last, assuming fbar = 0.3
#' ssb_next(ple4, fbar = 0.3)
#'
#' # Total stock biomass
#' tsb(ple4)
#' biomass_end(ple4)
#' biomass_spawn(ple4)
#'
#' # Vulnerable and exploitable biomass
#' vb(ple4)
#' exb(ple4)
NULL

# .biomass
.biomass <- function(n, h, hs, m, ms, wt, sel, time=ms, byage=FALSE, byunit=FALSE) {

  # CALCULATE by harvest 'units'
  uns <- units(h)

  # FRACTIONS of F and M applied by 'time' (0-1 of the year). F is uniform from
  # start 'sh' to end 'eh', chosen so that the F fraction at m.spwn equals hs
  late <- hs <= ms
  sh <- ifelse(late, (ms - hs) / (1 - hs), 0)
  eh <- ifelse(late, 1, ms / hs)
  ph <- ifelse(time <= sh, 0, ifelse(time >= eh, 1, (time - sh) / (eh - sh)))
  pm <- ms * 0 + time

  # F
  if(uns == 'f') {
    # SET f to 0 if ph = 0
    f <- h * ph
    f[is.na(f) & ph == 0] <- 0
    res <- n * exp(-(f + m * pm)) * wt * sel
  # HR
	} else if(uns == 'hr') {
    # SET h mult to 1 if ph = 0
    hm <- 1 - h * ph
    hm[is.na(hm) & ph == 0] <- 1
    res <- n * hm * exp(-m * pm) * wt * sel
  # else NA
  } else {
    warning("'harvest' slot has no units, must be 'f' or 'hr'")
    res <- quantSums(n) %=% as.numeric(NA)
	}

  if(!byage)
    res <- quantSums(res, na.rm=FALSE)

  if(!byunit & dim(res)[3] > 1)
    res <- unitSums(res, na.rm=FALSE)

  return(res)
}

# ssb
#' @rdname biomass_metrics

setMethod("ssb", signature(object="FLStock"),
	function(object, byage=FALSE, byunit=FALSE, ...) {
    
    # PARSE extra arguments
    args <- list(...)

    for(i in names(args))
      slot(object, i)[] <- c(args[[i]])
    
    res <- .biomass(n=stock.n(object), h=harvest(object),
      hs=harvest.spwn(object), m=m(object), ms=m.spwn(object),
      wt=stock.wt(object), sel=mat(object), byage=byage, byunit=byunit)

    return(res)
	}
)	

# ssb_end
#' @rdname biomass_metrics

ssb_end <- function(object, byage=FALSE, byunit=FALSE, ...) {

  # PARSE extra arguments
  args <- list(...)
  for(i in names(args))
    slot(object, i)[] <- c(args[[i]])

  res <- .biomass(n=stock.n(object), h=harvest(object),
    hs=harvest.spwn(object), m=m(object), ms=m.spwn(object), time=1,
    wt=stock.wt(object), sel=mat(object), byage=byage, byunit=byunit)

  return(res)
}

# ssb_start
#' @rdname biomass_metrics

ssb_start <- function(object, byage=FALSE, byunit=FALSE, ...) {

  # PARSE extra arguments
  args <- list(...)
  for(i in names(args))
    slot(object, i)[] <- c(args[[i]])

  res <- .biomass(n=stock.n(object), h=harvest(object),
    hs=harvest.spwn(object), m=m(object), ms=m.spwn(object), time=0,
    wt=stock.wt(object), sel=mat(object), byage=byage, byunit=byunit)

  return(res)
}

# ssb_time
#' @rdname biomass_metrics
#' @export

ssb_time <- function(object, time, byage=FALSE, byunit=FALSE) {
  stopifnot(is.numeric(time), length(time) == 1, time >= 0, time <= 1)

  .biomass(n=stock.n(object), h=harvest(object),
    hs=harvest.spwn(object), m=m(object), ms=m.spwn(object), time=time,
    wt=stock.wt(object), sel=mat(object), byage=byage, byunit=byunit)
}

# biomass_time
#' @rdname biomass_metrics
#' @export

biomass_time <- function(object, time, byage=FALSE, byunit=FALSE) {
  stopifnot(is.numeric(time), length(time) == 1, time >= 0, time <= 1)

  .biomass(n=stock.n(object), h=harvest(object),
    hs=harvest.spwn(object), m=m(object), ms=m.spwn(object), time=time,
    wt=stock.wt(object), sel=1, byage=byage, byunit=byunit)
}

# vb
#' @rdname biomass_metrics

setMethod("vb", signature(x="FLStock", sel="ANY"),
	function(x, sel, byage=FALSE, ...) {

    # PARSE extra arguments
    args <- list(...)
    for(i in names(args))
      slot(x, i)[] <- c(args[[i]])

    # CALL .biomass with sel = catch.sel
    .biomass(n=stock.n(x), wt=stock.wt(x), h=harvest(x),
      hs=harvest.spwn(x), m=m(x), ms=m.spwn(x), time=0, sel=sel, byage=byage)
  }
)

# ssb_end
#' @rdname biomass_metrics

setMethod("vb", signature(x="FLStock", sel="missing"),
	function(x, byage=FALSE, ...) {

    # PARSE extra arguments
    args <- list(...)
    for(i in names(args))
      slot(object, i)[] <- c(args[[i]])

    # CALL .biomass with sel = catch.sel
    .biomass(n=stock.n(x), wt=stock.wt(x), h=harvest(x),
      hs=harvest.spwn(x), m=m(x), ms=m.spwn(x), time=0, sel=catch.sel(x), byage=byage)
  }
)

# exb
#' @rdname biomass_metrics

setMethod("exb", signature(x="FLStock"),
	function(x, sel=catch.sel(x), wt=catch.wt(x), byage=FALSE, ...) {

    # PARSE extra arguments
    args <- list(...)
    for(i in names(args))
      slot(object, i)[] <- c(args[[i]])

    # CALL .biomass with sel = catch.sel
    .biomass(n=stock.n(x), wt=wt, h=harvest(x),
      hs=harvest.spwn(x), m=m(x), ms=m.spwn(x), time=0, sel=sel, byage=byage)
  }
)

# tsb
#' @rdname biomass_metrics

setMethod("tsb", signature(object="FLStock"),
	function(object, time=m.spwn(object), byage=FALSE, byunit=FALSE, ...) {

    # PARSE extra arguments
    args <- list(...)
    for(i in names(args))
      slot(object, i)[] <- c(args[[i]])

    # CALL .biomass with sel = 1
    .biomass(n=stock.n(object), wt=stock.wt(object), h=harvest(object),
      hs=harvest.spwn(object), m=m(object), ms=m.spwn(object), sel=1,
      byage=byage, byunit=byunit)
  }
)

# ssb_next
#' @rdname biomass_metrics

ssb_next <- function(x, fbar=0, wts.nyears=3, fbar.nyears=3) {

  my <- dims(x)$maxyear
  fages <- range(x, c("minfbar", "maxfbar"))
  
  # EXTEND slots and COMPUTE wts.nyears average for extra year

  # mat
  xmat <- window(mat(x)[,-1], end=my + 1)
  xmat[, ac(my + 1)] <- yearMeans(xmat[, ac(seq(my - wts.nyears, my))])

  # wt
  xwt <- window(stock.wt(x)[,-1], end=my + 1)
  xwt[, ac(my + 1)] <- yearMeans(xwt[, ac(seq(my - wts.nyears, my))])

  # SOLVE for fmultiplier, returns harvest from fbar and catch.sel

  if(fbar > 0) {

    f <- function(i) {
      abs(c(quantMeans(i * yearMeans(catch.sel(x)[ac(seq(fages[1], fages[2])),
        ac(seq(my - fbar.nyears, my))])) - c(fbar)))
    }

    fmu <- optimise(f, c(fbar / 5, fbar * 5))$minimum

  } else {

    fmu <- 0
  }
  
  # EXTEND slots and COMPUTE fbar.nyears average for extra year

  # harvest
  har <- window(harvest(x)[,-1], end=my + 1)
  cs <- yearMeans(catch.sel(x)[, ac(seq(my - fbar.nyears + 1, my))])
  har[, ac(my + 1)] <- cs %/% quantMeans(cs[ac(seq(fages[1], fages[2])),]) * fbar

  # DEBUG
  # har[, ac(my + 1)] <- yearMeans(catch.sel(x)[, ac(seq(my - fbar.nyears, my))]) * fmu
  
  # m
  mn <- window(m(x)[,-1], end=my + 1)
  mn[, ac(my + 1)] <- yearMeans(mn[, ac(seq(my - fbar.nyears, my))])

  # m.spawn
  ms <- window(m.spwn(x)[,-1], end=my + 1)
  ms[, ac(my + 1)] <- yearMeans(ms[, ac(seq(my - fbar.nyears, my))])

  # harvest.spawn
  hs <- window(harvest.spwn(x)[,-1], end=my + 1)
  hs[, ac(my + 1)] <- yearMeans(hs[, ac(seq(my - fbar.nyears, my))])

  return(quantSums(survivors(x) * exp(- (har * hs) - (mn * ms)) * xwt * xmat))

}

# biomass_end
#' @rdname biomass_metrics

biomass_end <- function(x) {
  m.spwn(x) <- 1
  harvest.spwn(x) <- 1
	return(quantSums(stock.n(x) * exp(-(harvest(x) *
    harvest.spwn(x) + m(x) * m.spwn(x))) * stock.wt(x)))
  }

# biomass_spawn
#' @rdname biomass_metrics

biomass_spawn <- function(x) {
	return(quantSums(stock.n(x) * exp(-(harvest(x) *
    harvest.spwn(x) + m(x) * m.spwn(x))) * stock.wt(x)))
}

# }}}

# setPlusGroup function	{{{
#  changes the level of the plus group of the stock object
calc.pg <- function(s., i., k., r., pg., action, na.rm) {
	q.<-slot(s.,i.)

	minage <- s.@range["min"]

	#first check that object actually has ages
	a.<-dimnames(q.)[[quant(q.)]]

	if (any(a.=="all"))
	  return(q.)

	if (any(is.na(a.)) | !all(as.integer(a.)==sort(as.integer(a.))))
	  return(q.)

	pospg <- pg. - as.numeric(dimnames(slot(s., i.))[[1]][1]) + 1

	if (action == "sum"){
	  q.[pospg,,,,]<-apply(q.[r.,],2:6,sum, na.rm=na.rm)
	}
	else{
	  if(action == "wt.mean"){
  	sum.r <- apply(slot(s.,k.)[r.,],2:6,sum, na.rm=na.rm)
		q.[pospg,,,,]<- ifelse(sum.r@.Data == 0, 0, apply(q.[r.,]*slot(s.,k.)[r.,],2:6,sum,na.rm=na.rm)/sum.r)
	  }
	}
	a. <- dimnames(q.)
	q. <- q.[1:pospg,,,,]
	dimnames(q.)[[1]] <- minage:pg.
	dimnames(q.)[2:6] <- a.[2:6]

	return(q.)}

expandAgeFLStock<-function(object,maxage,keepPlusGroup=TRUE,...) {

    if (!inherits(object, "FLStock")) stop('not a FLStock object')
    if (!validObject(object)) stop('object not a valid FLStock')

    res <-object
    if (maxage<=range(res,"max")) stop('maxage not valid')
    range(res,c("max","plusgroup"))<-c(maxage,NA)

    dmns     <-dimnames(m(res))
    oldMaxage<-dims(res)$max
    dmns$age <-as.numeric(dmns$age[1]):maxage

    Pdiscard<-discards.n(res)[ac(oldMaxage)]/catch.n(res)[ac(oldMaxage)]
    Planding<-landings.n(res)[ac(oldMaxage)]/catch.n(res)[ac(oldMaxage)]

    slts<-c("catch.n",
            "catch.wt",
            "discards.n",
            "discards.wt",
            "landings.n",
            "landings.wt",
            "stock.n",
            "stock.wt",
            "m",
            "mat",
            "harvest",
            "m.spwn",
            "harvest.spwn")

    # create extra ages and fill with plusgroup
    for (i in slts) {
       dmns$iter  <-dimnames(slot(res,i))$iter
       slot(res,i)<-FLQuant(slot(res,i),dimnames=dmns)
       slot(res,i)[ac((oldMaxage+1):maxage)]<-0;
       slot(res,i)[ac((oldMaxage+1):maxage)]<-sweep(slot(res,i)[ac((oldMaxage+1):maxage)],2:6,slot(res,i)[ac(oldMaxage)],"+")
       }

    # calc exp(-cum(Z)) i.e. the survivors
    n <- FLQuant(exp(-apply((slot(res,"m")+slot(res,"harvest"))[ac(oldMaxage:maxage)]@.Data,2:6,cumsum)), quant='age')
    if (keepPlusGroup)
    	n[ac(maxage)]<-n[ac(maxage)]*(-1.0/(exp(-harvest(res)[ac(maxage)]-m(res)[ac(maxage)])-1.0))
    n <-sweep(n,2:6,apply(n,2:6,sum),"/")

    stock.n(res)[ac((oldMaxage):maxage)]<-sweep(stock.n(res)[ac((oldMaxage):maxage)],1:6,n,"*")

    z<-harvest(res)[ac(maxage)]+m(res)[ac(maxage)]

    catch.n(res)[   ac((oldMaxage):maxage)]<-sweep(stock.n(res)[ac((oldMaxage):maxage)],2:6,harvest(res)[ac(maxage)]/z*(1-exp(-z)),"*")
    catch.n(   res)[ac((oldMaxage):maxage)]<-sweep(stock.n(res)[ac((oldMaxage):maxage)],2:6,harvest(res)[ac(maxage)]/z*(1-exp(-z)),"*")
    if (dims(discards.n(res))$iter==1 & (dims(catch.n(res))$iter>1 | dims(Pdiscard)$iter>1))
       discards.n(res)<-propagate(discards.n(res),dims(res)$iter)
    if (dims(landings.n(res))$iter==1 & (dims(catch.n(res))$iter>1 | dims(Planding)$iter>1))
       landings.n(res)<-propagate(landings.n(res),dims(res)$iter)
    discards.n(res)[ac((oldMaxage):maxage)]<-sweep(catch.n(res)[ac((oldMaxage):maxage)],2:6,Pdiscard,"*")
    landings.n(res)[ac((oldMaxage):maxage)]<-sweep(catch.n(res)[ac((oldMaxage):maxage)],2:6,Planding,"*")

    # replace any slots passed in (...)
    args <-names(list(...))
    slots<-getSlots("FLStock")
    for (i in args)
	    if (any(i==names(slots)))
        if (class(list(...)[[i]])==slots[i]) slot(res,i)<-list(...)[[i]]

     if (keepPlusGroup) range(res,"plusgroup")<-maxage
     if (!validObject(res)) stop("Not valid")

    return(res)
    }

setMethod('setPlusGroup', signature(x='FLStock', plusgroup='numeric'),
  function(x, plusgroup, na.rm=FALSE, keepPlusGroup=TRUE)
	{
	if (!validObject(x)) stop("x not a valid FLStock object")
  if (!keepPlusGroup) range(x,"plusgroup")<-NA
	if (plusgroup>dims(x)$max) return(expandAgeFLStock(x, plusgroup, keepPlusGroup=keepPlusGroup))

	# FLQuants by operation
	pg.wt.mean <-c("catch.wt","landings.wt","discards.wt")
	pg.truncate<-c("harvest","m","mat","harvest.spwn","m.spwn")
	pg.sum	   <-c("catch.n", "landings.n", "discards.n")

  # problem since you can't calculate plus group if one of these has difffert niters
  if (dims(x)$iter>1){
     PGpairs<-list(c("landings.n","landings.wt"), c("catch.n","catch.wt"),c("discards.n","discards.wt"))
     for (i in 1:length(PGpairs)){
        niters<-unlist(lapply(PGpairs[[i]], function(arg) dims(slot(x,arg))$iter))
        if (length(unique(niters))>1)
           slot(x,PGpairs[[i]][niters==1])<-propagate(slot(x,PGpairs[[i]][niters==1]),iter=dims(x)$iter)
        }

     # stock.n exists and has niters
     if (sum(x@stock.n, na.rm=TRUE) > 1 && dims(x@stock.n)$iter>1){
        for (i in c(pg.truncate,"stock.wt"))
           if (dims(slot(x,i))$iter==1)
              slot(x,i)<-propagate(slot(x,i),iter=dims(x)$iter)
              }
     }

  # plusgroup calculations
	# xxxx.wt's etc. are condensed into the +gp using the catch if
	# stock.n not available
	# If stock.n available then these are used for f, m, mat & stockwt
	names <- names(getSlots(class(x))[getSlots(class(x))=="FLQuant"])
	maxage <-  dims(x@stock.n)["max"]
	minage <-  dims(x@stock.n)["min"]

	#check plusgroup valid
	if (!missing(plusgroup)){
	  if(plusgroup > maxage){
		 return("Error : new plus group greater than oldest age")
	  }
	  else{
		if(plusgroup < minage)
		  return("Error : new plus group less than youngest age")
	  }
	}
	else
	  return(stock)

	# check fbar range is still valid with new plusgroup
  if (!missing(plusgroup)){
    if(plusgroup <= x@range["maxfbar"]){
      x@range["maxfbar"] <- plusgroup-1
      print("maxfbar has been changed to accomodate new plusgroup")
    }
    if(plusgroup <= x@range["minfbar"]){
      x@range["minfbar"] <- plusgroup-1
      print("minfbar has been changed to accomodate new plusgroup")
    }
  }

	#Are stock numbers present?
	stock.n.exist <- sum(x@stock.n, na.rm=TRUE) > 1
	if(stock.n.exist) {
		pg.wt.mean <- c(pg.wt.mean, pg.truncate, "stock.wt")
		pg.wt.by   <- c(pg.sum, rep("stock.n", 7))
		pg.sum	   <- c(pg.sum, "stock.n")
	} else {
		pg.wt.mean <- c(pg.wt.mean,  "stock.wt")
		pg.truncate<- c(pg.truncate, "stock.n")
		pg.wt.by   <- c(pg.sum,  rep("catch.n",7))
	}

	#Perform +grp calcs
	#there are three options wt by stock.n, catch.n or simply add up the values

  #  pg.range <- as.character(plusgroup:stock@range["max"])
	pg.range <- which((x@range[1] : x@range[2]) == plusgroup):length(
		(x@range[1] : x@range[2]))
	x@range["plusgroup"] <- plusgroup
	x@range["max"] <- plusgroup

	#do the weighted stuff first
	for (i in 1 : length(pg.wt.mean)) {
		j <- pg.wt.mean[i]
		k <- pg.wt.by[i]
		slot(x, j) <- calc.pg(x, j, k, pg.range, plusgroup, "wt.mean", na.rm)
	}

	#sum up stuff next
	for (i in pg.sum) {
	  slot(x, i) <- calc.pg(x, i, k, pg.range, plusgroup, "sum", na.rm)
	}

	#then truncate stuff
	if (!stock.n.exist) {
	  for (i in pg.truncate) {
		 slot(x, i) <- calc.pg(x, i, k, pg.range, plusgroup, "truncate", na.rm)
		}
	}
	return(x)
	}
)# }}}

# ssf		{{{

setMethod("ssf", signature(object="FLStock"),
	function(object, ...) {

		uns <- units(harvest(object))

		if(uns == 'f') {
			return(setunits(quantSums(stock.n(object) *
        exp(-(harvest(object) * harvest.spwn(object) +
				m(object) * m.spwn(object))) * mat(object)), units(stock.n(object))))

		} else if(uns == 'hr') {
			return(setunits(quantSums(stock.n(object) * mat(object) *
				(1 - harvest(object) * harvest.spwn(object)) *
				exp(-m(object) * m.spwn(object))), units(stock.n(object))))
  	} else {
		stop("Correct units (f or hr) not specified in the harvest slot")
		}
	}
)	# }}}

# fbar		{{{

#' @describeIn fbar The `minfbar` and `maxfbar` entries of the `range` slot are
#' specific to the [FLCore::FLStock-class] class, and define the reference age range
#' for fishing-mortality calculations. These are set when the [FLCore::FLStock-class]
#' object is created or read, and can be altered using \code{range()<-}.
#' @seealso [FLCore::FLStock-class]
#' @examples
#' data(ple4)
#'
#' # Default fbar using minfbar/maxfbar from range slot
#' fbar(ple4)
#'
#' # Override age range for a one-off calculation
#' fbar(ple4, min = 3, max = 6)
#'
#' # Inspect the reference age range stored in the object
#' range(ple4, c("minfbar", "maxfbar"))
#'
#' @author FLR Team
#' @keywords methods

setMethod("fbar", signature(object="FLStock"),
  function(object, min=range(object, 'minfbar'), max=range(object, 'maxfbar')) {

    if(is.na(min))
      min <- range(object, 'min')

    if(is.na(max))
       max <- range(object, 'max')

    if(units(harvest(object)) == 'f' || units(harvest(object)) == 'hr') {
	  	return(quantMeans(harvest(object)[as.character(seq(min, max)),]))
  	} else {
	  	return(quantMeans(harvest(object)[as.character(seq(min, max)),]))
#    	stop("Correct units (f or hr) not specified in the harvest slot")
    }
  }
)	# }}}

# zbar		{{{
setMethod("zbar", signature(object="FLStock"),
  function(object, min=range(object, 'minfbar'), max=range(object, 'maxfbar')) {

    if(is.na(min))
      min <- range(object, 'min')

    if(is.na(max))
       max <- range(object, 'max')

    if(units(harvest(object)) == 'f' || units(harvest(object)) == 'hr') {
	  	return(quantMeans(z(object)[as.character(seq(min, max)),]))
  	} else {
    	stop("Correct units (f or hr) not specified in the harvest slot")
    }
  }
)	# }}}

# hr {{{
setMethod("hr", signature(object="FLStock"),
 function(object, ...) {
	 
   rng <- range(object)

	 if (is.na(rng["minfbar"]))
		 rng["minfbar"] <- rng["min"]

	 if (is.na(rng["maxfbar"]))
		 rng["maxfbar"] <- rng["max"]

	 rng["minfbar"] <- max(rng["min"], min(rng["max"], rng["minfbar"]))
	 rng["maxfbar"] <- max(rng["min"], min(rng["max"], rng["maxfbar"]))

   rages <- as.character(seq(rng["minfbar"], rng["maxfbar"]))

   out <- (catch.n(object) * catch.wt(object)) /
      (stock.n(object) * stock.wt(object))

    units(out) <- "hr"

  return(quantMeans(out[rages, ]))
 }
)
# }}}

# mbar		{{{
setMethod("mbar", signature(object="FLStock"),
  function(object, min=range(object, 'minfbar'), max=range(object, 'maxfbar')) {

    if(is.na(min))
      min <- range(object, 'min')

    if(is.na(max))
       max <- range(object, 'max')

	  return(quantMeans(m(object)[as.character(seq(min, max)),]))
  }
)	# }}}

# meanage {{{

#' Calculate mean age in stock and catch
#'
#' Computes the average age in the stock numbers, weighted by abundance.
#'
#' @param object An age-structured FLStock object
#'
#' @return An FLQuant object
#'
#' @author FLR Team
#' @seealso \link{meanageCatch}
#' @keywords ts
#' @examples
#' data(ple4)
#' meanage(ple4)

meanage <- function(object) {

  res <- quantSums(stock.n(object) * ages(object)) /
    quantSums(stock.n(object))
  units(res) <- ""
  return(res)
}

#' @describeIn meanage Computes the average age in the catch-at-age, weighted by numbers caught.
#' @examples
#' meanageCatch(ple4)

meanageCatch <- function(object) {

  res <- quantSums(catch.n(object) * ages(object)) /
    quantSums(catch.n(object))
  units(res) <- ""
  return(res)
}
# }}}

# meanwt {{{

#' @describeIn meanage Calculate the mean weight-at-age in stock and catch
#' @examples
#' meanwt(ple4)

meanwt <- function(object) {

  res <- quantSums(stock.n(object) * stock.wt(object)) /
    quantSums(stock.n(object))
  return(res)
}

#' @describeIn meanwt Computes the average weight in the catch, weighted by numbers caught.
#' @examples
#' meanwtCatch(ple4)
meanwtCatch <- function(object) {

  res <- quantSums(catch.n(object) * stock.wt(object)) /
    quantSums(catch.n(object))
  return(res)
}
# }}}

# depletion {{{

#' @examples
#' data(ple4)
#' # Default uses first year as B0
#' depletion(ple4)
#' # B0 can be given
#' depletion(ple4, B0=1.74e6)
#' # and metric changed from 'ssb' default
#' depletion(ple4, metric=tsb)

# TODO: ADD season selection
setMethod("depletion", signature(x="FLStock"),
  function(x, B0=unitSums(do.call(index, list(x))[, 1]), index=ssb) {
    unitSums(do.call(index, list(x))) / c(B0)
  }
)
# }}}

# catchInmature / catchMature {{{

#' Proportion of mature and inmature fish in the catch
#'
#' The proportion in weight of mature and inmature fish in the catch can
#' be computed using catchMature and catchInmature.
#'
#' @param object An age-structured FLStock object
#' @return An FLQuant object
#' @author The FLR Team
#' @seealso \link{FLComp}
#' @keywords ts
#' @rdname catchMature
#' @examples
#' data(ple4)
#' catchInmature(ple4)
catchInmature <- function(object) {

  res <- quantSums(catch.n(object) * (1 - mat(object)) * catch.wt(object))

  return(res)
}

#' @rdname catchMature
#' @examples
#' catchMature(ple4)
catchMature <- function(object) {

  res <- quantSums(catch.n(object) * (mat(object)) * catch.wt(object))

  return(res)
}
# }}}

# sop	{{{

#' Calculate sum of products for a slot
#'
#' Computes the sum of products of numbers and weights for a specified slot
#' (catch, landings, or discards) divided by the total.
#'
#' @param stock An object of class FLStock
#' @param slot The slot prefix ("catch", "landings", or "discards")
#'
#' @return An FLQuant object
#'
#' @author FLR Team
#' @seealso \linkS4class{FLStock}
#' @keywords manip

sop <- function(stock, slot="catch") {
	return(quantSums(slot(stock, paste(slot, ".n", sep="")) *
		slot(stock, paste(slot, ".wt", sep=""))) / slot(stock, slot))
}	# }}}

# ssbpurec  {{{
setMethod("ssbpurec",signature(object="FLStock"),
	function(object, start = "missing", end = "missing", type = "non-param", recs = "missing", spwns = "missing", plusgroup = TRUE, ...) {

		# checks and chose the range over which we calculate the SSB per unit recruit
		if((missing(start) && !missing(end)) | (!missing(start) && missing(end)))
			stop("Error in ssbpurec: start and end must be supplied together if at all")

		if(missing(start) && missing(end))
			x  <- window(object,dims(object@m)[['minyear']],dims(object@m)[['minyear']])

		if(!missing(start) && !missing(end))
			x  <- window(object,start,end)

		if(missing(recs))
			recs  <- 1
		if(missing(spwns))
			spwns  <- 1

		ymin  <- dims(x@m)[['minyear']]
		ymax  <- dims(x@m)[['maxyear']]
		ns  <- dims(x@m)[['season']]
		amin  <- dims(x@m)[['min']]
		amax  <- dims(x@m)[['max']]
		pg  <- dim(x@m)[1]

		# if amin = 0 and recs < spwns !!!! cannot happen

		if(amin == 0 && recs < spwns)
			stop("Error: minimum age is zero and the recruitment occurs before spawning - not possible")

		if(type == 'non-param') {
			m  <- yearMeans(slot(x, "m"))
			mat  <- yearMeans(slot(x, "mat"))
			wt  <- yearMeans(slot(x, "stock.wt"))
			n  <- FLQuant(m)

			# seasonal or non-seasonal options

			if(ns == 1) {

				# standard calculation : recruitment = 1, natural mort. sets the
				# age-structure, with or without a plusgroup

				n[1,1,,1,]  <- 1
				for(a in 2:pg)
					n[a,1,,1,]  <- n[a-1,1,,1,] * exp(-m[a-1,1,,1,])
				if(plusgroup)
					n[pg,1,,1,]  <- n[pg,1,,1,] / (1-exp(-m[pg,1,,1,]))

				rho  <- quantSums(n * mat * wt)

				# always set dimnames$year to be the minyear in the stock object

				dimnames(rho)$year  <- dims(object@m)[['minyear']]

			} else {

				# to come...
			}

		}

		return(rho)
	}
)# }}}

# '['       {{{
#' @rdname Extract
#' @aliases [,FLStock,ANY,ANY,ANY-method
setMethod('[', signature(x='FLStock'),
	function(x, i, j, k, l, m, n, ..., drop=FALSE) {

		dx <- dim(slot(x, 'stock.n'))
    args <- list(drop=FALSE)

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

    # SUBSET at-age slots
	  quants <- list("catch.n", "catch.wt", "discards.n", "discards.wt", "landings.n",
		  "landings.wt", "stock.n", "stock.wt", "m", "mat", "harvest", "harvest.spwn",
    	"m.spwn")
    for(q in quants)
      slot(x, q) <- do.call('[', c(list(x=slot(x,q)), args))

    # SUBSET aggregated slots
	  quants <- list("catch", "landings", "discards", "stock")
    args[['i']] <- 1
    for(q in quants)
      slot(x, q) <- do.call('[', c(list(x=slot(x,q)), args))
    
    ds <- dims(x)
    
    # range for non-aggregated FLStock
    if(!is.na(dims(x)$min)) {

      # min
      x@range["min"] <- ds$min
      x@range["minyear"] <- ds$minyear

      # max
      x@range["max"] <- ds$max
      x@range["maxyear"] <- ds$maxyear

      # minfbar < min
      if(x@range["minfbar"] < ds$min)
        x@range["minfbar"] <- ds$min

      # maxfbar > max
      if(x@range["maxfbar"] > ds$max)
        x@range["maxfbar"] <- ds$max

      # plusgroup > max
      if(!is.na(x@range["plusgroup"]))
        if(x@range["plusgroup"] > ds$max)
          x@range["plusgroup"] <- ds$max

      }

    # RECOMPUTE aggregated slots
		if (!missing(i)) {
      stock(x) <- computeStock(x)
      catch(x) <- computeCatch(x, 'all')
    }

    # year
    x@range['minyear'] <- ds$minyear
    x@range['maxyear'] <- ds$maxyear

    return(x)
    }
)   # }}}

# '[<-'            {{{
#' @rdname Extract
#' @aliases [<-,FLStock,ANY,ANY,FLStock-method
setMethod("[<-", signature(x="FLStock", value="FLStock"),
	function(x, i, j, k, l, m, n, ..., value) {

    dx <- dim(x)

    if (missing(i))
      i <- seq(dx[1])
			# i <- dimnames(x@stock.n)[1][[1]]
		if (missing(j))
      j <- seq(dx[2])
			# j <- dimnames(x@stock.n)[2][[1]]
 		if (missing(k))
      k <- seq(dx[3])
   		# k <- dimnames(x@stock.n)[3][[1]]
		if (missing(l))
      l <- seq(dx[4])
			# l <- dimnames(x@stock.n)[4][[1]]
		if (missing(m)) {
      ms <- seq(dx[5])
      mc <- seq(dim(catch.n(x))[5])
    } else {
      ms <- mc <- m
    }
		  # m <- dimnames(x@stock.n)[5][[1]]
		if (missing(n))
      n <- seq(dx[6])
			# n <- dimnames(x@stock.n)[6][[1]]

    # ASSIGN at age quants
	  quants <- list("stock.n", "stock.wt", "m", "mat",
      "harvest", "harvest.spwn", "m.spwn")
    for(q in quants) {
      slot(x, q)[i,j,k,l,ms,n] <- slot(value, q)
    }

    # ASSIGN catch at age quants, may have fleets as areas
    quants <- list("catch.n", "catch.wt", "discards.n", "discards.wt", 
      "landings.n", "landings.wt")
    for(q in quants) {
      slot(x, q)[i,j,k,l,mc,n] <- slot(value, q)
    }

    quants <- list("catch", "landings", "discards", "stock")
    for(q in quants){
      slot(x, q)[1,j,k,l,m,n] <- slot(value,q)
    }

    if(validObject(x))
      return(x)
    else
      stop("Object is not valid")
	}
)   # }}}

# coerce  {{{
setAs("data.frame", "FLStock",
  function(from)
  {
  lst <- list()
  qnames <- as.character(unique(from$slot))
  for (i in qnames)
    lst[[i]] <- as.FLQuant(from[from$slot==i,-1])
  do.call('FLStock', lst)
  }
) # }}}

# rec(FLStock)  {{{

#' Extract and modify the recruitment time series
#'
#' Recruitment in number of fish is the first row of the 'stock.n' slot of
#' an age-structured 'FLStock'. These convenience functions allow a clearer
#' syntax when retrieving of altering the content of 'stock.n\\[rec.age,\\]', where
#' 'rec.age' is usually the first age in the object.
#'
#' @param object An object of class 'FLStock'
#' @param rec.age What age to extract, defaults to first one. As 'character' to select by name or as 'numeric' by position.
#'
#' @return RETURN Lorem ipsum dolor sit amet
#'
#' @name FUNCTION
#' @rdname FUNCTION
#' @aliases FUNCTION rec,FLStock-method
#'
#' @author The FLR Team
#' @seealso \link{FLComp}
#' @keywords classes
#' @examples
#' data(ple4)
#' rec(ple4)
#' # Multiple recruitment by a factor of 2
#' rec(ple4) <- rec(ple4) * 2

setMethod('rec', signature(object='FLStock'),
  function(object, rec.age=as.character(object@range["min"])) {

    if(dims(object)$quant != 'age')
      stop("rec(FLStock) only defined for age-based objects")

    if(length(rec.age) > 1)
      stop("rec.age can only be of length 1")

    # EXTRACT rec as stock.n[rec.age, ]
    res <- stock.n(object)[rec.age,]

    # ASSEMBLE rec vector if seasonal rec (nunits == nseasons > 2) ...
    if((dim(object)[3] > 1) & (dim(object)[3] == dim(object)[4])) {
      # .. AND sequential recruitment (unit 2 recs at season 2, ...)
      if(all(stock.n(object)[1,, 2, 1] <= 1e-6)) {
        res <- Reduce(sbind, lapply(seq(dim(object)[4]), function(i)
          unitSums(stock.n(object)[rec.age,, i, i])))
      }
    }
    return(res)
  }
)

setMethod("rec<-", signature(object="FLStock", value="FLQuant"),
  function(object, value) {

    if(dims(object)$quant != 'age')
      stop("rec(FLStock)<- only defined for age-based objects")

    if(dim(value)[1] > 1)
      stop("Object to assign as 'rec' must have a single 'age'.")
    
    stock.n(object)[1,] <- value

    return(object)
  }
)
# }}}

# "+" {{{

mergeFLStock <- function(x, y) {

  # RESULT object
  z <- x

  # CHECK stock has by fleet catch
  if(dim(catch(x))[5] > dim(stock(x))[5])
    fun <- 'abind'
  else
    fun <- '+'

  # SLOTS to abind or sum
  nms <- c("catch", "landings", "discards",
    "catch.n", "landings.n", "discards.n",
    "catch.wt", "landings.wt", "discards.wt")

  for(i in nms) {
    slot(z, i) <- do.call(fun, list(slot(x, i), slot(y, i)))
  }

  # SLOTS to add
  nms <- c("stock", "stock.n")

  for(i in nms) {
    slot(z, i) <- slot(x, i) + slot(y, i)
  }

  # SLOTS to (weighted) average over stock.n
  nms <- c("m", "mat", "harvest", "harvest.spwn", "m.spwn",
    "stock.wt")

  for(i in nms) {
    slot(z, i) <- weighted.mean(FLQuants(slot(x, i), slot(y, i)),
      FLQuants(slot(x, "stock.n"), slot(y, "stock.n")))
  }

  units(harvest(z)) <- "f"

  return(z)
}

#' Adds two FLStock objects
#'
#' Combines two FLStock objects by adding their abundances and catches,
#' and computing weighted mean of biological parameters and harvest.
#'
#' @param e1 An object of class FLStock
#' @param e2 An object of class FLStock
#'
#' @return A summed-up FLStock object
#'
#' @author FLR Team
#' @seealso \linkS4class{FLStock}
#' @keywords manip
#' @examples
#' data(ple4)
#' # Addc ple4 to itself
#' ple4 + ple4

setMethod("+", signature(e1="FLStock", e2="FLStock"),
	function(e1, e2) {
    if(validObject(e1) & validObject(e2))
      return(mergeFLStock(e1, e2))
    else
      stop("Input objects are not valid: validObject == FALSE")
    }
) # }}}

# expand  {{{
#' @rdname expand
#' @aliases expand,FLStock-method
setMethod('expand', signature(x='FLStock'),
  function(x, ...)
  {
    args <- list(...)
    quant <- dims(x)$quant

    # if 'quant' is to be expanded, need to consider no-quant slots
    if(quant %in% names(args))
    {

      # slots where age cannot be changed
      nquant <- c('catch', 'landings', 'discards', 'stock')

      # full FLQuant(s)
      squant <- c('catch.n', 'catch.wt', 'discards.n', 'discards.wt',
        'landings.n', 'landings.wt', 'stock.n', 'stock.wt', 'm', 'mat',
        'harvest', 'harvest.spwn', 'm.spwn')

      # apply straight to all but nquant
      x <- qapply(x, expand, exclude=nquant, ...)

      # apply to nquant, but ignore first dim
      args <- args[!names(args) %in% quant]
      x <- do.call(qapply, c(list(X=x, FUN=expand, exclude=squant), args))

      # warn about plusgroup
      if(!is.na(range(x, 'plusgroup')) && quant == 'age')
        warning("Consider calling setPlusGroup to extend along the 'age' dimension")

      # range
      range <- qapply(x, function(x) dimnames(x)[[1]])
      slot <- names(which.max(lapply(range, length)))
      dnames <- dimnames(slot(x, slot))
      range(x, c('min', 'max', 'minyear', 'maxyear')) <- c(as.numeric(dnames[[1]][1]),
        as.numeric(dnames[[1]][length(dnames[[1]])]), as.numeric(dnames[[2]][1]),
        as.numeric(dnames[[2]][length(dnames[[2]])]))

    }
    else
    {
      x <- qapply(x, expand, ...)

      if('year' %in% names(args))
      {
        years <- dimnames(slot(x, 'stock.n'))[[2]]
        range(x, c('minyear', 'maxyear')) <- c(as.numeric(years[1]),
          as.numeric(years[length(years)]))
       }
    }
    return(x)
  }
) # }}}

# dimnames<- {{{
setMethod('dimnames<-', signature(x='FLStock', value='list'),
  function(x, value)
  {
    slots <- getSlotNamesClass(x, 'FLQuant')
    aslots <- c('catch', 'landings', 'discards', 'stock')
    
    for(i in slots[!slots %in% aslots])
      dimnames(slot(x, i)) <- value

    # range
    vnames <- names(value)
    if('year' %in% vnames)
      range(x)[c('minyear','maxyear')] <- value[['year']][c(1, length(value[['year']]))]
    if(dims(x)$quant %in% vnames) {
      range(x)[c('min','max', 'plusgroup')] <- suppressWarnings(as.numeric(
        value[[dims(x)$quant]][c(1, rep(length(value[[dims(x)$quant]])),2)]))
    }

    value <- value[names(value) != dims(x)$quant]

    if(length(value) > 0) {
      for (i in aslots)
        dimnames(slot(x, i)) <- value
    }
    return(x)
  }
) # }}}

# fapex {{{
setMethod("fapex", signature(x="FLStock"),
  function(x, ...)
  {
    return(apply(harvest(x), 2:6, max))
  }
)
setMethod("fapex", signature(x="FLQuant"),
  function(x, ...)
    return(apply(x, 2:6, max)))
# }}}

# r {{{
setMethod("r", signature(m="FLStock", fec="missing"),
	function(m, by = 'year', method = 'el',...) {
    do.call('r', list(m=m(m), fec=mat(m), by=by, method=method))
	}
) # }}}

# survprob {{{
# estimate survival probabilities by year or cohort
setMethod("survprob", signature(object="FLStock"),
	function(object, by = 'year',...) {

		# estimate by year
		if(by == 'year')
      return(survprob(m(object)))

		# estimate by cohort
    else if(by == 'cohort')
      return(survprob(FLCohort(m(object))))

	}
) # }}}

# sp {{{
setMethod('sp', signature(stock='FLQuant', catch='FLQuant', harvest='missing'),
  function(stock, catch, rel=TRUE)
  {
    dmns <- dimnames(stock)$year
    rng1 <- dmns[-length(dmns)]
    rng2 <- dmns[-1]

    deltaB <- stock[, rng1] - stock[, rng2]

    res <- deltaB + catch[, rng1]

    if (rel)
      return(res / stock[, rng1])
     else
      return(res)
  }
)

setMethod('sp', signature(stock='FLStock', catch='missing', harvest='missing'),
	function(stock, rel=TRUE)
  {
    return(sp(stock(stock), catch(stock), rel=rel))
  }
) # }}}

# wt<- {{{
setMethod("wt<-", signature(object="FLStock", value="FLQuant"),
  function(object, ..., value) {
    warning("wt<-(FLStock) is defunct, please use individual methods")
    recycleFLQuantOverYrs<-function(object,flq){
      # if averaged over years then expand years
      if (dim(flq)[2]==1 & dim(object)[2]>=1){
         object[]<-rep(c(flq),dim(object)[2])
         return(object)} else
         return(flq)}

		stock.wt(   object)<-recycleFLQuantOverYrs(stock.wt(   object),value)
		catch.wt(   object)<-recycleFLQuantOverYrs(catch.wt(   object),value)
		landings.wt(object)<-recycleFLQuantOverYrs(landings.wt(object),value)
		discards.wt(object)<-recycleFLQuantOverYrs(discards.wt(object),value)

		return(object)}) # }}}

# sr {{{
setMethod("sr", signature(object="FLStock"),
	function(object, rec.age = dims(stock.n(object))$min, ...) {

	# check rec.age
  	if(rec.age < dims(stock.n(object))$min)
      stop("Supplied recruitment age less than minimum age class")

		# extract rec as stock.n at rec.age
    rec <- object@stock.n[as.character(rec.age),]
		# ssb
    ssb <- ssb(object)

    # now alter stock and recruitment to factor in the recruitement age
    if((dim(rec)[2]-1) <= rec.age)
      stop("FLStock recruitment data set too short")

    rec <- rec[,(1+rec.age):dim(rec)[2]]
    units(rec) <- units(slot(object, "stock.n"))
    ssb <- ssb[,1:(dim(ssb)[2] - rec.age)]

		return(FLQuants(rec=rec, ssb=ssb))
}) # }}}

# catch.sel {{{
setMethod("catch.sel", signature(object="FLStock"),
  function(object) {

    # IF no units
    if(dim(object)[3] == 1)
      return(harvest(object) %/% (apply(harvest(object), c(2:6), max) +
      1e-32))

    # SET groups by numbers in dimnames
    grs <- sub(".*?([0-9]+).*", "\\1", paste0(dimnames(object)$unit, 0))

    # DIVIDE by groups
    fss <- divide(harvest(object), dim=3, grs)

    # COMPUTE by unit group and merge
    res <- ubind(lapply(unique(grs), function(x) ubind(fss[grs == x]) %/%
      apply(ubind(fss[grs == x]), c (2, 4:6), max) + 1e-32))

    # CORRECT dimnames
    dimnames(res)$unit <- dimnames(object)$unit
    
    return(res)
  }
)
# }}}

# discards.ratio {{{
setMethod("discards.ratio", signature(object="FLStock"),
	function(object, wts=FALSE) {
    if(wts)
	  	return((discards.n(object) * discards.wt(object)) /
        ((landings.n(object) * landings.wt(object)) +
         (discards.n(object) * discards.wt(object))))
    else
		  return(discards.n(object) / (landings.n(object) + discards.n(object)))
	}
) 

setReplaceMethod("discards.ratio", signature(object="FLStock", value="ANY"),
	function(object, value) {
    landings.n(object) <- 1 - value
    discards.n(object) <- value
    return(object)
	}
) 
# }}}

# discards.sel {{{
setMethod("discards.sel", signature(object="FLStock"),
	function(object) {
		res <- catch.sel(object) * discards.ratio(object)
    res[is.na(res)] <- 0
		return(res %/% apply(res, c(2, 4:6), max, na.rm=TRUE))
	}
) # }}}

# landings.sel {{{
setMethod("landings.sel", signature(object="FLStock"),
	function(object) {
		res <- catch.sel(object) * (1 - discards.ratio(object))
    res[is.na(res)] <- 0
		return(res %/% apply(res, c(2, 4:6), max, na.rm=TRUE))
	}
) # }}}

# dim {{{
#' @rdname FLStock
setMethod("dim", signature(x="FLStock"),
  function(x) {
    return(c(dim(x@m)[1:5], max(unlist(qapply(x, function(x) dim(x)[6])))))
  }
) # }}}

# nounit {{{

#' Collapse FLStock dimensions to a single level
#'
#' Helper functions called by [simplify()] to collapse the *unit*, *season*,
#' or *area* dimension of an [FLStock] object to a single level.
#' Numbers-at-age slots are summed across the collapsed dimension; weight-at-age
#' and natural mortality slots are computed as abundance-weighted means.
#' Aggregate biomass slots are recomputed after collapsing.
#'
#' @param stock An object of class [FLStock].
#' @param spwn.season Integer. Season used to set spawning timing slots
#'   (`harvest.spwn`, `m.spwn`) and to extract maturity. Defaults to `1`.
#' @param rec.season Integer. Season in which age-0 recruits first appear.
#'   Defaults to `spwn.season`.
#'
#' @return An [FLStock] with the relevant dimension reduced to length 1.
#'
#' @seealso [simplify()]
#' @keywords manip
#' @examples
#' data(ple4)
#' # nounit: collapse a stock with a single unit (no-op)
#' nounit(ple4)
#'
#' @rdname simplify
#' @aliases nounit

nounit <- function(stock) {

  # DIMS
  dis <- dim(stock)
  nun <- dis[3]

  # END if no units
  if(nun == 1)
    return(stock)
 
  # KEEP full stock
  full <- stock

  # SUBSET and rename
  stock <- stock[,,1]
  dimnames(stock) <- list(unit="unique")

  # F/M: F values if both F and M present, average across units otherwise
  unt <- dimnames(full)$unit
  if(all(c("F", "M") %in% unt)) {
    fidx <- which(unt == "F")
    mat(stock)[] <- mat(full)[,,fidx]
    harvest.spwn(stock)[] <- harvest.spwn(full)[,,fidx]
    m.spwn(stock)[] <- m.spwn(full)[,,fidx]
  } else {
    mat(stock)[] <- Reduce('+', divide(mat(full), 3)) / nun
    harvest.spwn(stock)[] <- Reduce('+', divide(harvest.spwn(full), 3)) / nun
    m.spwn(stock)[] <- Reduce('+', divide(m.spwn(full), 3)) / nun
  }

  # sum: *.n
  stock.n(stock)[] <- Reduce('+', divide(stock.n(full), 3))
  catch.n(stock)[] <- Reduce('+', divide(catch.n(full), 3))
  landings.n(stock)[] <- Reduce('+', divide(landings.n(full), 3))
  discards.n(stock)[] <- Reduce('+', divide(discards.n(full), 3))

  # weighted mean: *.wt, m
  stock.wt(stock)[] <- weighted.mean(divide(stock.wt(full), 3),
    divide(stock.n(full), 3))
  catch.wt(stock)[] <- weighted.mean(divide(catch.wt(full), 3),
    divide(catch.n(full), 3))
  landings.wt(stock)[] <- weighted.mean(divide(landings.wt(full), 3),
    divide(landings.n(full), 3))
  discards.wt(stock)[] <- weighted.mean(divide(discards.wt(full), 3),
    divide(discards.n(full), 3))
  m(stock)[] <- weighted.mean(divide(m(full), 3), divide(stock.n(full), 3))

  # COMPUTE

  catch(stock) <- computeCatch(stock)
  landings(stock) <- computeLandings(stock)
  discards(stock) <- computeDiscards(stock)
  stock(stock) <- computeStock(stock)

  return(stock)
}

# }}}

# noseason {{{

#' @describeIn simplify Collapse the *season* dimension, summing catches and
#'   computing weighted-mean weights-at-age and total natural mortality.
#' @examples
#' # noseason: collapse seasons (stock has 1 season, so no-op)
#' noseason(expand(ple4, season=1:4))
#' @aliases noseason

noseason <- function(stock, spwn.season=1, rec.season=spwn.season) {

  # DIMS
  dis <- dim(stock)
  nse <- dis[4]
 
  # END if no seasons
  if(nse == 1)
    return(stock)
 
  # KEEP full stock and rec elements to assign back
  full <- stock
  recm <- m(full)[1,]
  recn <- stock.n(full)[1,]

  # SUBSET and rename, n as in season 1
  stock <- stock[,,,1]
  dimnames(stock) <- list(season="all")

  # m
  m(stock)[] <- Reduce('+', divide(m(full), 4))

  # mat
  mat(stock)[] <- mat(full)[,,,spwn.season]

# spwn
  harvest.spwn(stock)[] <- m.spwn(stock)[] <- ((spwn.season - 1) / nse)
  
  # means: wt
  landings.wt(stock)[] <- weighted.mean(divide(landings.wt(full), 4),
    divide(landings.n(full), 4))
  discards.wt(stock)[] <- weighted.mean(divide(discards.wt(full), 4),
    divide(discards.n(full), 4))
  catch.wt(stock)[] <- weighted.mean(divide(catch.wt(full), 4),
    divide(catch.n(full), 4))
  # spwn time: stock.wt
  stock.wt(stock) <- stock.wt(stock)[,,, spwn.season]

  # CORRECT Ns at spwn.season for age = 0
  if(dimnames(stock)$age[1] == "0" & rec.season > 1) {
    stock.n(stock)["0",,, 1] <- recn["0",,, rec.season]
    m(stock)["0",,, 1] <- seasonSums(recm["0",,, seq(dis[4]) >= rec.season])
  }

  # catch/landings/discards/stock.n: sum
  landings.n(stock)[] <- Reduce('+', divide(landings.n(full), 4))
  discards.n(stock)[] <- Reduce('+', divide(discards.n(full), 4))
  catch.n(stock)[] <- Reduce('+', divide(catch.n(full), 4))
  
  catch(stock) <- computeCatch(stock)
  landings(stock) <- computeLandings(stock)
  discards(stock) <- computeDiscards(stock)
  stock(stock)[] <- computeStock(full[,,,1])
  
  return(stock)

}
 # }}}

# noarea {{{

#' @describeIn simplify Collapse the *area* dimension, summing catches and
#'   computing abundance-weighted means for weights-at-age and natural mortality.
#' @examples
#' # noarea: collapse areas (stock has 1 area, so no-op)
#' noarea(ple4)
#' @aliases noarea

noarea <- function(stock) {

  # DIMS
  dis <- dim(stock)
  nar <- dis[5]

  # END if no areas
  if(nar == 1)
    return(stock)

  # KEEP full stock
  full <- stock

  # SUBSET and rename
  stock <- stock[,,,,1]
  dimnames(stock) <- list(area="unique")

  # sum: *.n
  stock.n(stock)[] <- Reduce('+', divide(stock.n(full), 5))
  catch.n(stock)[] <- Reduce('+', divide(catch.n(full), 5))
  landings.n(stock)[] <- Reduce('+', divide(landings.n(full), 5))
  discards.n(stock)[] <- Reduce('+', divide(discards.n(full), 5))

  # weighted mean: *.wt, m, mat
  stock.wt(stock)[] <- weighted.mean(divide(stock.wt(full), 5),
    divide(stock.n(full), 5))
  catch.wt(stock)[] <- weighted.mean(divide(catch.wt(full), 5),
    divide(catch.n(full), 5))
  landings.wt(stock)[] <- weighted.mean(divide(landings.wt(full), 5),
    divide(landings.n(full), 5))
  discards.wt(stock)[] <- weighted.mean(divide(discards.wt(full), 5),
    divide(discards.n(full), 5))
  m(stock)[] <- weighted.mean(divide(m(full), 5), divide(stock.n(full), 5))
  mat(stock)[] <- weighted.mean(divide(mat(full), 5),
    divide(stock.n(full) * stock.wt(full), 5))

  # COMPUTE

  catch(stock) <- computeCatch(stock)
  landings(stock) <- computeLandings(stock)
  discards(stock) <- computeDiscards(stock)
  stock(stock) <- computeStock(stock)

  return(stock)
}

# }}}

# simplify {{{

#' @rdname simplify
#' @aliases simplify,FLStock-method

setMethod("simplify", signature(object="FLStock"),
  function(object, dims=c("unit", "season", "area")[dim(object)[3:5] > 1],
    spwn.season=1, rec.season=spwn.season, harvest=TRUE) {

  # RETURN if requested dims are already of length=1
  if(all(dims %in% c("unit", "season", "area")[dim(object)[3:5] == 1])) {
    return(object)
  }
  
  # ORDER: season(unit(area))
  if(any(c("area", 5) %in% dims))
    object <- noarea(object)

  if(any(c("unit", 3) %in% dims))
    object <- nounit(object)

  if(any(c("season", 4) %in% dims))
    object <- noseason(object, spwn.season=spwn.season, rec.season=rec.season)

  # harvest
  if(harvest) {
    if(units(harvest(object)) == "f") {
      harvest(object) <- harvest(stock.n(object), catch.n(object), m(object))
    } else if (units(harvest(object)) == "hr") {
      harvest(object) <- catch.n(object) / stock.n(object)
      units(harvest(object)) <- "hr"
    }
  }
  return(object)
})
# }}}

# verify {{{

#' @details A set of rules has been defined for the *FLStock* class, available
#' by calling the ruleset method. The verify method for *FLStock* will by default
#' evaluate those rules, as well as any other defined in the call.
#'
#' @rdname verify
#' @param rules Basic set of rules for a given class, as returned by ruleset().
#' @seealso \code{\link{ruleset}}
#' @examples
#' data(ple4)
#' # verify for the standard set of rules for FLStock
#' verify(ple4)
#' # verify a single rule from set
#' verify(ple4, rules=ruleset(ple4, 'anyna'), report=FALSE)
#'
#' # add own rule to set
#' verify(ple4, m = ~m >=0)

setMethod("verify", signature(object="FLStock"),
  function(object, rules=ruleset(object), ..., report=TRUE) {
    do.call(callNextMethod,
      c(list(object), rules, list(...), list(report=report)))
  }
 ) # }}}

# ruleset {{{

#' @details A standard minimal set of rules to check FLStock objects against using the
#' verify method. The included rules are (with names in italics) check that:
#'
#' - there are no NAs in any slot, *anyna*.
#' - *catch.wt*, *landings.wt*, *discards.wt* and *stock.wt* > 0.
#' - *mat*, *m.spwn* and *harvest.spwn* values are between 0 and 1.
#' - *harvest* >= 0.
#' - *cohorts* in the stock.n slot contain decreasing numbers, except for the plusgroup age.
#' @rdname ruleset
#' @examples
#' data(ple4)
#' ruleset(ple4)
#' # Extract single rule by name
#' ruleset(ple4, 'anyna')

setMethod("ruleset", signature(object="FLStock"),
  function(object, ...) {

    rulelist <- list(
  
    # CHECK for NAs
    anyna=list(rule="!anyna", anyna=function(x)
      unlist(qapply(x, function(y) sum(is.na(y), na.rm=TRUE) > 0))),

    # CHECK catch.wt > 0
    catch.wt=~catch.wt > 0,
  
    # CHECK landings.wt > 0
    landings.wt=~landings.wt > 0,

    # CHECK discards.wt > 0
    discards.wt=~discards.wt > 0,

    # CHECK stock.wt > 0
    stock.wt=~stock.wt > 0,

    # CHECK 0 < mat < 1
    mat=~mat <= 1 & mat >= 0,

    # CHECK 0 < harvest.spwn < 1
    harvest.spwn=~harvest.spwn <= 1 & harvest.spwn >= 0,

    # CHECK 0 < m.spwn < 1
    m.spwn=~m.spwn <= 1 & m.spwn >= 0,
    
    # CHECK if m.spwn = 0, harvest.spwn = 0
    # TODO m.spwn=~m.spwn <= 1 & m.spwn >= 0,

    # CHECK harvest >= 0
    harvest=~harvest >= 0,

    # CHECK cohort numbers match (N_c,a > N_c,a+1)
    cohorts=list(rule=~ccohorts(stock.n),
      ccohorts=function(x) {
        if(dim(x)[2] < dim(x)[1])
          return(NA)
        #   DROP plusgroup, SELECT full cohorts
        x <- FLCohort(x)[-dim(x)[1], seq(dim(x)[1], dim(x)[2] - dim(x)[1])]
        # CHECK cohort change in abundances
        return((x[-1, ] / x[-dim(x)[1],]) < 1)
      }),
    
    # CHECK units
    uoms=list(rule="uoms", uoms=function(x)
      uomUnits(unlist(units(x))))
    )

    args <- list(...)
  
    if(length(args) == 0)
      return(rulelist)
    else
      return(rulelist[unlist(args)])
}) # }}}

# append {{{

#' @rdname append-methods
#' @details Attributes like dimnames and *units* will always be taken from the
#' first argument, unless the necessary chnages to dimnames$year
#'
#' @examples
#' # append(FLStock, FLStock)
#' data(ple4)
#' fs1 <- window(ple4, end=2001)
#' fs2 <- window(ple4, start=2002)
#' fs3 <- window(ple4, start=2005)
#'
#' # Appends by dimnames$year
#' stock.n(append(fs1, fs2))
#' 
#' # Appends by dimnames$year with gap (2011:2013)
#' stock.n(append(fs1, fs3))
#' 
#' # Appends inside x
#' stock.n(append(fs1, fs3, after=2000))
#' # Appends after end of x
#' stock.n(append(fs1, fs3, after=2005))

setMethod("append", signature(x="FLStock", values="FLStock"),
  function(x, values, after=dims(values)$minyear-1) {
    
    # EXTEND x if needed
    if(after + dims(values)$year > dims(x)$maxyear)
      x <- window(x, end=after + dims(values)$year)

    yrs <- ac(seq(after + 1, length=dims(values)$year))
    
  	quants <- c("catch.n", "catch.wt", "discards.n", "discards.wt",
      "landings.n", "landings.wt", "stock.n", "stock.wt", "m", "mat",
      "harvest", "harvest.spwn", "m.spwn", "catch", "landings", "discards",
      "stock")

    for(q in quants) {
      slot(x, q) <- append(slot(x, q), slot(values, q))
      # slot(x, q)[, yrs] <- slot(values, q)
    }

    return(x)
  }
) # }}}

# mohnMatrix {{{

#' Generate a matrix to compute Mohn's rho for a single metric
#'
#' Creates a matrix to compute Mohn's rho for a single metric from
#' retrospective analysis results. A common measure of the strength of stock
# assessment, retrospective patterns is Mohn's rho. This function does not carry
#' out the calculation but returns a matrix with the metrics value for the n
#' restrospective runs, in columns, and n + 2 years, in rows.
#'
#' @param stocks An FLStocks object from a restrospective analysis
#' @param metric Metric to be computed, as a character vector or function
#' @param ... Additional arguments passed to the metric function
#'
#' @return A metrics of n + 2 x n, where n is the numbers of objects in stocks.
#' @author FLR Team
#' @seealso \linkS4class{FLStocks}
#' @keywords ts
#' @examples
#' data(ple4)
#' # Create retrospective runs
#' stks <- FLStocks(lapply(0:5, function(i) window(ple4, end=2017-i)))
#' mohnMatrix(stks, "fbar")

mohnMatrix <- function(stocks, metric="fbar", ...) {

  if(!is(stocks, "FLStocks"))
    stop("Input object must be of class 'FLStocks'")

  # LAST year in stocks
  syrs <- unname(unlist(lapply(stocks, function(x) dims(x)$maxyear)))
  yrs <- seq(max(syrs), by=-1, length=length(syrs))

  # IF no sequence from last, stop
  if(!all.equal(syrs, yrs))
    stop("maxyear of FLStock objects must be a sequence from last.")

  peels <- length(stocks) - 1
  
  end <- dims(stocks[[1]])$maxyear
  start <- dims(stocks[[peels + 1]])$maxyear - 2

  # EXTRACT metric for given years
  mm <- as.data.frame(lapply(stocks, function(x)
      c(window(do.call(metric, c(list(x), list(...))),
        start=start, end=end))))

  rownames(mm) <- seq(start, end)
  colnames(mm) <- c("base", as.character(-seq(1, length=peels)))

  return(mm)
} # }}}

# survivors {{{

#' Calculate the survivors of a stock to the next year.
#'
#' An FLStock object containing estimates of adundance at age ('stock.n') and
#' harvest level at age ('harvest'), is used to bring forward the population
#' by applying the total mortality at age ('z'). No calculation is made on
#' recruitment, so abundances for the first age will be set as 'NA', unless
#' a value is provided.
#'
#' @param object An FLStock with estimated harvest and abundances
#' @param rec Value for recruitment, first age abundance, 'numeric' or 'FLQuant'.'
#'
#' @return The abundances at age of the survivors, 'FLQuant'.
#' @author FLR Team
#' @keywords manip
#' @seealso \linkS4class{FLStock}
#' @examples
#' data(ple4)
#' stock.n(ple4[, ac(2002:2006)])
#' survivors(ple4[, ac(2002:2006)])

survivors <- function(object, rec=NA) {

  dms <- dims(object)

  # MOVE to one year more
  res <- window(stock.n(object) %=% as.numeric(NA),
    start=dms$minyear + 1, end=dms$maxyear + 1)

  ages <- dimnames(res)$age
  
  # SURVIVORS at end of year
  survs <- stock.n(object) * exp(-z(object))

  # MOVE to age + 1, year + 1
  res[ages[-1], ] <- survs[ages[-length(ages)], ]

  # PLUSGROUP
  res[ages[length(ages)],] <- res[ages[length(ages)],] +
    survs[ages[length(ages)], ]

  res[1,] <- rec

  return(res)
} # }}}

# Funwanted, Fwanted {{{

#' Calculate the discards and landings-associated fishing mortalities
#'
#' Computes the fishing mortality at age (harvest) associated with either
#' landings (*Fwanted*) or discards (*Funwanted*) through the respective
#' proportions at age. The function names reflect the convention used in
#' ICES.
#'
#' @param x An FLStock object, with harvest
#' @param ages Ages over which the respective Fbar calculation applies
#'
#' @return An FLQuant
#'
#' @examples
#' data(ple4)
#' Fwanted(ple4, ages=2:6)
#' Funwanted(ple4, ages=1:3)

Funwanted <- function(x, ages=dimnames(x)$age) {
  quantMeans((discards.n(x)[ac(ages),] / catch.n(x)[ac(ages),]) *
    harvest(x)[ac(ages)])
}

#' @rdname Fwanted

Fwanted <- function(x, ages=dimnames(x)$age) {
quantMeans((landings.n(x)[ac(ages),] / catch.n(x)[ac(ages),]) *
    harvest(x)[ac(ages)])
} # }}}

# production {{{

#' @details Production can be calculated for an FLStock based on the spawning stock
#' biomass ("ssb"), total biomass ("biomass"), or exploitation ("exploitation").
#' @rdname production
#' @param what One of the production options: "ssb", "biomass", or "exploitation".
#' @examples
#' data(ple4)
#' # For SSB
#' production(ple4, "ssb")
#' # For total biomass
#' production(ple4, "biomass")

setMethod("production", signature(object="FLStock"),
  function(object, what="ssb", ...) {

    miny <- dims(object)$minyear
    maxy <- dims(object)$maxyear

    switch(tolower(substr(what, 1, 1)),
      # ssb
      s = computeCatch(object) + window(ssb(object), start=miny+1, end=maxy+1) -
        ssb(object),
      # biomass
      b = computeCatch(object) + window(stock(object), start=miny+1, end=maxy+1) -
        stock(object),
      # exploitation
      e = {
        biomass <- apply(catch.wt(object) * stock.n(object) * 
          catch.sel(object) %/% apply(catch.sel(object), 1, max), seq(6)[-1], sum)
        computeCatch(object) + window(stock(object), start=miny+1, end=maxy+1) -
          stock(object)
      })
  }
)

# }}}

# fwdWindow {{{

#' fwdWindow
#' @rdname fwdWindow
#' @param end Last year to extend the object to. Defaults to the last year of `x`.
#' @param nsq Default number of most recent years used to compute each slot.
#' @param fun Function applied to each slot: `"mean"`, `"geomean"` or `"sample"`. A named vector sets it per slot.
#' @param years Named list giving, per slot, either a number of most recent years or a vector of years to use.
#' @details
#' For 'FLStock'
#' @examples
#' data(ple4)
#' # Use mean of last three years and extend until 2020
#' fut <- fwdWindow(ple4, end=2020)
#' # Check values on catch.wt
#' catch.wt(fut)[, ac(2015:2020)]
#' # Use mean of the 2010:2015 period
#' fut <- fwdWindow(ple4, end=2020, years=2010:2015)
#' # Use last three years mean, but last five for 'wt'
#' fut <- fwdWindow(ple4, end=2020, nsq=3, years=list(wt=5))
#' stock.wt(fut)[, ac(2013:2020)]
#' catch.sel(fut)[, ac(2013:2020)]
#' # Resample from last years for 'wt'
#' fut <- fwdWindow(ple4, end=2020, nsq=3, fun=c(wt='sample'))
#' # Years to resample can be different for 'catch.sel'
#' fut <- fwdWindow(ple4, end=2020, nsq=3,
#'   fun=c(wt='sample', catch.sel='sample'), years=c(wt=10, catch.sel=5))
#' # 'wt' slot has been resampled,
#' stock.wt(fut)[, ac(2015:2020)]
#' # while others have used a 3 year average
#' catch.sel(fut)[, ac(2015:2020)]

setMethod("fwdWindow", signature(x="FLStock", y="missing"),
  function(x, end=dims(x)$maxyear, nsq=3, fun=c("mean", "geomean", "sample"),
    years=list(wt=nsq, mat=nsq, m=nsq, spwn=nsq, discards.ratio=nsq,
    catch.sel=nsq)) {

    # RETURN if no new years
    if(dims(x)$maxyear == end)
      return(x)

    # DIMS
    dx <- dim(x)

    # PARSE years and add missing elements with defaults
    pyears <- eval(formals()$years)
    pyears[names(years)] <- as.list(years)

    # PARSE years
    pyears <- lapply(pyears, function(y) {
      if (length(y) == 1)
        dimnames(x)$year[seq(dx[2] - y + 1, dx[2])]
      else
        match(y, dimnames(x)$year)
    })

    # EXTEND x with window
    res <- window(x, end=end, extend=TRUE, frequency=1)

    # SET window years
    # BUG: zero
    wyrs <- seq(dx[2] + 1, dim(m(res))[2])

    # EXTRACT 'fun' names and find empty
    inms <- !nzchar(names(fun))

    # IF one argument, USE on all blocks
    if (length(fun) == 1 & !is.list(fun)) {
      funs <- setNames(rep(list(match.arg(fun)), 6), nm=names(pyears))
    # IF 2 or more
    } else {
      # ANY unnamed function? SET as default
      if (sum(inms) == 1) {
        funs <- setNames(rep(fun[inms], 6), nm=names(pyears))
      # ELSE set 'mean'
      } else {
        funs <- setNames(rep("mean", 6), nm=names(pyears))
      }

      # ASSIGN other fun values
      funs[names(fun[!inms])] <- fun[names(fun[!inms])]
    }
    
    # CREATE year sample (iters * no. window years)
    if('sample' %in% funs) {
      ysamp <- sample(pyears$wt, dx[6] * length(wyrs), replace=TRUE)
    }

    # SETUP functions
    funs <- lapply(funs, function(f) switch(f,
      "mean"=yearMeans,
      "geomean"=function(g) exp(yearMeans(log(g))),
      "sample"=function(g) {
        ys <- split(ysamp, rep(seq_len(dx[6]), each=length(wyrs)))
        unlist(lapply(seq_len(dx[6]), function(j)
          c(aperm(g[, ys[[j]],,,, j]@.Data, c(1,3,4,5,6,2)))))
      }))

    # wt
    stock.wt(res)[, wyrs] <- funs$wt(stock.wt(res)[, pyears$wt])
    landings.wt(res)[, wyrs] <- funs$wt(landings.wt(res)[, pyears$wt])
    discards.wt(res)[, wyrs] <- funs$wt(discards.wt(res)[, pyears$wt])

    # n (ratios)
    landings.n(res)[, wyrs] <- funs$discards.ratio(
      landings.n(res)[, pyears$discards.ratio] /
      (catch.n(res)[, pyears$discards.ratio] + 1e-16))

    discards.n(res)[, wyrs] <- funs$discards.ratio(
      discards.n(res)[, pyears$discards.ratio] /
      (catch.n(res)[, pyears$discards.ratio] + 1e-16))

    # DO catch.wt from landings.wt and discards.wt to match fwd()
    catch.wt(res)[, wyrs] <- computeCatch(res, 'wt')[, wyrs]

    # m
    m(res)[, wyrs] <- funs$m(m(res)[, pyears$m])

    # mat
    mat(res)[, wyrs] <- funs$mat(mat(res)[, pyears$mat])

    # spwn
    m.spwn(res)[, wyrs] <- funs$spwn(m.spwn(res)[, pyears$spwn])
    harvest.spwn(res)[, wyrs] <- funs$spwn(harvest.spwn(res)[, pyears$spwn])

    # harvest
    if(!identical(pyears$catch.sel, pyears$wt)) {
      ysamp <- sample(pyears$catch.sel, dx[6] * length(wyrs), replace=TRUE)
    }
    harvest(res)[, wyrs] <- funs$catch.sel(harvest(res)[, pyears$catch.sel])

    # RESCALE selectivity, need it if F gone too low (F=0)
    harvest(res)[, wyrs] <- harvest(res)[, wyrs] %/%
      apply(harvest(res)[, wyrs], 2:6, max)

    return(res)
  }
) # }}}

# adjust {{{

#' Recalculate to adjust abundances to F and M
#' 
#' An FLStock object is projected forward using the initial abundances and
#' the total mortality-at-age per timestep. New values for the stock.n and
#' catch.n slots are calculated, assuming that harvest and m are correct.
#' This calculation provides a test of the internal consistency of the object.
#'
#' @param object an \code{FLStock} object
#' @return \code{FLStock} object
#'
#' @seealso \code{\link{harvest}}
#'
#' @docType methods
#' @examples
#' data(ple4)
#' test <- adjust(ple4)
#' # Difference in catch due to estimation error
#' plot(FLStocks(PLE=ple4, TEST=test))

# TODO ADD fbar input, ADD SRR 
# NEEDS stock.n, m, f year 1

setMethod("adjust", signature(object="FLStock"),
  function(object) {

    # DIMS
    dm <- dim(object)

    # EXTRACT slots
    sn <- stock.n(object)
    sm <- m(object)
    sf <- harvest(object)

    # PLUSGROUP
    pg <- sn[dm[1],,, dm[4]] * exp(-sf[dm[1],,, dm[4]] - sm[dm[1],,, dm[4]])
 
    # LOOP over years
    for (i in seq(dm[2] - 1)) {
      # and seasons
      for (j in seq(dm[4])) {
        # IF not last season
        if (j != dm[4]) {
          sn[, i,, j+1] <- sn[, i,, j] * exp(-sf[,i,,j] - sm[,i,,j])
        # IF last season
        } else {
          sn[-1, i+1,, 1] <- sn[-dm[1], i,, j] * exp(-sf[-dm[1], i,, j] - 
            sm[-dm[1], i,, j])
          sn[dm[1], i+1,, 1] <- sn[dm[1], i+1,, 1] + pg[, i,, 1]
        }
      }
    }

  # RECONSTRUCT n
  stock.n(object) <- sn
  
  # and catches/landings/discards

  catch.n(object) <- sn * sf / (sm + sf) * (1 - exp(-sf - sm))
  landings.n(object)[is.na(landings.n(object))] <- 0
  discards.n(object)[is.na(discards.n(object))] <- 0
  
  landings.n(object) <- catch.n(object) * landings.n(object) / 
    (discards.n(object) + landings.n(object))

  discards.n(object) <- catch.n(object) - landings.n(object)
  
  catch(object) <- computeCatch(object)  

  return(object)
  }
) # }}}

# qapply		{{{
setMethod('qapply', signature(X='FLStock', FUN='function'),
	function(X, FUN, ..., exclude=missing, simplify=FALSE) {
		
    FUN <- match.fun(FUN)
  
    slots <- c("catch", "catch.n", "catch.wt", "discards", "discards.n",
      "discards.wt", "landings", "landings.n", "landings.wt", "stock",
      "stock.n", "stock.wt", "m",  "mat", "harvest", "harvest.spwn", "m.spwn")

		if(!missing(exclude))
      slots <- slots[!slots %in% exclude]

    res <- setNames(as.list(slots), nm=slots)

    for(i in seq(slots)) {
      res[[i]] <- do.call(FUN, list(slot(X, slots[i]), ...))
    }
    # RETURN object class if FLQuant elements
    if(is(res[[1]], "FLQuant")) {
    
      for(i in slots) {
        slot(X, i) <- res[[i]]
      }

      dims <- dims(X)
      range <- c(min=dims$min, max=dims$max,
        plusgroup=min(dims$max, X@range['plusgroup']),
		    minyear=dims$minyear, maxyear=dims$maxyear, 
        minfbar=unname(range(X)['minfbar']),
        maxfbar=unname(range(X)['maxfbar']))

      range(X) <- range

      return(X)
    }

    if(simplify)
      res <- unlist(res)

		return(res)
	}
)   # }}}

# summary {{{
setMethod("summary", signature(object="FLStock"),
	function(object, ...){

    callNextMethod()

    # Values
    cat("Metrics: \n")

    metrics <- c("rec", "ssb", "catch", "fbar")

    for(i in metrics) {
      met <- try(iterMedians(do.call(i, list(object))), silent=TRUE)
      if(is(met, "FLQuant"))
        cat(" ", paste0(i, ":"),
          paste(format(range(met), trim=TRUE, digits=2), collapse=' - '),
          paste0(" (", units(met), ")"),
          "\n")
      else
        cat(" ", paste0(i, ": NA - NA (NA)\n"))
    }
  }
) # }}}

# aac {{{

#' @rdname aac
#' @param metric Slot or metric to use, defaults to "catch.n"
#' @examples
#' # catch curve from FLStock, takes catch.n
#' acc(ple4)
#' # Takes landings.n
#' acc(ple4, metric="landings.n")

setMethod("acc", signature(object="FLStock"),
  function(object, metric="catch.n", 
  ages=seq(range(object, 'minfbar'), range(object, 'plusgroup') - 1)) {

  inp <- do.call(metric, list(object))[ages]

  res <- acc(inp)

  units(res) <- 'z'

  return(res)
})
# }}}

# ages {{{
setMethod("ages", signature(object="FLStock"),
  function(object) {
  res <- FLQuant(an(dimnames(object)$age), dimnames=dimnames(object),
    units="")
  return(res)
  }
)
# }}}

# ffwd {{{ 

#' Project forward an FLStock for a fbar target
#'
#' Projection of an FLStock object for a fishing mortality target does not
#' always require the features of fwd().Fast-forward an FLStock object for a fishing mortality yearly target only.
#' 
#' @param object An *FLStock*
#' @param sr A stock-recruit relationship, *FLSR* or *predictModel*.
#' @param fbar Yearly target for average fishing mortality, *FLQuant*.
#' @param control Yearly target for average fishing mortality, *fwdControl*.
#' @param deviances Deviances for the strock-recruit relationsip, *FLQuant*.
#'
#' @return The projected *FLStock* object.
#'
#' @author Iago MOSQUEIRA (MWR), Henning WINKEL (JRC).
#' @seealso \link[=ffwd]{fwd}
#' @keywords models
#' @examples
#' data(ple4)
#' sr <- predictModel(model=bevholt, params=FLPar(a=140.4e4, b=1.448e5))
#' # Project for fixed Fbar=0.21
#' run <- ffwd(ple4, sr=sr, fbar=FLQuant(0.21, dimnames=list(year=1958:2017)))
#' plot(run)

ffwd <- function(object, sr, fbar=control, control=fbar, deviances="missing") {

  # HANDLE fwdControl
  if(is(fbar, "fwdControl")) {

    # CHECK single target per year & no max/min
    if(length(fbar$year) != length(unique(fbar$year)))
      stop("ffwd() can only project for yearly targets, try calling FLasher::fwd().")

    # CHECK no max/min TODO: BETTER check
    if(any(is.na(iters(fbar)[, "value",])))
      stop("ffwd() can only handle targets and not min/max limits, try calling FLasher::fwd().")

    # CHECK target is fbar/f
    if(!all(fbar$quant %in% c("f", "fbar")))
      stop("ffwd() can only project for f/fbar targets, try calling FLasher::fwd().")
  
    # CONVERT to FLQuant
    fbar <- m(object)[1, ac(fbar$year), 1] %=% fbar$value
  }
  
  # PROPAGATE if needed
  nit <- max(c(dim(object)[6], dim(sr)[6], dim(fbar)[6]))
  object <- propagate(object, nit)
  
  # GET recruitment age
  recage <- dims(object)$min
  
  # PROJECTION years
  yrs <- dimnames(fbar)$year
  
  # NECESSARY years as dim
  idy <- match(yrs, dimnames(object)$year)
  idy <- seq(idy[1] - max(1, recage), idy[length(idy)])
  
  # SUBSET for projection years
  obj <- object[, idy]
  
  # DIMS
  dm <- dim(obj)
  dms <- dims(obj)
  
  # EXTRACT slots
  naa <- stock.n(obj)
  maa <- m(obj)
  faa <- harvest(obj)
  sel <- catch.sel(obj)
  
  # DEVIANCES
  if(missing(deviances)) {
    deviances <- rec(obj) %=% 1
  }

  # PARSE sr
  if(is(sr, "FLQuant")) {
    sr <- predictModel(model=rec~a, params=FLPar(c(expand(sr, year=yrs)[, yrs]),
      dimnames=list(params="a", year=yrs, iter=dimnames(sr)$iter)))
  } else {
    sr@params <- as(expand(as(sr@params, 'FLQuant'), year=yrs), 'FLPar')
  }
  
  # SUBSET and EXPAND (JIC) if unit > 1
  deviances <- expand(window(deviances, start=yrs[1], end=yrs[length(yrs)]),
    unit=dimnames(obj)$unit)
  
  # COMPUTE harvest
  fages <- range(object, c("minfbar", "maxfbar"))
  
  faa[, yrs] <- (sel[, yrs] %/%
    unitMeans(quantMeans(sel[ac(seq(fages[1], fages[2])), yrs]))) %*% fbar

  faa[is.na(faa)] <- 0
  
  # COMPUTE SRP multiplier
  waa <- stock.wt(obj)
  mat <- mat(obj)
  msp <- m.spwn(obj)
  fsp <- harvest.spwn(obj)
  srp <- exp(-(faa * fsp) - (maa * msp)) * waa * mat
  
  # DEAL with potential covars
  covars <- NULL
  if(is(sr, 'FLSR')) {
    if (length(sr@covar) > 0)
      covars <- window(sr@covar, start=yrs[1], end=yrs[length(yrs)])
  }
  
  # CHECK for mat > 0 if recage is 0
  if(recage == 0 & any(mat(object)[ac(recage),] > 0))
    warning("Recruitment age in object is '0' and maturity for that age is set greater than 0. Contribution of age 0 SSB to recruitment dynamics is being ignored.")
  
  # LOOP over obj years (i is new year)
  for (i in yrs) {

    ia <- ac(an(i) - 1)
    ir <- ac(an(i) - recage)
  
    # n
    naa[-1, i] <- naa[-dm[1], ia] * exp(-faa[-dm[1], ia] - maa[-dm[1], ia])

    # DEBUG:
    # N 2024
    # maa[-dm[1], ia] / stock.n(futa)[-26,'2024']
    # N 2025
    # naa[-1, i] / stock.n(futa)[-1,'2025']
    # Z
    # z(futa)[-dm[1],'2024']
    # faa[-dm[1], ia] + maa[-dm[1], ia]

    # pg
    naa[dm[1], i] <- naa[dm[1], i] +
      naa[dm[1], ia] * exp(-faa[dm[1], ia] - maa[dm[1], ia])

    # eval model: rep & divide for unit (sex),
    naa[1, i] <- rep(c(eval(sr@model[[3]],
      # params,      
      c(as(sr@params[, i], 'list'), list(
      # ssb * srp,
      ssb=c(colSums(unitSums(naa[, ir] * srp[, ir]), na.rm=TRUE))),
      # covars,
      lapply(covars, '[', 1, i)))) / dm[3], each=dm[3]) *
      # & deviances
      c(deviances[, i])
  }
  
  # UPDATE stock.n & harvest
  stock.n(object)[, yrs] <- naa[, yrs]
  harvest(object)[, yrs] <- faa[, yrs]
  
  # UPDATE stock,
  stock(object) <- computeStock(object)
  
  # and catch.n
  catch.n(object)[, yrs] <- (naa * faa / (maa + faa) *
    (1 - exp(-faa - maa)))[, yrs]
  
  # SET landings.n & discards.n to 0 if NA
  landings.n(object)[, yrs][is.na(landings.n(object)[, yrs])] <- 0
  discards.n(object)[, yrs][is.na(discards.n(object)[, yrs])] <- 0
  
  # CALCULATE landings.n from catch.n and ratio
  landings.n(object)[, yrs] <- (catch.n(object) * (landings.n(object) / 
    (discards.n(object) + landings.n(object))))[, yrs]
  
  # CALCULATE discards
  discards.n(object)[, yrs] <- (catch.n(object) - landings.n(object))[, yrs]
  
  # COMPUTE average catch.wt
  catch.wt(object)[, yrs] <- weighted.mean(
    FLQuants(L=landings.wt(object), D=discards.wt(object)),
    FLQuants(L=landings.n(object), D=discards.n(object)))[, yrs]
  
  # COMPUTE catch
  catch(object)[, yrs] <- quantSums(catch.n(object) *
    catch.wt(object))[, yrs]
  
  return(object)
}

# }}}

# ageopt {{{

#' Age at which a cohort reaches its maximum biomass, calculated by year
#'
#' The optimal (or critical) age is the transition point when a cohort achieves
#' its maximum biomass in the absemce of fishing, i.e. losses due to natural
#' mortality are now greater than gains due to increase in individual biomass.
#'
#' @param object An object of class 'FLStock'
#'
#' @return The age at which maximum biomass is reached, an 'FLQuant'.
#'
#' @name ageopt
#' @rdname ageopt
#' @aliases ageopt,FLStock-method
#'
#' @author The FLR Team
#' @seealso \link{FLStock}
#' @keywords methods
#' @examples
#' data(ple4)
#' ageopt(ple4)

setMethod("ageopt", signature(object="FLStock"),
  function(object) {
  
    # SET future Fbar to zero
    fbar <- fbar(object)[, -1] %=% 0

    # REMOVE last year
    object <- window(object, start=dims(object)$minyear - 1)
  
    # SET NaA to 1 in first age
    stock.n(object)[1] <- 1

    # PROJECT for fbar target and rec=1
    object <- ffwd(object, fbar=fbar,
      sr=predictModel(model="geomean", params=FLPar(a=1)))[, -1]
  
    # COMPUTE biomass
    res <- stock.wt(object)[, -1] * stock.n(object)[, -1]
  
    # COMPUTE age with max biomass
    if (is.na(range(object, "plusgroup"))) {
      res <- apply(res, c(2:6), function(x) as.numeric(names(x)[x == max(x)]))
    } else {
      res <- apply(res[-dim(res)[1]], c(2:6), function(x)
        as.numeric(names(x)[x==max(x)]))
    }

    units(res) <- ""

    return(res)
  }
)
# }}}

# update(FLStock, ...) {{{

setMethod("update", signature(object="FLStock"),
  function(object, ...) {

    res <- callNextMethod()

    slots <- names(list(...))

    # RECALCULATE aggregates
    if(!"landings" %in% slots)
      landings(res) <- computeLandings(res)
    if(!"discards" %in% slots)
      discards(res) <- computeDiscards(res)
    if(!"catch" %in% slots)
      catch(res) <- computeCatch(res)
    if(!"stock" %in% slots)
      stock(res) <- computeStock(res)

    return(res)
  }
)
# }}}

# computeHarvest, recomputeHarvest {{{

#' Computes fishing mortality from abundances, catches and natural mortality
#'
#' Objects or class 'FLStock' already contain a 'harvest' slot to store
#' estimates of fishing mortality at age, for example those obtained from
#' a stock assessment method. Fishing mortality at age can be recalculated
#' using two methods: 
#'
#' @param object An object of class 'FLStock'.
#' @param units Harvest to be computed as 'f' or 'hr', 'character'.
#'
#' @return An 'FLQuant' with the calculated fishing mortalities at age.
#'
#' @author The FLR Team
#' @seealso [FLStock-class] [harvest()] [FLQuant-class]
#' @keywords manip
#' @examples
#' data(ple4)
#' # Compute 'f' from stock.n and Baranov
#' computeHarvest(ple4)
#' # Recomputes all F at age by solving catch Baranov
#' recomputeHarvest(ple4)

setMethod("computeHarvest", signature(object="FLStock", catch="missing"),
  function(object, units=NULL) {

  # AVOIDS recursive default argument 
  if(is.null(units))
    units <- units(harvest(object))

  res <- switch(match.arg(units, choices=c("f", "hr", "NA")),
    "f"=harvest(stock.n(object), catch.n(object), m(object), recompute=FALSE),
    "NA"=harvest(stock.n(object), catch.n(object), m(object), recompute=FALSE),
    "hr"=catch.n(object) / stock.n(object))

  res[is.na(res)] <- 0

  units(res) <- units

  return(res)
  }
)

recomputeHarvest <- function(x) {
  harvest(stock.n(x), catch.n(x), m(x), recompute=TRUE)
}
# }}}

# discardsRatio {{{

#' Compute the ratio of discards to total catch in numbers or weight
#'
#' A calculation is made of the proportion of discards over total catch at age, 
#' either as numbers (value = 'numbers') or weight (value = 'weight'), or for
#' the total discards and catch in biomass (value = 'total').
#'
#' @param object An object of class 'FLStock'
#' @param value One of 'numbers' (default), 'weight' or 'total'.
#'
#' @return The discards ratio (between 0 and 1), 'FLQuant'
#'
#' @name discardsRatio
#' @rdname discardsRatio
#'
#' @author The FLR Team
#' @seealso [FLStock-class]
#' @keywords arith
#' @examples
#' data(ple4)
#' # Discards ratio at age in numbers
#' discardsRatio(ple4)
#' # Total proportion of discards by year
#' discardsRatio(ple4, value="total")

discardsRatio <- function(object, value=c("numbers", "weight", "total")) {

  # SWITCH over value
  switch(match.arg(value),
  # Numbers at age
  numbers=(discards.n(object) / (catch.n(object))),
  # Weight at age
  weight=(discards.n(object) * discards.wt(object)) /
    (catch.n(object) * catch.wt(object)),
  # Total biomass
  total=(discards(object) / (landings(object) + discards(object)))
  )
} 
# }}}

# fec {{{
setMethod("fec", signature(object="FLStock"),
  function(object) {

    res <- stock.n(object) * exp(-(harvest(object) * 
      (harvest.spwn(object)) + m(object) * (m.spwn(object)))) *
      stock.wt(object) * mat(object)

    units(res) <- ""

    return(res)
  }
)
# }}}

# leslie {{{

#' @rdname leslie
#' @aliases leslie,FLStock,missing-method
#' @examples
#' data(ple4)
#' leslie(ple4)
#' # Subset for a single year matrix
#' leslie(ple4[,'2000'])

setMethod("leslie", signature(object="FLStock", fec="missing"),
  function(object) {

    return(leslie(object, fec(object)))
  }
)

#' @rdname leslie
#' @aliases leslie,FLStock,FLQuant-method
setMethod("leslie", signature(object="FLStock", fec="FLQuant"),
  function(object, fec) {

    # Numbers at age at spawning time
    survivors <- stock.n(object) * exp(-(harvest(object) * 
      (harvest.spwn(object)) + m(object) * (m.spwn(object))))

    return(leslie(survivors, fec))
  }
)
# }}}

# wt_at_time {{{

#' Interpolate cohort weights at any time within the year
#'
#' Interpolates weights-at-age at a fraction of the year, following each cohort
#' between consecutive season nodes. The node after the last season is the next
#' year's first season at age + 1. Annual input (one season) interpolates
#' across years. The plus group and final year have no successor, so w1 = w0.
#'
#' @param x An FLQuant of weights at the start of each season. Annual objects (one 
#'   season) are also accepted.
#' @param time Fraction of the year in \\[0, 1\\] at which to interpolate.
#' @param method Interpolation method: one of "linear", "cuberoot", "loglin"
#'   or "power".
#' @param k Exponent used by the "power" method.
#'
#' @return An FLQuant with the same age, year, unit, area and iter dimensions,
#'   and a single season named after \code{time}.
#'
#' @examples
#' x <- FLQuant(NA, dimnames = list(age = 1:3, year = 2000:2002, season = 1:4))
#' x[] <- 1 + outer(1:3, 2000:2002, function(a, y) 0.2 * a + 0.3 * (y - 2000))
#' wt_at_time(x, time = 0.25, method = "linear")

wt_at_time <- function(x, time = 0.5, method = c("linear", "cuberoot", "loglin", "power"), k = 2) {

  # CHECK input args
  method <- match.arg(method)
  stopifnot(is.numeric(time), length(time) == 1, time >= 0, time <= 1)

  # EXTRACT elements
  A  <- x@.Data
  d  <- dim(A)
  na <- d[1]; ny <- d[2]; ns <- d[4]

  # SET position in the seasonal grid
  pos <- time * ns
  s0  <- min(floor(pos) + 1, ns)
  f   <- pos - (s0 - 1)

  w0 <- A[, , , s0, , , drop = FALSE]
  if (s0 < ns) {
    w1 <- A[, , , s0 + 1, , , drop = FALSE]
  } else {
    w1 <- w0
    if (na > 1 && ny > 1)
      w1[1:(na - 1), 1:(ny - 1), , 1, , ] <- A[2:na, 2:ny, , 1, , , drop = FALSE]
  }

  # COMPUTE by method
  wt <- switch(method,
    linear   = w0 + f * (w1 - w0),
    cuberoot = (w0^(1/3) + f * (w1^(1/3) - w0^(1/3)))^3,
    loglin   = w0 * (w1 / w0)^f,
    power    = w0 + (f^k) * (w1 - w0)
  )

  # ASSIGN
  res <- x[, , , 1, , , drop = FALSE]
  res@.Data[] <- wt
  dimnames(res) <- list(season="all")

  res
}
# }}}

# zzz.R
# FLCore/R/zzz.R

# Copyright 2003-2015 FLR Team. Distributed under the GPL 2 or later
# Maintainer: Iago Mosqueira, EC JRC G03
# $Id: zzz.R 1635 2012-06-12 09:20:08Z imosqueira $


.onAttach <- function(lib,pkg) {
  pkgdesc <- packageDescription("FLCore")
  builddate <- gsub(';.*$', '', pkgdesc$Packaged)
  if(length(builddate) == 0)
    builddate <- date()
  packageStartupMessage(paste("FLCore (Version ", pkgdesc$Version, ", packaged: ", builddate, ")", sep = ""))
}

# SET iter S3 to call iter(ANY) S4
.onLoad <- function(lib, pkg) {
  setOldClass(c("containeriter", "iter"))
}

# ac
ac <- function(x, ...)
  as.character(x, ...)

# an
an <- function(x, ...)
  as.numeric(x, ...)

# find_original_name(s) {{{

#' Find Original Function Names
#'
#' Locates the original name and package of a function by matching its body
#' and formals across loaded namespaces and environments.
#'
#' @param fun A function object.
#' @param funs A list or vector of function objects.
#'
#' @return Character string (or vector) with the function name in the format
#'   `"package::name"` or `".GlobalEnv::name"`. Returns `"NULL"` if the
#'   function is a null function or cannot be matched.
#'
#' @details
#' `find_original_name()` searches for a matching function by:
#'
#' 1. Checking for a cached `.name` attribute (persists across save/load)
#' 2. Matching both body and formals (strict match)
#' 3. Matching body only (loose match)
#'
#' Search order: `.GlobalEnv` → current namespace → guessed namespace →
#' all loaded namespaces.
#'
#' `find_original_names()` applies `find_original_name()` to a list of
#' functions and returns a character vector.
#'
#' @examples
#' find_original_name(mean)
#' find_original_name(function(x) x + 1)
#'
#' funs <- list(mean, sum, sd)
#' find_original_names(funs)
#'
#' @seealso [environment()], [body()], [formals()]
#' @rdname find_original_name
#' @keywords internal

find_original_name <- function(fun) {

  # CHECK input
  if(!is.function(fun))
    stop("Input must be a function")

  # RETURN cached attribute, works across save & load
  nm <- attr(fun, ".name")
  if(!is.null(nm) && nzchar(nm))
    return(nm)

  # 'NULL' function
  if(is.null(formals(fun)))
    if(is.null(tryCatch(do.call(fun, args=list()), error=function(e) NA)))
      return("NULL")

  fun_body    <- body(fun)
  fun_formals <- formals(fun)

  # FUNCTIONS to match function body and formals
  .match_strict <- function(obj)
    is.function(obj) &&
    identical(body(obj),    fun_body) &&
    identical(formals(obj), fun_formals)

  .match_body <- function(obj)
    is.function(obj) &&
    identical(body(obj), fun_body)

  # FUNCTION to search a namespace
  .search_ns <- function(ns, pkg) {
    objs <- ls(envir=ns, all.names=TRUE)
    for(i in objs) {
      obj <- tryCatch(get(i, envir=ns, inherits=FALSE), error=function(e) NULL)
      if(!is.null(obj) && .match_strict(obj))
        return(paste(pkg, i, sep="::"))
    }
    for(i in objs) {
      obj <- tryCatch(get(i, envir=ns, inherits=FALSE), error=function(e) NULL)
      if(!is.null(obj) && .match_body(obj))
        return(paste(pkg, i, sep="::"))
    }
    NULL
  }

  # GET environment of function
  ns <- environment(fun)

  # SEARCH the global environment
  objs <- setdiff(ls(envir = .GlobalEnv, all.names = TRUE), ".Last.value")

  for(i in objs) {
    obj <- tryCatch(get(i, envir = .GlobalEnv, inherits = FALSE),
                    error = function(e) NULL)
    if(!is.null(obj) && .match_strict(obj))
      return(paste(".GlobalEnv", i, sep = "::"))
  }

  for(i in objs) {
    obj <- tryCatch(get(i, envir = .GlobalEnv, inherits = FALSE),
                    error = function(e) NULL)
    if(!is.null(obj) && .match_body(obj))
      return(paste(".GlobalEnv", i, sep = "::"))
  }

  # SEARCH current namespace
  if(isNamespace(ns)) {
    hit <- .search_ns(ns, getNamespaceName(ns))
    if(!is.null(hit)) return(hit)
  }

  # SEARCH deserialised namespace
  pkg_guess <- sub("^package:", "", environmentName(ns))
  if(nchar(pkg_guess) > 0 && pkg_guess %in% loadedNamespaces()) {
    hit <- .search_ns(asNamespace(pkg_guess), pkg_guess)
    if(!is.null(hit)) return(hit)
  }

  # SCAN all loaded namespaces
  for(pkg in loadedNamespaces()) {
    hit <- .search_ns(asNamespace(pkg), pkg)
    if(!is.null(hit)) return(hit)
  }

  return("NULL")
}

#' @rdname find_original_name

find_original_names <- function(funs) {
  unlist(lapply(funs, find_original_name))
}
# }}}

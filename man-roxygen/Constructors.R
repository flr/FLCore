#' @section Constructor:
#'
#' An unnamed [FLQuant] is used to size the slots; its values are not copied
#' into them. Named arguments can be supplied to initialise individual slots.
#' The `plusgroup` defaults to the maximum age in the sizing object.
#'
#' If `object` is omitted, a supplied `FLQuant` slot is used for sizing,
#' preferring an age-specific slot. If none is supplied, an empty `FLQuant` is
#' used. An [FLQuants] can also be supplied: its elements are passed as
#' name arguments to the constructor function.
#'
#' @param object An `FLQuant` used for sizing, an `FLQuants`, or missing.
#' @param ... Named values for slots. For the `FLQuants` method, additional
#'   arguments are not forwarded to the constructor.

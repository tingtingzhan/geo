


# read stats:::na.omit.default carefully
#' @importFrom stats na.omit
#' @method na.omit POSIXlt
#' @export
na.omit.POSIXlt <- \(object, ...) {
  
  omit <- seq_along(object)[is.na(object)] 
  # base::is.na.POSIXlt is good
  
  if (!length(omit)) return(object)
  
  nm <- names(object)
  object <- object[-omit]
  
  if (any(omit > 0L)) {
    names(omit) <- nm[omit]
    attr(omit, 'class') <- 'omit'
    attr(object, 'na.action') <- omit
  }
  return(object)
  
}



# 'POSIXltlist': a \link[base]{list} of \link[base]{length}-`1L` `POSIXlt` objects with *different* time zone

#' @method is.na POSIXltlist
#' @export
is.na.POSIXltlist <- \(x) {
  x |>
    vapply(FUN = is.na.POSIXlt, FUN.VALUE = NA)
  # base::is.na.POSIXlt
}


#' @importFrom stats na.omit
#' @method na.omit POSIXltlist
#' @export
na.omit.POSIXltlist <- \(object, ...) {
  
  id <- object |>
    is.na.POSIXltlist()
  
  omit <- seq_along(object)[id] 
  # base::is.na.POSIXlt is good
  
  if (!length(omit)) return(object)
  
  nm <- names(object)
  object <- object[-omit]
  
  if (any(omit > 0L)) {
    names(omit) <- nm[omit]
    attr(omit, 'class') <- 'omit'
    attr(object, 'na.action') <- omit
  }
  return(object)
  
}



#' @export
format.POSIXltlist <- \(x, ...) {
  x |>
    vapply(FUN = format, ..., FUN.VALUE = NA_character_)
}



#' @method as.double POSIXltlist
#' @export
as.double.POSIXltlist <- \(x, ...) {
  # base::as.double.POSIXlt
  x |>
    vapply(FUN = as.double.POSIXlt, FUN.VALUE = NA_real_)
}


#' @method as.Date POSIXltlist
#' @export
as.Date.POSIXltlist <- \(x, ...) {
  # base::as.Date.POSIXlt
  x |>
    lapply(FUN = as.Date.POSIXlt) |>
    do.call(what = 'c', args = _)
}


#' @title One or More Air Travel Trips using IATA codes
#' 
#' @description 
#' 
#' One or more air travel trips using International Air Transport Association (IATA) airport codes.
#' 
#' @param x \link[base]{character} scalar or \link[base]{vector}
#' 
#' @returns 
#' 
#' The function [iata()] returns a \link[base]{list} of `'iata'` objects.   
#' 
#' The `S3` class `'iata'` \link[base]{inherits} from the `S3` class \link[sf]{sf}.
#' 
#' @examples 
#' iata('NRT-HNL-YVR')
#' iata('CTU-PEK-ICN-JFK, EWR-IAH-LIM')
#' 
#' @name iata
#' @export
iata <- \(x) UseMethod(generic = 'iata')


#' @rdname iata
#' @export
iata.character <- \(x) {
  ret <- x |>
    strsplit(split = ', ', fixed = TRUE) |>
    unlist(use.names = FALSE) |> 
    strsplit(split = '-', fixed = TRUE) |>
    lapply(FUN = iata_int)
  class(ret) <- c('iatalist', 'listof', 'list')
  return(ret)
}


#' @importFrom sf st_coordinates
iata_int <- \(x) {
  
  if (!is.character(x)) stop('input airport codes must be character')
  if (anyNA(x) || !all(nzchar(x))) stop('illegal input airport codes')
  if (length(x) < 2L) stop('a trip must have >=2 airports')
  
  id <- x |>
    toupper() |>
    match(table = airports_ip2location$iata, nomatch = NA_integer_)
  if (anyNA(id)) stop('must use IATA code')
  
  z <- airports_ip2location[id, , drop = FALSE]
  class(z) <- c('iata', class(z))
  return(z)
  
}



#' @importFrom geosphere distGeo
#' @importFrom sf st_coordinates
distGeo_ <- \(x, nm) {
  n <- nrow(x)
  sq1 <- seq_len(n-1L)
  sq2 <- seq_len(n)[-1L]
  coords <- x |>
    st_coordinates()
  ret <- distGeo(p1 = coords[sq1,], p2 = coords[sq2,]) # in meters
  nm <- eval(nm[[2L]], envir = x) # `nm` must be one-sided formula
  names(ret) <- sprintf(fmt = '%s \u2708 %s', nm[sq1], nm[sq2])
  class(ret) <- 'distGeo'
  return(ret)
}


#' @export
format.distGeo <- \(x, ...) {
  n <- length(x) + 1L
  x <- x / 1609.34 # in miles
  z <- character(length = n)
  z[1L] <- sprintf(fmt = '%s: %.0f miles', names(x[1L]), x[1L])
  z[n] <- sprintf(fmt = '%s: %.0f miles', names(x[n-1L]), x[n-1L])
  if (n > 2L) {
    for (i in 2:(n-1L)) {
      z[i] <- sprintf(
        fmt = '%s: %.0f miles\n%s: %.0f miles', 
        names(x[i-1L]), x[i-1L],
        names(x[i]), x[i]
      )
    }
  }
  return(z)
}



#' @export
format.iata <- \(x, fmt = '%.1f', ...) {
  m_ <- x |>
    distGeo_(nm = ~ iata)
  ret = cbind(
    Miles = m_ / 1609.34, # ?grid::convertUnit does not have meter/miles conversion
    Kilometer = m_ / 1e3
  )
  ret[] <- sprintf(fmt = fmt, ret)
  ret |> 
    noquote(right = TRUE)
}


#' @export
print.iata <- \(x, ...) {
  
  x |>
    format.iata() |>
    print()
  cat('\n')
  
  return(invisible())
  
}








#' @export
print.iatalist <- \(x, ...) {
  
  x |>
    lapply(FUN = print.iata, ...)
  
  x |>
    vapply(FUN = \(i) {
      z <- i |>
        distGeo_(nm = ~ iata) |>
        sum()
      z / 1609.34
    }, FUN.VALUE = NA_real_) |>
    sum() |> 
    sprintf(fmt = 'Total Mileage: %.1f') |> 
    cat()
  
  x |> 
    plot.iatalist() |> 
    print() # ?htmlwidgets:::print.htmlwidget
  
}







#' @importFrom scales pal_hue
#' @export
plot.iatalist <- \(
    x, 
    ..., 
    col = pal_hue()(n = length(x)),
    map = add_TropicPolar()
) {
  
  p <- map
  for (i in seq_along(x)) {
    p <- plot.iata(x = x[[i]], map = p, col = col[i], ...)
  }
  return(p)
  
}




# @param map an htmlwidget of world map, default is the return of the function \link[plotly]{plot_geo}
# @param col \link[base]{character} scalar
# @references 
# \url{https://plotly.com/r/lines-on-maps/}
#' @export
plot.iata <- \(x, ...) {
  add_iata(x = x, ...)
}




#' @importFrom plotly add_markers add_segments
#' @importFrom sf st_coordinates
#' @importFrom scales pal_hue
add_iata <- \(
  map = add_TropicPolar(),
  x,
  col = pal_hue()(n = 1L),
  ...
) {
  
  coords <- x |>
    st_coordinates()
  lon <- coords[,1L]
  lat <- coords[,2L]
  
  n <- dim(coords)[1L]
  if (n <= 1L) stop('wont happen')
  sq1 <- seq_len(n-1L)
  sq2 <- seq_len(n)[-1L]
  
  marker_text <- x |>
    distGeo_(nm = ~ iata) |>
    format.distGeo() |>
    sprintf(fmt = '%s\n%s', x$shortnm, . = _)
  
  map |>
    add_segments(
      x = lon[sq1], xend = lon[sq2],
      y = lat[sq1], yend = lat[sq2],
      line = list(color = col)
    ) |> 
    add_markers(
      x = lon, y = lat, text = marker_text,
      marker = list(color = col),
      hoverinfo = 'text', 
      hoverlabel = list(font = col, bordercolor = col)
    ) |>
    layout(
      hoverlabel = list(
        align = 'center',
        bgcolor = 'white'
      )
    )
  
}





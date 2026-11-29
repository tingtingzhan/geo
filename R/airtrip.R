

#' @title Air Trip
#' 
#' @param x ..
#' 
#' @examples
#' data.frame(
#'  iata = c('JFK', 'LAX', 'PPT'),
#'  departure = c('2027-04-14 17:30', '2027-04-14 23:00', NA),
#'  arrival = c(NA, '2027-04-14 20:55', '2027-04-15 4:10')
#' ) |>
#'  airtrip()
#' 
#' @name airtrip
#' @export
airtrip <- \(x) UseMethod(generic = 'airtrip')


#' @rdname airtrip
#' @method airtrip data.frame
#' @export
airtrip.data.frame <- \(x) {
  
  if (any(c('iata', 'departure', 'arrival') %notin% names(x))) stop()
  
  z <- x[['iata']] |>
    iata_int() |>
    merge(y = x, by = 'iata') # sf:::merge.sf
  
  fmt_tz <- \(x, tz) {
    as.POSIXlt.character(x = x, tz = tz) |>
      format.POSIXlt(usetz = TRUE)
  }
  
  z$departure_text <- mapply(FUN = fmt_tz, x = z[['departure']], tz = z[['tz']], SIMPLIFY = TRUE) |>
    sprintf(fmt = 'Departure\n%s')
  z$arrival_text <- mapply(FUN = fmt_tz, x = z[['arrival']], tz = z[['tz']], SIMPLIFY = TRUE) |>
    sprintf(fmt = 'Arrival\n%s')
  
  z$departure <- mapply(
    FUN = as.POSIXct.default, SIMPLIFY = TRUE,
    #FUN = as.POSIXlt.character,
    x = z[['departure']], tz = z[['tz']]
  )# |> 
  #  vapply(FUN = as.POSIXct.POSIXlt, FUN.VALUE = NA_real_, USE.NAMES = TRUE) # verified correct
  
  z$arrival <- mapply(
    FUN = as.POSIXct.default, SIMPLIFY = TRUE,
    x = z[['arrival']], tz = z[['tz']]
  )
  
  class(z) <- c('airtrip', 'iata', class(z))
  return(z)
  
}




#' @export
print.airtrip <- \(x, ...) {
  
  NextMethod() # [print.iata()]
  
  x |>
    add_airtrip(x = _) |>
    print()
  
  return(invisible())
  
}




#' @importFrom sf st_coordinates
airtrip_SharedData <- \(x) {
  
  tm <- list(x[['arrival']], x[['departure']]) |>
    lapply(FUN = as.POSIXlt.POSIXct, tz = 'UTC') |>
    c(list(f = c)) |>
    do.call(what = 'Map', args = ) |>
    do.call(what = 'c', args = _) |>
    na.omit.POSIXlt()
  
  id <- attr(tm, which = 'na.action', exact = TRUE)
  
  hovertext <- list(x[['arrival_text']], x[['departure_text']]) |>
    c(list(f = c)) |>
    do.call(what = 'Map', args = ) |>
    unname() |> # friendlier to human eyes
    do.call(what = 'c', args = _)
  
  airplane <- c(
    '\U1f6ec', # Airplane Arrival
    '\U1f6eb' # Airplane Departure
  ) |>
    rep(times = nrow(x))
  
  coords <- x |>
    st_coordinates()
  lon <- coords[,1L] |>
    rep(each = 2L)
  lat <- coords[,2L] |>
    rep(each = 2L)
  
  data.frame(
    lon = lon[-id], lat = lat[-id], 
    text = airplane[-id],
    hovertext = hovertext[-id],
    tm = tm, # 'POSIXlt' in UTC, to be aligned with [add_twilight()]
    color = 'royalblue', # to match the color of '\U1f6ec' and '\U1f6eb'
    time = tm |>
      format(usetz = TRUE) # to be aligned with [subSolarPoint()], etc.
  )
  
}



#' @importFrom plotly add_text
add_airtrip <- \(
  map = add_twilight(time = d[['tm']]),
  x, 
  ...
) {
  
  d <- airtrip_SharedData(x)
  
  map |>
    add_iata(x = x, ...) |> # contains plotly::layout
    add_text(
      data = d,
      x = ~ jitter(lon), y = ~ jitter(lat), 
      text = ~ text, frame = ~ time,
      hovertext = ~ hovertext,
      hoverinfo = 'text', 
      hoverlabel = ~ list(font = color, bordercolor = color)
    )
  
}


#' @export
plot.airtrip <- \(x, ...) add_airtrip(x = x, ...)

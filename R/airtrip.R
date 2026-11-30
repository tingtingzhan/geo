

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
  
  class(z) <- c('airtrip', 'iata', class(z))
  return(z)
  
}


localTime.airtrip <- \(x, ...) {
  
  # raw time from user input
  time <- Map(f = c, x[['arrival']], x[['departure']]) |>
    unlist(use.names = FALSE)
  
  id <- !is.na(time)
  
  tz <- x[['tz']] |>
    rep(each = 2L)
  
  ret <- mapply(
    FUN = as.POSIXlt.character, SIMPLIFY = FALSE,
    x = time[id], tz = tz[id]
  ) |>
    unname() # |>
  #  do.call(what = 'c', args = _) # nah! will convert to same `tz`!!
  
  # to mimic ?stats:::na.omit.default
  attr(ret, which = 'na.action') <- which(!id) |>
    structure(class = 'omit')
  return(ret)
  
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
airtrip_SharedData <- \(
  x, 
  local_time = x |>
    localTime.airtrip(),
  ...
) {
  
  id <- local_time |>
    attr(which = 'na.action', exact = TRUE)
  
  hovertext <- c('Arrival', 'Departure') |>
    rep(times = nrow(x))
  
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
    time = local_time |>
      vapply(FUN = format, usetz = TRUE, FUN.VALUE = NA_character_),
    color = 'royalblue' # to match the color of '\U1f6ec' and '\U1f6eb'
  )
  
}



#' @importFrom plotly add_text
add_airtrip <- \(
  map = add_twilight(time = local_time),
  x, 
  ...
) {
  
  local_time <- x |>
    localTime.airtrip()
  
  d <- airtrip_SharedData(x, local_time = local_time)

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

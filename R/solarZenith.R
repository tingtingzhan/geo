

solarZenithPolygon <- \(time, ...) UseMethod(generic = 'solarZenithPolygon')

#' @export
solarZenithPolygon.listof <- \(time, ...) {
  time |>
    lapply(FUN = solarZenithPolygon, ...) |>
    do.call(what = 'rbind', args = _)
}


# @param sza \link[base]{double} scalar, the solar zenith angle (SZA) \eqn{\theta_z} in radius
# @importFrom Rfast colMins colMaxs # \CRANpkg{RcppParallel} kills \CRANpkg{shiny}
#' @importFrom dplyr group_by summarise
#' @importFrom rlang .data
#' @importFrom sf st_as_sf st_combine st_cast
#' @importFrom matrixStats colMins colMaxs
#' @export
solarZenithPolygon.default <- \(
  time = Sys.time(), 
  sza = pi/2, # sun at horizon
  n = if (abs(sza - pi/2) < .Machine$double.eps) 4L else 1001L, # only the terminator is a great circle!!
  sf = TRUE,
  ...
) {
  
  if (length(time) > 1L) {
    return(solarZenithPolygon.listof(
      time = time, sza = sza, n = n, sf = sf, ...
    ))
  }
  
  if (!is.double(sza) || length(sza) != 1L || is.na(sza)) stop('sza must be double scalar')
  
  if ((sza < 0) || (sza > pi)) stop('`sza` out of range')
  
  ss <- time |>
    subSolarPoint(sf = FALSE)
  sslon <- ss$lon/180*pi
  sslat <- ss$lat/180*pi
  
  ha <- hour_angle_seq(sslat = sslat, sza = sza, length.out = n)
  
  # (sin(x)*sin(sslat) + cos(x)*cos(sslat)*cos(ha)) - cos(sza) # GOLD!!!
  # \url{https://en.wikipedia.org/wiki/Solar_zenith_angle} has analytical solution!!
  # ask Gemini: find analytical solution to \phi in Solar_zenith_angle
  R <- sqrt(sin(sslat)^2 + cos(sslat)^2 * cos(ha)^2)
  cos_sza_R <- cos(sza) / R
  
  id1 <- (abs(cos_sza_R) <= 1)
  if (!all(id1)) {
    ha <- ha[id1]
    cos_sza_R <- cos_sza_R[id1]
  }
  
  alpha <- atan2(
    y = sin(sslat), 
    x = cos(sslat) * cos(ha)
  )
  
  phi <- (alpha + tcrossprod(
    acos(cos_sza_R),
    c(-1, 1)
  )) |>
    t.default() |> # dont forget!
    .wrap(a = pi)
  phi[which(phi < -pi/2)] <- NA_real_
  phi[which(phi > pi/2)] <- NA_real_
  
  n_phi <- (!is.na(phi)) |>
    .colSums(m = 2L, n = dim(phi)[2L])
  
  if (all(n_phi == 1L)) { # hew!!
    
    lat <- phi[!is.na(phi)]
    
  } else {
    
    id2 <- (n_phi > 0L)
    ha <- ha[id2]
    phi <- phi[, id2, drop = FALSE]
    
    ha <- c(ha, rev.default(ha))

    lat <- c(
      phi |> 
        # Rfast::colMins(value = TRUE), # `na.rm = TRUE` is hard-coded
        colMins(na.rm = TRUE), # matrixStats
      phi |> 
        # Rfast::colMaxs(value = TRUE) |>
        colMaxs(na.rm = TRUE) |> # matrixStats
        rev.default()
    )
    
    if (xor(sslat > 0, sza < pi/2)) {
      # hahaha!
      ha <- rev.default(ha)
      lat <- rev.default(lat)
    }
    
  }
  
  z <- cbind(
    lon = (ha + sslon) |>
      .wrap(a = pi),
    lat = lat
  ) / pi * 180
  
  ret <- rbind(z, z[1L, ]) |> # to close the polygon
    as.data.frame.matrix()
  
  ret$time <- time |>
    format(usetz = TRUE)
  
  if (!sf) return(ret)
  
  ret[-nrow(ret), ] |>
    st_as_sf(coords = c('lon', 'lat'), crs = 4326) |>
    group_by(.data$time) |>
    summarise(geometry = st_combine(.data$geometry)) |>
    st_cast(to = 'POLYGON')
  
}





hour_angle_seq <- \(sslat, sza, ...) {
  
  # clockwise / counterclockwise determines which hemisphere is shaded in ?plotly::add_polygons
  
  z <- ifelse(
    test = sslat > 0,
    yes = 2*pi, # summer of Northern Hemisphere
    no = - 2*pi # winter of Northern Hemisphere
  )  |>
    seq.int(
      from = 0, # from sub-solar point
      to = _, 
      ...
    )
  
  if (sza >= pi/2) return(z)
  
  return(z + pi) # otherwise, from the opposite side of the globe!!
  
}





# @details
# The function [twilightPolygons()] finds the latitude and longitude of the borders of
# \describe{
# \item{\href{https://en.wikipedia.org/wiki/Twilight#Civil_twilight}{Civil twilight}}{when the solar zenith angle (SZA) \eqn{\theta_z \in (\frac{90}{180}\pi, \frac{90+6}{180}\pi)}, *enough natural light remains so that artificial light in towns and cities is not needed to see adequately*}
# \item{\href{https://en.wikipedia.org/wiki/Twilight#Nautical_twilight}{Nautical twilight}}{when the solar zenith angle \eqn{\theta_z \in (\frac{90+6}{180}\pi, \frac{90+12}{180}\pi)}, *the human eye finds it difficult, if not impossible, to discern traces of illumination near the sunset or sunrise point of the horizon (first light after nautical dawn but before civil dawn and nightfall after civil dusk but before nautical dusk)*}
# \item{\href{https://en.wikipedia.org/wiki/Twilight#Astronomical_twilight}{Astronomical twilight}}{when the solar zenith angle \eqn{\theta_z \in (\frac{90+12}{180}\pi, \frac{90+18}{180}\pi)}, *the faintest stars detectable by the naked eye (those of approximately the sixth magnitude) will become visible in the evening at astronomical dusk, and become invisible at astronomical dawn*}
# }
# @references
# \url{https://en.wikipedia.org/wiki/Twilight}
# \url{https://en.wikipedia.org/wiki/Terminator_(solar)}
twilightPolygons <- \(time, ...) UseMethod(generic = 'twilightPolygons')

#' @export
twilightPolygons.listof <- \(time, ...) {
  time |>
    lapply(FUN = twilightPolygons, ...) |>
    do.call(what = 'rbind', args = _)
}


#' @export
twilightPolygons.default <- \(
  time = Sys.time(),
  sza = (90 + c(0, 6, 12, 18)) / 180 * pi,
  fillcolor = (50 - 1 + seq_along(sza)) |>
    sprintf(fmt = 'rgba(0, 0, 0, .0%d)'),
  text = c('terminator', 'civil', 'nautical', 'astronomical'),
  ...
) {
  
  if (length(time) > 1L) {
    return(twilightPolygons.listof(
      time = time, sza = sza, fillcolor = fillcolor, text = text, ...
    ))
  }
  
  if (length(sza) != length(fillcolor)) {
    stop('`sza` and `fillcolor` must have same length')
  }
  
  mapply(
    FUN = \(sza, fillcolor, text) {
      z <- solarZenithPolygon(time = time, sza = sza, ...)
      z$fillcolor <- fillcolor
      z$text <- text
      return(z)
    }, 
    sza = sza, fillcolor = fillcolor, text = text,
    SIMPLIFY = FALSE
  ) |>
    do.call(what = 'rbind', args = _)
  
}


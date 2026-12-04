



# @references
# \url{https://en.wikipedia.org/wiki/Subsolar_point}
#' @importFrom sf st_as_sf
subSolarPoint <- \(time = Sys.time(), sf = FALSE, ...) {
  
  time |>
    T2k() |>
    celestial2k() |>
    with(expr = {
      lon = sun_lon |>
        .wrap(a = 180)
      lat = sun_delta
      z <- data.frame(
        lon = lon,
        lat = lat,
        time = time |>
          format(usetz = TRUE),
        text = '\u2600\ufe0f', # sun emoji
        label = sprintf(
          fmt = 'Sun: %s, %s',
          lon |>
            fmt_coords(type = 'lon'),
          lat |>
            fmt_coords(type = 'lat')
        ),
        color = 'darkorange'
      )
      
      if (!sf) return(z)
      
      z |>
        st_as_sf(coords = c('lon', 'lat'), crs = 4326)
      
    })
  
}



# @references
# \url{https://www.timeanddate.com/worldclock/sunearth.html}
# 
#' @importFrom oce moonAngle
#' @importFrom sf st_as_sf
subLunarPoint <- \(time = Sys.time(), sf = FALSE, ...) {
  
  mA <- time |>
    as.POSIXct(tz = 'UTC') |>
    moonAngle(t = _, longitude = 0, latitude = 0)
  # Important!!
  # mA$illuminatedFraction: does not tell wane vs. wax!!
  
  lon <- time |>
    T2k() |>
    celestial2k() |>
    with(expr = {
      mA$rightAscension - gmst
    }) |>
    .wrap(a = 180)
  
  lat <- mA$declination
  
  
  z <- data.frame(
    lon = lon,
    lat = lat,
    time = time |>
      format(usetz = TRUE),
    text = moonEmoji(time = time),
    label = sprintf(
      fmt = 'Moon: %s, %s',
      lon |>
        fmt_coords(type = 'lon'),
      lat |>
        fmt_coords(type = 'lat')
    ),
      color = 'cornflowerblue'
  )
  
  if (!sf) return(z)
  
  z |>
    st_as_sf(coords = c('lon', 'lat'), crs = 4326)

}




#' @importFrom lunar lunar.phase
moonEmoji <- \(time = Sys.time(), ...) {
  
  time |>
    as.Date() |>
    lunar.phase(...) |> # next: find the hour `shift`
    cut.default(
      breaks = seq.int(from = 0, to = 2*pi, length.out = 10L), # for the 9 emoji's
      labels = c('\U1f311', '\U1f312', '\U1f313', '\U1f314', '\U1f315', '\U1f316', '\U1f317', '\U1f318', '\U1f311'),
      include.lowest = TRUE, right = TRUE
    )
}





eclipticPolygon <- \(time, ...) UseMethod(generic = 'eclipticPolygon')

#' @export
eclipticPolygon.listof <- \(time, ...) {
  time |>
    lapply(FUN = eclipticPolygon, ...) |>
    do.call(what = 'rbind', args = _)
}

#' @importFrom dplyr group_by summarise
#' @importFrom rlang .data
#' @importFrom sf st_as_sf st_combine st_cast
#' @export
eclipticPolygon.default <- \(time = Sys.time(), n = 4L, sf = FALSE, ...) {
  
  if (length(time) > 1L) {
    return(eclipticPolygon.listof(
      time = time, n = n, sf = sf, ...
    ))
  }
  
  z <- time |>
    T2k() |>
    celestial2k() |>
    with(expr = {
      ecliptic2geo(
        lambda = seq.int(from = 0, to = 2*pi, length.out = n),
        eps = eps,
        gmst = gmst
      )
    })
  
  z$color <- 'darkorange'
  z$time <- time |>
    format(usetz = TRUE)
  
  if (!sf) return(z)
  
  z[-nrow(z), ] |>
    st_as_sf(coords = c('lon', 'lat'), crs = 4326) |>
    group_by(.data$time, .data$color) |>
    summarise(geometry = st_combine(.data$geometry)) |>
    st_cast(to = 'POLYGON')
  
}


lunarOrbitPolygon <- \(time, ...) UseMethod(generic = 'lunarOrbitPolygon')

#' @export
lunarOrbitPolygon.listof <- \(time, ...) {
  time |>
    lapply(FUN = lunarOrbitPolygon, ...) |>
    do.call(what = 'rbind', args = _)
}

#' @importFrom dplyr group_by summarise
#' @importFrom rlang .data
#' @importFrom sf st_as_sf st_combine st_cast
#' @export
lunarOrbitPolygon.default <- \(time = Sys.time(), n = 4L, sf = FALSE, ...) {
  
  if (length(time) > 1L) {
    return(lunarOrbitPolygon.listof(
      time = time, n = n, sf = sf, ...
    ))
  }
  
  u <- seq.int(from = 0, to = 2*pi, length.out = n)
  
  z <- time |>
    T2k() |>
    celestial2k() |>
    with(expr = {
      
      moon_beta <- asin(sin(i_moon_r) * sin(u))
      # print(moon_beta) # debugging only
      
      moon_lambda <- omega_r + 
        atan2(
          cos(i_moon_r) * sin(u), 
          cos(u)
        )
      # print(moon_lambda) # debugging only
      
      ecliptic2geo(
        lambda = moon_lambda, 
        beta = moon_beta, 
        eps = eps,
        gmst = gmst)
      
    })
  
  z$time <- time |>
    format(usetz = TRUE)
  z$color <- 'cornflowerblue'
  
  if (!sf) return(z)
  
  z[-nrow(z), ] |>
    st_as_sf(coords = c('lon', 'lat'), crs = 4326) |>
    group_by(.data$time, .data$color) |>
    summarise(geometry = st_combine(.data$geometry)) |>
    st_cast(to = 'POLYGON')
  
}













eclipticEquator_lon <- \(time, ...) UseMethod(generic = 'eclipticEquator_lon')

#' @export
eclipticEquator_lon.listof <- \(time, ...) {
  time |>
    lapply(FUN = eclipticEquator_lon, ...) |>
    do.call(what = 'rbind', args = _)
}

#' @importFrom sf st_as_sf
#' @export
eclipticEquator_lon.default <- \(time = Sys.time(), sf = FALSE, ...) {
  
  if (length(time) > 1L) {
    return(eclipticEquator_lon.listof(
      time = time, sf = sf, ...
    ))
  }
  
  z <- time |>
    T2k() |>
    celestial2k()

  lon <- (- z$gast + c(0, 180)) |>
    .wrap(a = 180)
  
  z <- data.frame(
    time = time |>
      format(usetz = TRUE),
    lon = lon, 
    lat = 0,
    color = 'darkorange',
    text = sprintf(
      fmt = '%s\n%s\n\u9ec4\u8d64\u4ea4\u89d2 %.3f\u00b0',
      c('Ascending', 'Descending'),
      lon |>
        fmt_coords(type = 'lon'),
      z$obliquity
    )
  )
  
  if (!sf) return(z)
  
  z |>
    st_as_sf(coords = c('lon', 'lat'), crs = 4326)
  
}


lunarEquator_lon <- \(time, ...) UseMethod(generic = 'lunarEquator_lon')

#' @export
lunarEquator_lon.listof <- \(time, ...) {
  time |>
    lapply(FUN = lunarEquator_lon, ...) |>
    do.call(what = 'rbind', args = _)
}

#' @importFrom sf st_as_sf
#' @export
lunarEquator_lon.default <- \(time = Sys.time(), sf = FALSE, ...) {
  
  if (length(time) > 1L) {
    return(lunarEquator_lon.listof(
      time = time, sf = sf, ...
    ))
  }
  
  z <- time |>
    T2k() |>
    celestial2k() |>
    with(expr = {

      # 黄道坐标系下的白道法向量 n_ecl
      nx_ecl <-  sin(i_moon_r) * sin(omega_r)
      ny_ecl <- -sin(i_moon_r) * cos(omega_r)
      nz_ecl <-  cos(i_moon_r)
      
      # 绕 X 轴旋转 eps 转换到地心赤道坐标系下的白道法向量 n_eq
      nx <- nx_ecl
      ny <- ny_ecl * cos(eps) - nz_ecl * sin(eps)
      nz <- ny_ecl * sin(eps) + nz_ecl * cos(eps)
      
      # 赤道面法向量为 (0, 0, 1)
      # 白道在赤道面上的升交点向量 = (0, 0, 1) × (nx, ny, nz) = (-ny, nx, 0)
      ra_moon_asc <- atan2(nx, -ny)
      
      lon <- ra_moon_asc * 180 / pi - gast + c(0, 180)
      
      # Inclination of the Moon's orbit directly to Earth's equator (ranges ~18.3° to ~28.6°)
      lunarEquator_incl <- acos(cos(eps) * cos(i_moon_r) - sin(eps) * sin(i_moon_r) * cos(omega_r)) * 180 / pi

      lon <- lon |>
        .wrap(a = 180)
      
      data.frame(
        time = time |>
          format(usetz = TRUE),
        lon = lon,
        lat = 0,
        color = 'cornflowerblue',
        text = sprintf(
          fmt = '%s\n%s\n\u767d\u8d64\u4ea4\u89d2 %.3f\u00b0',
          c('Ascending', 'Descending'),
          lon |>
            fmt_coords(type = 'lon'),
          lunarEquator_incl
        )
      )

    })
  
  if (!sf) return(z)
  
  z |>
    st_as_sf(coords = c('lon', 'lat'), crs = 4326)

}




# intersection of the ecliptic and the lunar orbit
lunarNodePoint <- \(time, ...) UseMethod(generic = 'lunarNodePoint')

#' @export
lunarNodePoint.listof <- \(time, ...) {
  time |>
    lapply(FUN = lunarNodePoint, ...) |>
    do.call(what = 'rbind', args = _)
}

#' @importFrom sf st_as_sf
#' @export
lunarNodePoint.default <- \(time = Sys.time(), sf = FALSE, ...) {
  
  if (length(time) > 1L) {
    return(lunarNodePoint.listof(
      time = time, ...
    ))
  }
  
  tmp <- time |>
    T2k() |>
    celestial2k()
  
  z <- tmp |>
    with(expr = {
      ecliptic2geo(
        lambda = omega_r + c(0, pi),
        eps = eps,
        gmst = gmst
      )
    })
  
  z <- data.frame(
    time = time |>
      format(usetz = TRUE),
    z,
    color = 'darkolivegreen',
    text = sprintf(
      fmt = '%s\n%s, %s\n\u9ec4\u767d\u4ea4\u89d2 %.3f\u00b0',
      c('Ascending', 'Descending'),
      z$lon |>
        fmt_coords(type = 'lon'),
      z$lat |>
        fmt_coords(type = 'lat'),
      tmp$i_moon
    )
  )
  
  if (!sf) return(z)
  
  z |>
    st_as_sf(coords = c('lon', 'lat'), crs = 4326)
  
}




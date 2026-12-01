



# @references
# \url{https://en.wikipedia.org/wiki/Subsolar_point}
subSolarPoint <- \(time = Sys.time(), ...) {
  
  time |>
    T2k() |>
    celestial2k() |>
    with(expr = {
      data.frame(
        lon = sun_lon |>
          .wrap(a = 180) ,
        lat = sun_delta,
        time = time |>
          format(usetz = TRUE),
        text = '\u2600\ufe0f', # sun emoji
        label = 'Sun',
        color = 'darkorange'
      )
    })
  
}



# @references
# \url{https://www.timeanddate.com/worldclock/sunearth.html}
# 
#' @importFrom oce moonAngle
subLunarPoint <- \(time = Sys.time(), ...) {
  
  mA <- time |>
    lapply(FUN = as.POSIXct, tz = 'UTC') |>
    do.call(what = 'c', args = _) |>
    moonAngle(t = _, longitude = 0, latitude = 0)
  # Important!!
  # mA$illuminatedFraction: does not tell wane vs. wax!!
  
  sublunar_lon <- time |>
    T2k() |>
    celestial2k() |>
    with(expr = {
      mA$rightAscension - gmst
    })
  
  return(data.frame(
    lon = sublunar_lon |>
      .wrap(a = 180),
    lat = mA$declination,
    time = time |>
      format(usetz = TRUE),
    text = moonEmoji(time = time),
    label = 'Moon',
    color = 'cornflowerblue'
  ))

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
    do.call(what = 'rbind.data.frame', args = _)
}

#' @export
eclipticPolygon.default <- \(time = Sys.time(), n = 4L, ...) {
  
  if (length(time) > 1L) {
    return(eclipticPolygon.listof(
      time = time, 
      n = n, 
      ...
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
  return(z)
  
}


lunarOrbitPolygon <- \(time, ...) UseMethod(generic = 'lunarOrbitPolygon')

#' @export
lunarOrbitPolygon.POSIXltlist <- \(time, ...) {
  time |>
    lapply(FUN = lunarOrbitPolygon, ...) |>
    do.call(what = 'rbind.data.frame', args = _)
}

#' @export
lunarOrbitPolygon.default <- \(time = Sys.time(), n = 4L, ...) {
  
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
  
  return(z)
  
}













eclipticEquator_lon <- \(time, ...) UseMethod(generic = 'eclipticEquator_lon')

#' @export
eclipticEquator_lon.listof <- \(time, ...) {
  time |>
    lapply(FUN = eclipticEquator_lon, ...) |>
    do.call(what = 'rbind.data.frame', args = _)
}

#' @export
eclipticEquator_lon.default <- \(time = Sys.time(), ...) {
  
  if (length(time) > 1L) {
    return(eclipticEquator_lon.listof(
      time = time,
      ...
    ))
  }
  
  z <- time |>
    T2k() |>
    celestial2k()

  return(data.frame(
    time = time |>
      format(usetz = TRUE),
    lon = (- z$gast + c(0, 180)) |>
      .wrap(a = 180), 
    color = 'darkorange',
    incl = z$obliquity |>
      sprintf(fmt = '\u9ec4\u8d64\u4ea4\u89d2 %.3f\u00b0'),
    text = c('Ascending', 'Descending')
  ))
}


lunarEquator_lon <- \(time, ...) UseMethod(generic = 'lunarEquator_lon')

#' @export
lunarEquator_lon.listof <- \(time, ...) {
  time |>
    lapply(FUN = lunarEquator_lon, ...) |>
    do.call(what = 'rbind.data.frame', args = _)
}

#' @export
lunarEquator_lon.default <- \(time = Sys.time(), ...) {
  
  if (length(time) > 1L) {
    return(lunarEquator_lon.listof(
      time = time,
      ...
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
      
      list(
        lon = lon |>
          .wrap(a = 180),
        lunarEquator_incl = lunarEquator_incl
      )
      
    })
  
  return(data.frame(
    time = time |>
      format(usetz = TRUE),
    lon = z$lon,
    color = 'cornflowerblue',
    incl = z$lunarEquator_incl |>
      sprintf(fmt = '\u767d\u8d64\u4ea4\u89d2 %.3f\u00b0'),
    text = c('Ascending', 'Descending')
  ))

}




# intersection of the ecliptic and the lunar orbit
lunarNodePoint <- \(time, ...) UseMethod(generic = 'lunarNodePoint')

#' @export
lunarNodePoint.listof <- \(time, ...) {
  time |>
    lapply(FUN = lunarNodePoint, ...) |>
    do.call(what = 'rbind.data.frame', args = _)
}

#' @export
lunarNodePoint.default <- \(time = Sys.time(), ...) {
  
  if (length(time) > 1L) {
    return(lunarNodePoint.listof(
      time = time, 
      ...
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
  
  return(data.frame(
    time = time |>
      format(usetz = TRUE),
    z,
    color = 'darkolivegreen',
    incl = tmp$i_moon |>
      sprintf(fmt = '\u9ec4\u767d\u4ea4\u89d2 %.3f\u00b0'),
    text = c('Ascending', 'Descending')
  ))
  
}




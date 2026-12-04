

#' @importFrom consec cmod
fmt_coords <- \(x, type = c('lon', 'lat')) {
  type <- match.arg(type)
  z <- x |>
    abs() |>
    cmod(e2 = consec:::dms, n = 3L)
  ifelse(
    test = x < 0,
    yes = switch(type, lon = 'W', lat = 'S'),
    no = switch(type, lon = 'E', lat = 'N')
  ) |>
    sprintf(fmt = '%s %s', z, . = _)
}



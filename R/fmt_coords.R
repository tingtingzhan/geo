

#' @importFrom consec cmod
fmt_coords <- \(x, type = c('lon', 'lat')) {
  type <- match.arg(type)
  z <- x |>
    abs() |>
    cmod(e2 = consec:::dms, n = 3L) |>
    format()
  ifelse(
    test = x < 0,
    yes = switch(type, lon = 'West', lat = 'South'),
    no = switch(type, lon = 'East', lat = 'North')
  ) |>
    sprintf(fmt = '%s %s', z, . = _)
}



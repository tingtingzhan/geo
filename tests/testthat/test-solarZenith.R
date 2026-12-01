

(time = as.POSIXlt('2026-11-26 01:01:01 EST') + 
  60*60*24 * c(0, 90, 180))

expect_true(object = {
  inherits(time, what = 'POSIXct')
})

expect_equal(
  object = as.POSIXlt(time) |>
    attr(which = 'tz'), 
  expected = (as.POSIXlt(time)[1L]) |>
    attr(which = 'tz')
) # ??!!

expect_equal(
  object = time |>
    as.POSIXlt() |>
    attr(which = 'tz'), 
  expected = time[1L] |>
    as.POSIXlt() |>
    attr(which = 'tz')
) # ??!!


time2 = time |>
  lapply(FUN = as.POSIXlt) |>
  as.POSIXltlist()

expect_equal(
  object = time |>
    format(usetz = TRUE),
  expected = time2 |>
    format(usetz = TRUE) # um, how can this be correct hahaha
)


expect_no_error(object = {
  htmltools::tagList(
    add_solarZenith(time = time),
    add_solarZenith(time = time, sza = (90+30)/180*pi),
    add_solarZenith(time = time, sza = (90-30)/180*pi)
  ) |> 
    htmltools::browsable() |>
    print()
})



expect_no_error(object = {
  htmltools::tagList(
    add_solarZenith(time = time2),
    add_solarZenith(time = time2, sza = (90+30)/180*pi),
    add_solarZenith(time = time2, sza = (90-30)/180*pi)
  ) |> 
    htmltools::browsable() |>
    print()
})



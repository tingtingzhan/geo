
library(leaflet)


expect_no_error(object = {
  trip1 = 'NRT-HNL-YVR' |> 
    iata()
  print(trip1)
})


expect_no_error(object = {
  'CTU-PEK-ICN-JFK, EWR-IAH-LIM' |> 
    iata() |>
    print()
})


expect_no_error(object = {
  trip1 |>
    moving_dist2gc() |>
    print()
})




expect_no_error(object = {
  iata('JFK-EWR-PHL-BWI-IAD')[[1L]] |> 
    leaflet() |>
    addTiles() |>
    addMarkers(popup = ~ shortnm) |>
    print()
})



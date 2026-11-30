

#' @importFrom shiny req
#' @importFrom plotly renderPlotly
twilight_server <- \(input, output, session) {
  
  #output$userTime <- renderPrint({
  #  req(input$userTime)
  #  input$userTime
  #}) # for debugging only
  
  output$globe <- renderPlotly(expr = {
    req(input$userTime)
    input$userTime$iso |> # ISO string
      as.POSIXct(format = "%Y-%m-%dT%H:%M:%OSZ", tz = 'UTC') |>
      as.POSIXct(tz = input$userTime$tz) |>
      add_twilight(time = _)
  })
  
}
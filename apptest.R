# Complete the user interface below with a server function that updates
# input$date so that you can only select dates in input$year.
library(shiny)
library(lubridate)
ui <- fluidPage(
  numericInput("year", "year", value = 2020),
  dateInput("date", "date")
)
server <- function(input, output, session){
  observeEvent(input$year,{
    req(input$year)
    daterange <- range(ymd(
      paste0(input$year, "01-01")), ymd(paste0(input$year, "12-31"))
    )
    updateDateInput(session, "date", value = daterange[1])
  })
 
}
shinyApp(ui, server)

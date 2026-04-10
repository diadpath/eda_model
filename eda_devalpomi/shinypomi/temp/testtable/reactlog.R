library(shiny)
library(reactlog)

# tell shiny to log all reactivity
reactlog_enable()

# run a shiny app
shinyApp(ui, server)

# once app has closed, display reactlog from shiny
shiny::reactlogShow()

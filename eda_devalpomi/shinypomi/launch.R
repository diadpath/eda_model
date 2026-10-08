# shiny::runApp(shinyApp(ui,server),launch.browser =TRUE)
#options(shiny.reactlog = TRUE)
getusername <- function() {
  name <- Sys.info()[["user"]]
  return(name)
}
if (getusername() == "marion.legrand") {
  eda_model_path <- "D:/Documents/Projets git/eda_model"
  montepomi_path <- "D:/Documents/Projets git/montepomi"
} else {
  eda_model_path <- "C:/workspace/eda_model"
  montepomi_path <- "C:/workspace/montepomi"
}
shiny_path <- file.path(eda_model_path, "eda_devalpomi/shinypomi/")
ddatawd <- file.path(eda_model_path, "eda_devalpomi/shinypomi/shinydata/")
setwd(shiny_path)
shiny::runApp(shinyAppDir(appDir = shiny_path), launch.browser = TRUE)

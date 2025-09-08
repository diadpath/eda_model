# this is the server part of tablepanelmont3 (Rapport)

 
  


        # observe click on the button, then scenario changes from current to the list of values
        # on the drive.
# TODO probably load using a button, and a path folder from scenario => adapt UI
#  observeEvent(input$files_mont2,{
#        if (!input$check_box_choix_ref) {         
#          updateSelectizeInput(session,
#              "selectize_choix_scenario_reference", 
#              choices = c("current","test1.csv","test2.csv"),
#              selected = "current")
#        }
#      })

  
  
report_path <- reactiveVal(NULL)
md_file <- reactiveVal(NULL)

# autorise la génération du rapport si les scenarios sont selectionnés
# 
observeEvent(input$selectize_choix_scenario, {
  if (! is.null(input$selectize_choix_scenario)){
    enable(input$bouton_gen_rapport)
  } else {
    disable(input$bouton_gen_rapport)
    disable(input$bouton_download_report)
    report_path(NULL)
    md_file(NULL)
  }
}, ignoreNULL = FALSE)

# test  params <- list("sous_bassin"="Test", "year" = 2022, species = "cochon")
observeEvent(input$bouton_gen_rapport, {


  
  # Render markdown to HTML
  temp_rmd <- tempfile(tmpdir = file.path(ddatawd, "mdtemp"), fileext = ".Rmd")

  # crée un environnement pour stocker les variables à passser au markdown principal
  render_env = new.env()
  render_env$list_scenario <- list_scenario() # Cette liste contient tous les scenarios et leurs résultats
  render_env$dam_data <- dam_data()
  render_env$dam_layer <- dam_layer()
  

  temp_path_html <- tmpdir()
  file_html <- file.path(temp_path_html, paste0("rapport_",input$selectize_bassin, Sys.Date(), ".html"))
  
  rmarkdown::render(input = file.path(shiny_path, "Rmarkdown", "montepomi_markdown_report.Rmd"), 
                    output_file = "file_html",
                    envir = render_env,
                    params= list(
                      year = params()$year,
                      species = params()$species,
                      sous_bassin = params()$sous_bassin,
                      dark_mode = input$dark_mode)
                    )
 
  report_path(list.files(temp_path_html, full.names = TRUE)) # set reactive value
  
  output$report_ui <- renderUI({
    includeHTML(temp_html)
  })
})

observeEvent(report_path(), {
  if (! is.null(report_path)){
    enable(input$bouton_download_report)
  } else {
    disable(input$bouton_download_report)
  }
}, ignoreNULL = FALSE)

output$download_report <- downloadHandler(
  filename = function() {
    basename(report_path)
  },
  content = function(file) {
    file.copy(report_path(), file, overwrite = TRUE)
  }
)

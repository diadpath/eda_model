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


# autorise la génération du rapport si les scenarios sont selectionnés
# 
observeEvent(input$selectize_choix_scenario_mont3, {
  if (! is.null(input$selectize_choix_scenario_mont3)){
    enable("bouton_gen_rapport_mont3")
  } else {
    disable("bouton_gen_rapport_mont3")
    report_path(NULL)
  }
}, ignoreNULL = FALSE)

# test  params <- list("sous_bassin"="Test", "year" = 2022, species = "cochon")
observeEvent(input$bouton_gen_rapport_mont3, {
  
  scenarios_selected <- input$selectize_choix_scenario_mont3
  req(length(scenarios_selected)>0)
  list_scenario_temp <- list_scenario() # the initial values are filled in server_mont1 otherwise each scenario tested adds a new one
  
  for (scen in scenarios_selected){
    file_path <- file.path(folder_save_root, input$input_folder_name, scen)
    if (file.exists(file_path)) {
      new_dams <- read.csv(file_path)
      selected_dam(new_dams)
      showNotification("Chargement réussi!", type = "message")
    } else {
      showNotification("Fichier sélectionné introuvable!", type = "error")
    }
    show_spinner()
    sel <- selected_dam()
    # test que tous les ouvrages du tableau appartiennent au sous-bassin
    if (!all(sel$id_original %in% predreact()$resinit$dam_rioss@datadam$id_original)) {
      fautifs <- sel$id_original[!sel$id_original %in% predreact()$resinit$dam_rioss@datadam$id_original]
      fautifs <- paste(fautifs, collapse = ", ")
      basins_id <- match(params()$sous_bassin, ui_mont_listbasins)
      basins_names <- paste(names(ui_mont_listbasins[basins_id]), collapse = " ,")
      showNotification(sprintf("Les ouvrages %s ne sont pas sur le bassin %s", fautifs, basins_names),
                       type = "error"
      )
    }
    
    predscenario <- m_calculate_scenario(
      dam_rios = dam_rios,
      predlist = predreact(),
      params = isolate(params()),
      status,
      tab_scenario = sel,
      name_scenario = gsub(".csv", "", scen)
    )
    
    #  A list with predallzero, predactu and predscenario
    #  Layer data is calculated with resinit so dam_layer will be created using resinit
    predreact(predscenario) # replace the reactive dataset with the current scenario
    
    layer_data <- m_create_layer_data(
      .result_per_dam = result_per_dam_sp[[par$species]],
      .dam_rios_shp = dam_rios_shp,
      .params = isolate(params()),
      pred = predscenario
    )
    
    val_mont <- m_calculate_values_for_box(
      predactu = predscenario$pred$predactu,
      predscenario = predscenario$pred$predscenario,
      dam_layer = layer_data()$dam_layer
    )
    if (val_mont$mean_gain_density_digits == 0) {
      showNotification("Il n'y a pas de différence avec le scenario actuel, avez vous changé des hauteurs ou des passes ?",
                       type = "warning"
      )
    }
    
    numero_scenario <- as.numeric(gsub("scenario_", "", names(list_scenario_temp)[length(names(list_scenario_temp))])) + 1 # just adds 1
    # creation d'une liste reactive list_scenario avec les resultats du scenariocurrent, ceux du pristine
    # on y rajoute par itération les noms des scénarios testés, la liste contient aussi la densité actuelle
    # et la densité contrairement à server_mont2 tous les scenarios vont s'ajouter pour créer le tableau final
    
    list_scenario_temp[[paste0("scenario_", numero_scenario)]] <-
      list(
        name = scen,
        pred = predscenario$pred$predscenario,
        density = val_mont$mean_density_scenario,
        pred_n = val_mont$Njuv_scenario,
        tabscenario = sel,
        layer_data = layer_data
      )
    # Put it back in the reactive variable.
    list_scenario(list_scenario_temp)
  }
  # Render markdown to HTML
  
  
  # crée un environnement pour stocker les variables à passser au markdown principal
  render_env = new.env()
  render_env$list_scenario <- list_scenario() # Cette liste contient tous les scenarios et leurs résultats
  render_env$dam_data <- layer_data()$dam_data
  render_env$dam_layer <- layer_data()$dam_layer
  render_env$dark_mode <- params()$dark_mode # passed to Rmd via params.
  render_env$rn <- rn
  render_env$resinit <- predreact()$resinit
  render_env$PRIMARY <- PRIMARY
  render_env$SECONDARY <- SECONDARY
  render_env$SUCCESS <- SUCCESS
  render_env$WARNING <- WARNING
  render_env$DANGER <- DANGER
  file_html <- file.path(ddatawd,"html", paste0("rapport_",
                                                names(ui_mont_listbasins[ui_mont_listbasins==input$selectize_bassin]),"_", Sys.Date(), ".html"))
  
  rmarkdown::render(input = file.path(shiny_path, "Rmarkdown", "montepomi_markdown_report.Rmd"), 
                    output_file = file_html,
                    envir = render_env,
                    params= list(
                      year = params()$year,
                      species = params()$species,
                      sous_bassin = params()$sous_bassin,
                      dark_mode = input$dark_mode))
  

  
  
  report_path(file_html) # set reactive value
  
  
  output$report_ui <- renderUI({
    div(class = "container", 
        HTML(markdown::markdownToHTML(file_html, fragment.only=TRUE)))
  })
  
  output$bouton_download_report_mont3 <- downloadHandler(  
    filename = function() {
      paste0("rapport_",
             names(ui_mont_listbasins[ui_mont_listbasins==input$selectize_bassin]),"_", Sys.Date(), ".html")
    },
    content = function(file) {
      file.copy(report_path(), file, overwrite = TRUE)
    }
  )
  hide_spinner()
},  ignoreInit = TRUE)





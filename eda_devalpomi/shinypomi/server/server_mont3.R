# this is the server part of tablepanelmont3 (Rapport)

# Add, remove, or list directory of static resources to Shiny's web
# this is served as a static ressouce and limit performance issues

addResourcePath("reports_mont3", file.path(ddatawd, "html"))


report_path <- reactiveVal(NULL)


# autorise la génération du rapport si les scenarios sont selectionnés
# 
observeEvent(input$selectize_choix_scenario_mont3, {
  if (! is.null(input$selectize_choix_scenario_mont3)) {
    enable("bouton_gen_rapport_mont3")
  } else {
    disable("bouton_gen_rapport_mont3")
    report_path(NULL)
  }
}, ignoreNULL = FALSE)

# remove the reference scenario from selectize_choix_scenario_mont3
# without touching available choices untill the selection
# ignoreNULL = FALSE also triggers when emptying the reference selection
observeEvent(eventExpr = input$selectize_choix_scenario_reference_mont3, 
             handlerExpr = {
  
  ref_selected <- input$selectize_choix_scenario_reference_mont3
  current_selection <- input$selectize_choix_scenario_mont3
  
  new_selection <- setdiff(current_selection, ref_selected)
  
  # on ne met à jour que si ça change réellement, pour éviter des cycles de réactivité inutiles
  if (!identical(current_selection, new_selection)) {
    updateSelectizeInput(
      session,
      "selectize_choix_scenario_mont3",
      selected = new_selection
    )
  }
}, ignoreNULL = FALSE)


observeEvent(eventExpr = input$selectize_choix_scenario_reference_mont3, 
             handlerExpr = {
  selected_reference <- input$selectize_choix_scenario_reference_mont3
  #  I need to rerun the calculation only for the reference as below
  # that is to build a list_scenario_reference() with only that reference
  # and replace the current situation with that new one
  req(input_basin_name() != "") # selection d'un sous bassin
  req(selected_reference != "current" & selected_reference != "") 
  browser()
  req(!is.null(selected_reference))
    file_path <- file.path(folder_save_root, input_basin_name(), paste0(selected_reference, ".csv"))
    if (file.exists(file_path)) {
      new_dams <- m_read_scenario_csv(file_path)
      selected_dam(new_dams)
      showNotification("Chargement réussi!", type = "message")
    } else {
      showNotification("Fichier sélectionné introuvable!", type = "error")
      return()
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
      name_scenario = selected_reference
    )
    
    #  A list with predallzero, predactu and predscenario
    #  Layer data is calculated with resinit so dam_layer will be created using resinit
    predreact(predscenario) # replace the reactive dataset with the current scenario
    
    # recalculating val_mont() which is only calculated if the tab selected is Situation actuelle
    # otherwise in server_mont2 and server_mont3 it's recalculated in place to avoid 
    # reactivity problems
    val_mont(m_calculate_values_for_box(pred = predreact()$pred,
                                        dam_layer = layer_data()$dam_layer))
    
    if (val_mont()$mean_gain_density_scenario_digits == 0) {
      showNotification("Il n'y a pas de différence avec le scenario actuel, avez vous changé des hauteurs ou des passes ?",
                       type = "warning"
      )
    }
    # replace current scenario with reference 
      list_scenario(list(scenario_0 = list(name = "current",
                                           pred = predreact()$pred$predscenario, 
                                           density = val_mont()$mean_density_actu, 
                                           pred_n = val_mont()$Njuv_actu),
                         #pristine is the first scenario tested in server_mont_1
                         scenario_1 = list(name = "pristine",
                                           pred = predreact()$pred$predallzero,
                                           density = val_mont()$mean_density_allzero, # this is prisine
                                           pred_n = val_mont()$Njuv_allzero  # this is prisine
                         )))
      showNotification(sprintf("Remplacement du scenario de reference (current) par le scenario %s",selected_reference ),
                       type = "message"
      )
      hide_spinner()
},
ignoreInit = TRUE,
ignoreNULL = TRUE)

# test  params <- list("sous_bassin"="Test", "year" = 2022, species = "cochon")
observeEvent(input$bouton_gen_rapport_mont3, {
  
  scenarios_selected <- input$selectize_choix_scenario_mont3
  req(length(scenarios_selected) > 0)
  list_scenario_temp <- list_scenario() 

  
  for (scen in scenarios_selected) {
    file_path <- file.path(folder_save_root, input_basin_name(), paste0(scen, ".csv"))
    if (file.exists(file_path)) {
      new_dams <- m_read_scenario_csv(file_path)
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
      name_scenario = scen
    )
    
    #  A list with predallzero, predactu and predscenario
    #  Layer data is calculated with resinit so dam_layer will be created using resinit
    predreact(predscenario) # replace the reactive dataset with the current scenario
    
    # recalculating val_mont() which is only calculated if the tab selected is Situation actuelle
    # otherwise in server_mont2 and server_mont3 it's recalculated in place to avoid 
    # reactivity problems
    val_mont(m_calculate_values_for_box(pred = predreact()$pred,
                                           dam_layer = layer_data()$dam_layer))
 
    if (val_mont()$mean_gain_density_scenario_digits == 0) {
      showNotification("Il n'y a pas de différence avec le scenario actuel, avez vous changé des hauteurs ou des passes ?",
                       type = "warning"
      )
    }
    if (is.null(list_scenario())) {
    list_scenario(list(scenario_0 = list(name = "current",
                                         pred = predreact()$pred$predactu, 
                                         density = val_mont()$mean_density_actu, 
                                         pred_n = val_mont()$Njuv_actu),
                       #pristine is the first scenario tested in server_mont_1
                       scenario_1 = list(name = "pristine",
                                         pred = predreact()$pred$predallzero,
                                         density = val_mont()$mean_density_allzero, # this is prisine
                                         pred_n = val_mont()$Njuv_allzero  # this is prisine
                       )
    ))
    }
    ll <- list_scenario()
    numero_scenario <- as.numeric(gsub("scenario_", "", names(ll)[length(names(ll))])) + 1 # just adds 1
    # creation d'une liste reactive list_scenario avec les resultats du scenariocurrent, ceux du pristine
    # on y rajoute par itération les noms des scénarios testés, la liste contient aussi la densité actuelle
    # et la densité contrairement à server_mont2 tous les scenarios vont s'ajouter pour créer le tableau final
    
   
    ll[[paste0("scenario_", numero_scenario)]] <-
      list(
        name = scen,
        pred = predscenario$pred$predscenario,
        density = val_mont()$mean_density_scenario,
        pred_n = val_mont()$Njuv_scenario,
        tabscenario = sel,
        layer_data = layer_data
      )
    # Put it back in the reactive variable.
    list_scenario(ll)
  }
  # Render markdown to HTML
  
  # replace the current with  
  
  
  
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
  file_html <- file.path(ddatawd, "html", paste0(
    "rapport_",
    names(ui_mont_listbasins[ui_mont_listbasins == input$selectize_bassin]), "_", Sys.Date(), ".html"
  ))
  
  rmarkdown::render(input = file.path(shiny_path, "Rmarkdown", "montepomi_markdown_report.Rmd"), 
                    output_file = file_html,
                    envir = render_env,
                    params = list(
                      year = params()$year,
                      species = params()$species,
                      sous_bassin = params()$sous_bassin,
                      dark_mode = input$dark_mode))
  
  
  report_path(file_html) # set reactive value
  hide_spinner()
},  ignoreInit = TRUE)

output$report_ui <- renderUI({
  req(report_path())
  tags$iframe(
    srcdoc = paste(readLines(report_path(), warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
    style = "width:100%; height:85vh; border:none;",
    sandbox = "allow-scripts allow-same-origin allow-popups"
  )
})

output$bouton_download_report_mont3 <- downloadHandler(  
  filename = function() {
    paste0("rapport_",
           names(ui_mont_listbasins[ui_mont_listbasins == input$selectize_bassin]),
           "_", Sys.Date(), ".html")
  },
  content = function(file) {
    file.copy(report_path(), file, overwrite = TRUE)
  }
)





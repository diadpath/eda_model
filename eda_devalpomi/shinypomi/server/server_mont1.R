# this is the server part of tablepanelmont1 (resultats)





# input_selectize_espece  ------------------------
# Setting up a listener for espece, this one applies to both montepomi and devalpomi
# it creates resinit, which contains dam_rios when tous is selected,
# or a subset of dam_rios when one or several sectors are selected

observeEvent(
  eventExpr = input$selectize_espece, 
  ignoreInit = FALSE, 
  ignoreNULL = TRUE, 
  handlerExpr = {
    par <- isolate(params())
    cat("run input$selectize_espece \n")
    validate(need(status$connectOK, "Pas de connexion"))
    # By default when switching to sat set repartition to pristine
    if (input$selectize_espece == "sat") {
      updateSelectInput(inputId = "selectize_migration", selected = "Constant (salmo)")
      updateSelectInput(inputId = "selectize_repartition", selected = CHOICES$repartition[2])
    }
    if (input$selectize_espece == "eel" & input$selectize_migration == "Constant (salmo)") {
      updateSelectInput(inputId = "selectize_migration", selected = "Vilaine")
    }
    # By default when switching to eel set repartition to current
    if (input$selectize_espece == "eel") {
      updateSelectInput(inputId = "selectize_repartition", selected = CHOICES$repartition[1]) # Current
      # there is no pristine repartition
    }
    if (input$nav == "devalpomi") {
      rvdam$op_id_pere <- vector()
      ldeval <- d_filter_select_input(input,ldeval_origin = shiny_deval_list)
      # restrict dataset d
      if (is.null(ldeval)) return()
      d <- ldeval$tablemortalitydam[d_filter_index(ldeval$tablemortalitydam, input), ] 
    } else if (input$nav == "montepomi") {
      if (is.null(input$selectize_bassin)) {
        # correspond a "tous" car Tous="", au chargement, et c'est en fait NULL
        # first load the dataset corresponding to the whole area.
    
        path <- file.path(ddatawd,
                          paste0("dataset_", par$species,"_", par$year,".Rdata"))
        if (!file.exists(path)) stop(paste("the dataset", path, "has not been created, creating it now need to run the test_shiny_server.Rmd with appropriate params"))
        load(path)
        # dataset est le jeu de données des valeurs par segment hydrographique.
        # Il contient les cumuls de hauteurs sélectionnés dans les modèles.
        # Il est généré par test_shiny_server_sp.qmd
        
        resinit$dataset <- dataset
        resinit$dam_rioss <- dam_rios
        # dam_rios est un object de classe BaseEdaRiosRiversegmentsDam avec l'ensemble
        # des attributs chargés, le chargement et les calculs sont fait dans dam_montepomi.Rmd
        # qui stocke deux objets dam_rios_p_sp : les cumuls pour ALA, SAT, et LPM
        # et dam_rios_p_ang les cumuls pour les anguilles dans eda_model/eda2.3/report/montepomi/data.
        # (note les calculs sont différnents car les franchissabilités des passes sont differentes
        # pour l'instant on applique la même franchissabilité à Saumon Alose et Lamproie, voir
        # si on crée un jeu de données par espèce dans dam_montepomi.Rmd
        # Cet objet (dam_rios) est copié dans ddatawd "C:/workspace/eda_model/eda_devalpomi/shinypomi/shinydata"
        # lorsqu'on lance le chunk copydata dans le test_shiny_server_sp.qmd 
        # chargement des predictions pour tous les barrages a zezo voir test_shiny_server
        # pred est une liste avec predactu and predzero
        path <- file.path(ddatawd,
                          paste0("pred_", par$species,"_", par$year,".Rdata"))
        if (!file.exists(path)) stop(paste("the dataset", path, "has not been created, creating it now
                                        need to run the test_shiny_server_<sp>.Rmd with appropriate params"))
        load(path)
   
        if (!"predallzero" %in% names(pred)) stop("Internal error, pred should
        be a list with two elements, predallzero the pristine production, and predactu, the actual production. This list is currently genenated in chunk prediction_loire_bretagne in test_shiny_server_<sp>.qmd")
        # Assigning reactiveVal
        predreact(list("resinit" = resinit, "pred" = pred, "basin" = par$sous_bassin))
      } else { # selection d'un bassin
        show_spinner()
        finished_subasin_load(FALSE)
        # running with current dams
        # resinit is reset to the whole basin
        resinit$dam_rioss <- dam_rios
        notify_info(sprintf("Calcul cumuls ouvrage pour : %s", par$sous_bassin))
        ll <- m_calculate_scenario_zero(dam_rios, 
                                        predreact(),
                                        par, 
                                        status,
                                        habitat_source = "1")
        # uses fn_dataset_model_basin_scenario to restrict to the subbasin
        predreact(ll)
        finished_subasin_load(TRUE)
        hide_spinner()
      } # end else 
      # layer_data corresponds to subbasin or whole basin
      if (is.null(result_per_dam_sp[[par$species]])) stop(sprintf("You need to run the assessement of individual dam effect for %s,
                                                                  run Rmarkdown/individual_dam_effect.qmd for this species", par$species))
      layer_data <- m_create_layer_data(.result_per_dam = result_per_dam_sp[[par$species]],
                                        .dam_rios_shp = dam_rios_shp,
                                        .params = par,
                                        predreact())
      dam_layer(layer_data$dam_layer)
      dam_data(layer_data$dam_data)
        
      
      output$carte_ouvrage_actu <- renderLeaflet({
        m <- m_mapview_dam(
          layer. = dam_layer(),
          dark_mode = input$dark_mode,
          dam_mode = "individual_dam_effect"
        )
        m@map
      })
      
      output$tableau_ouvrage_rank <- renderDT({
        validate(need(length(reactiveValuesToList(resinit)) > 0, message = "waiting for initialisation"))
        validate(need(nrow(dam_layer()) > 0, message = "waiting for initialisation"))
        # If the initiation has not been done, resinit is still just a list...
     
        fun_tableau_ouvrage_rank(layer_data$resinitwithpop_gain,
          selected_dam = NULL,
          params. = par
        )
      })
      
      vals <- m_calculate_values_for_box(predactu = predreact()$pred$predactu, 
                                         predscenario = predreact()$pred$predallzero,
                                         dam_layer = dam_layer())
      list_scenario(list(scenario_0 = list(name = "actuel",
                                           pred = predreact()$pred$predactu, 
                                           density = vals$mean_density, 
                                           pred_n = vals$Njuv_actu),
                         #pristine is the first scenario tested in server_mont_1
                         scenario_1 = list(name= "pristine",
                                           pred = predreact(),
                                           density = vals$mean_density_scenario, # this is prisine
                                           pred_n = vals$Njuv_scenario  # this is prisine
                         )))
      
      output$value_boxes_montepomi <- renderUI({
        box_density <- value_box(
          title = "GAIN DE DENSITE",
          value =  vals$mean_gain_density, 
          tags$p(sprintf("Densité actuelle %s  sans barrages %s", vals$mean_density_actu,vals$mean_density_scenario)),
          full_screen = FALSE,
          showcase = bsicons::bs_icon("water"),#               
          fill = TRUE
        ) %>% 
          tooltip(bsicons::bs_icon("info-circle", title = "Calcul de densité"),
                  sprintf("La densité correspond au nombre de juvéniles pour 100 m2,
                  la densité max est de %s", vals$max_density_scenario))       
        
        box_production <- value_box(
          title = "POURCENTAGE PRODUCTION JUVENILES",
          value=vals$pourcent_juv,
          tags$p(sprintf("Pour une production actuelle de %s", vals$Njuv_actu)),
          tags$p(sprintf("sans barrages de %s",vals$Njuv_scenario)),
          showcase = bsicons::bs_icon("file-earmark-bar-graph-fill"),
          fill = TRUE #,
          #theme = "bg-gradient-teal-blue"         
        ) %>% 
          tooltip(bsicons::bs_icon("info-circle", title = "Production de juvéniles"),
                  "Le pourcentage de gain de juvéniles correspond au delta entre la production sans barrages et la production actuelle
            divisé par la production actuelle.")             
        
        box_passe <- value_box(
          title="POURCENTAGE OUVRAGES AVEC PASSE",
          value =vals$pourcent_passe,        
          showcase = bsicons::bs_icon("bookshelf"),
          fill = TRUE #,
          #theme = "bg-gradient-teal-orange"  
        ) %>%     tooltip(bsicons::bs_icon("info-circle", title = "Passes"),
                          "Nb d'ouvrages :",    
                          vals$nb_dam,
                          "Nombre de passes : ",
                          vals$nb_pass
        )              
        
        layout_columns(class = "mb-0", box_production, box_density, box_passe) #       
      })
    }# end if montepomi
  })


# input_selectize_bassin  ------------------------
# Setting up a listener for selectize_basin
observeEvent(eventExpr = input$selectize_bassin,
                    ignoreInit = TRUE, 
                    ignoreNULL = FALSE, 
             handlerExpr = {
               par <- isolate(params())
               cat("run input$selectize_secteur \n")
               validate(need(status$connectOK, "Pas de connexion"))
               if (input$nav == "devalpomi") {
                 # this is only for montepomi variables, do nothing
                 return()
               }
               if (is.null(input$selectize_bassin)) {
                 # correspond a "tous" car Tous="", au chargement, et c'est en fait NULL
                 # first load the dataset corresponding to the whole area.
                 path <- file.path(ddatawd,
                                   paste0("dataset_", par$species,"_", par$year,".Rdata"))
                 if (!file.exists(path)) stop(paste("the dataset", path, "has not been created, creating it now
                                        need to run the test_shiny_server.Rmd with appropriate params"))
                 load(path)
                 resinit$dataset <- dataset
                 resinit$dam_rioss <- dam_rios
                 # chargement d'un jeu de données par défaut, correspondant à tous les bassins,
                 # et contenant des predictions pour tous les barrages a zero et dans la situation actuelle
                 #  voir test_shiny_server
                 # the files contains predactu and predzero
                 path <- file.path(ddatawd, paste0("pred_", par$species,"_", par$year,".Rdata"))
                 
                 if (!file.exists(path)) stop(paste("the dataset", path, "has not been created, creating it now
                                        need to run the test_shiny_server.Rmd with appropriate params"))
                 load(path)
                 # Assigning reactiveVal
                 predreact(list("resinit" = resinit, "pred" = pred, "basin" = par$sous_bassin))
               } else { # selection d'un bassin
                 finished_subasin_load(FALSE)
                 show_spinner()
                 # running with current dams
                 notify_info(sprintf("Calcul cumuls ouvrage pour : %s", params()$sous_bassin))
                 ll <- m_calculate_scenario_zero(dam_rios, 
                                                predreact(),  
                                                par,
                                                status)
                 predreact(ll)
                 finished_subasin_load(TRUE)
                 hide_spinner()
               } # end else 
               
               layer_data <- m_create_layer_data(.result_per_dam = result_per_dam_sp[[par$species]], 
                                                 .dam_rios_shp = dam_rios_shp, 
                                                 .params = par,
                                                 predreact())
               dam_layer(layer_data$dam_layer)
               dam_data(layer_data$dam_data)
               
               output$carte_ouvrage_actu <- renderLeaflet({
                 cat("debug : re-running leaflet\n")
                 m <- m_mapview_dam(
                   layer. = dam_layer(),
                   dark_mode = input$dark_mode,
                   dam_mode = "individual_dam_effect")
                 m@map
               }
               )
               
               output$tableau_ouvrage_rank <- renderDT({
                 # If the initiation has not been done, resinit is still just a list...
                 fun_tableau_ouvrage_rank(layer_data$resinitwithpop_gain,
                   selected_dam = NULL,
                   params. = params()
                 )
               })
               

               vals <- m_calculate_values_for_box(predactu = predreact()$pred$predactu, 
                                                  predscenario = predreact()$pred$predallzero,
                                                  dam_layer = dam_layer())
               list_scenario(list(
                 scenario_0 = list(
                   name = "actuel",
                   pred = predreact()$pred$predactu,
                   density = vals$mean_density_actu,
                   pred_n = vals$Njuv_actu
                 ),
                 # pristine is the first scenario tested in server_mont_1
                 scenario_1 = list(
                   name = "pristine",
                   pred = predreact()$pred$predallzero,
                   density = vals$mean_density_scenario, # this is prisine
                   pred_n = vals$Njuv_scenario # this is prisine
                 )
               ))
               
               output$value_boxes_montepomi <- renderUI({
                 box_density <- value_box(
                   title = "GAIN DE DENSITE",
                   value =  vals$mean_gain_density, 
                   tags$p(sprintf("Densité actuelle %s  sans barrages %s", vals$mean_density_actu,vals$mean_density_scenario)),
                   full_screen = FALSE,
                   showcase = bsicons::bs_icon("water"),#               
                   fill = TRUE
                 ) %>% 
                   tooltip(bsicons::bs_icon("info-circle", title = "Calcul de densité"),
                           sprintf("La densité correspond au nombre de juvéniles pour 100 m2,
                  la densité max est de %s", vals$max_density_scenario))       
                 
                 box_production <- value_box(
                   title = "POURCENTAGE PRODUCTION JUVENILES",
                   value=vals$pourcent_juv,
                   tags$p(sprintf("Pour une production actuelle de %s", vals$Njuv_actu)),
                   tags$p(sprintf("sans barrages de %s",vals$Njuv_scenario)),
                   showcase = bsicons::bs_icon("file-earmark-bar-graph-fill"),
                   fill = TRUE #,
                   #theme = "bg-gradient-teal-blue"         
                 ) %>% 
                   tooltip(bsicons::bs_icon("info-circle", title = "Production de juvéniles"),
                           "Le pourcentage de gain de juvéniles correspond au delta entre la production sans barrages et la production actuelle
            divisé par la production actuelle.")             
                 
                 box_passe <- value_box(
                   title ="POURCENTAGE OUVRAGES AVEC PASSE",
                   value = vals$pourcent_passe,        
                   showcase = bsicons::bs_icon("bookshelf"),
                   fill = TRUE #,
                   #theme = "bg-gradient-teal-orange"  
                 ) %>%     tooltip(bsicons::bs_icon("info-circle", title = "Passes"),
                                   "Nb d'ouvrages :",    
                                   vals$nb_dam,
                                   "Nombre de passes : ",
                                   vals$nb_pass
                 )              
                 
                 layout_columns(class = "mb-0", box_production, box_density, box_passe) #       
               })
               
             })


  
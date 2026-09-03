# this is the server part of tablepanelmont1 (resultats)



output$carte_ouvrage_actu <- renderLeaflet({
  req(!is.null(dam_layer()))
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



output$value_boxes_montepomi <- renderUI({
  req(!is.null(vals()))
  vals <- vals()
  box_density <- value_box(
    title = "GAIN DE DENSITE",
    value =  
      , 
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
    value = vals$pourcent_juv,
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
    title = "POURCENTAGE OUVRAGES AVEC PASSE",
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




# input_selectize_bassin  ------------------------
# Setting up a listener for selectize_basin
# list_scenario(list(scenario_0 = list(name = "actuel",
#                                      pred = predreact()$pred$predactu, 
#                                      density = vals$mean_density, 
#                                      pred_n = vals$Njuv_actu),
#                    #pristine is the first scenario tested in server_mont_1
#                    scenario_1 = list(name= "pristine",
#                                      pred = predreact(),
#                                      density = vals$mean_density_scenario, # this is prisine
#                                      pred_n = vals$Njuv_scenario  # this is prisine
#                    ))) 


# this is the server part of tablepanelmont1 (resultats)



output$carte_ouvrage_actu <- renderLeaflet({
  validate(need(!is.null(layer_data), message = "waiting for initialisation"))
  m <- m_mapview_dam(
    layer. = layer_data()$dam_layer,
    dark_mode = input$dark_mode,
    dam_mode = "individual_dam_effect"
  )
  m@map
})

output$tableau_ouvrage_rank <- renderDT({
  validate(need(nrow(layer_data()$dam_layer) > 0, message = "waiting for initialisation"))
  fun_tableau_ouvrage_rank(layer_data()$resinitwithpop_gain,
                           selected_dam = NULL,
                           params. = params()
  )
})



output$value_boxes_montepomi <- renderUI({
  req(!is.null(val_mont()))
  box_density <- value_box(
    title = "GAIN DE DENSITE",
    value =  val_mont()$mean_gain_density_allzero_rounded,
    tags$p(sprintf("Densité actuelle %s  sans barrages %s", 
                   val_mont()$mean_density_actu,
                   val_mont()$mean_density_allzero)),
    full_screen = FALSE,
    showcase = bsicons::bs_icon("water"),#               
    fill = TRUE
  ) %>% 
    tooltip(bsicons::bs_icon("info-circle", title = "Calcul de densité"),
            sprintf("La densité correspond au nombre de juvéniles pour 100 m2,
                  la densité max est de %s, le gain est de %s", 
                    val_mont()$max_density_allzero,
                    val_mont()$mean_gain_density_allzero_digits
                    ))       
  
  box_production <- value_box(
    title = "POURCENTAGE PRODUCTION JUVENILES",
    value = val_mont()$pourcent_juv,
    tags$p(sprintf("Pour une production actuelle de %s", val_mont()$Njuv_actu)),
    tags$p(sprintf("sans barrages de %s",val_mont()$Njuv_allzero)),
    showcase = bsicons::bs_icon("file-earmark-bar-graph-fill"),
    fill = TRUE #,
    #theme = "bg-gradient-teal-blue"         
  ) %>% 
    tooltip(bsicons::bs_icon("info-circle", title = "Production de juvéniles"),
            "Le pourcentage de gain de juvéniles correspond au delta entre la production sans barrages et la production actuelle
            divisé par la production actuelle.")             
  
  box_passe <- value_box(
    title = "POURCENTAGE OUVRAGES AVEC PASSE",
    value = val_mont()$pourcent_passe,        
    showcase = bsicons::bs_icon("bookshelf"),
    fill = TRUE #,
    #theme = "bg-gradient-teal-orange"  
  ) %>%     tooltip(bsicons::bs_icon("info-circle", title = "Passes"),
                    "Nb d'ouvrages :",    
                    val_mont()$nb_dam,
                    "Nombre de passes : ",
                    val_mont()$nb_pass
  )              
  
  layout_columns(class = "mb-0", box_production, box_density, box_passe) #       
})



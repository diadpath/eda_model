# this is the server part of tablepanelmont1 (resultats)



# summary boxes at the top of the page with renderUI (to dynamically create the output)
output$value_boxes_montepomi <- renderUI({

      box_surface <- value_box(
              title = "POURCENTAGE SURFACE ACCESSIBLE",
              value =  vals$pourcent_surface, 
              full_screen = FALSE,
              showcase = bsicons::bs_icon("water"),#               
              fill = TRUE
          ) %>% 
          tooltip(bsicons::bs_icon("info-circle", title = "Surface accessible"),
              "Sans ouvrages :",
              vals$surface_pristine,
              "Actuelle :",
              vals$surface_actuelle)       
      
      box_production <- value_box(
              title = "POURCENTAGE PRODUCTION JUVENILES",
              value=vals$pourcent_juv,
              tags$p("toto"),
              showcase = bsicons::bs_icon("file-earmark-bar-graph-fill"),
              fill = TRUE #,
          #theme = "bg-gradient-teal-blue"         
          ) %>% 
          tooltip(bsicons::bs_icon("info-circle", title = "Production de juvéniles"),
              "Actuelle :",    
              vals$Njuv_actuel,
              "Pristine: ",
              vals$Njuv_pristine)             
      
      box_passe <- value_box(
          title="POURCENTAGE OUVRAGES AVEC PASSE",
          value =vals$pourcent_passe,        
          showcase = bsicons::bs_icon("bookshelf"),
          fill = TRUE #,
      #theme = "bg-gradient-teal-orange"  
      )             
      
      layout_columns(class = "mb-0", box_surface, box_production, box_passe) #       
    })   

# Carte de l'effet des ouvrages


output$carte_ouvrage_actu <- renderLeaflet({

  m <- m_mapview_dam(
  layer. = dam_layer,
  dark_mode = input$dark_mode,
  radius = TRUE)
  m@map
  }
  )


# Tableau des ouvrages

output$tableau_ouvrage_rank <- renderDT({

}
)

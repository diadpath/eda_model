# This file contains the server logic for both mont1 and deval1

# # Mapping from input id name to updating input function
input_discrete_vars <- list(
  selectize_espece = updateSelectInput,
  selectize_secteur = updateSelectInput,
  selectize_migration = updateSelectInput,
  selectize_repartition = updateSelectInput,
  selectize_ouvrages_potentiels = updateSelectInput
)

# Set up a listener for each discrete that will filter the values to the right list
# and update the sliders with update_histoslider
lapply(names(input_discrete_vars), function(var) {
  # We don't want updates to other variables to then
  # cause an update to this variable
  do_update <- reactiveVal(TRUE)
  # e.g observeEvent(selectize_espece, ...)
  observeEvent(input[[var]], ignoreInit = TRUE, ignoreNULL = FALSE, {
    par <- params()
    # TODO #85
    if (var == "selectize_migration" & input$selectize_espece == "sat" & input$selectize_migration != "Constant (salmo)") {
      #updateSelectInput(session=session, inputId="selectize_migration", selected ="Constant (salmo)")
      return()
    }
    if (var == "selectize_migration" & input$selectize_espece == "eel" & input$selectize_migration == "Constant (salmo)") {
      # updateSelectInput(session = session, inputId="selectize_migration", selected ="Vilaine")
      return()
    }
    if (!do_update()) return()
    do_update(FALSE) # while this is running the state of do_update is FALSE
    on.exit(do_update(TRUE), add = TRUE) 
    
    if (input$nav == "devalpomi") {
      
    rvdam$op_id_pere <- vector()
    ldeval <- d_filter_select_input(input,ldeval_origin = shiny_deval_list)
    # restrict dataset d
    if (is.null(ldeval)) return()
    d <- ldeval$tablemortalitydam[d_filter_index(ldeval$tablemortalitydam, input), ] 
    } else { #input$nav == "montepomi"
  
      if (is.null(result_per_dam_sp[[par$species]])) stop(sprintf("You need to run the assessement of individual dam effect for %s,
                                                                  run Rmarkdown/individual_dam_effect.qmd for this species", par$species))
      layer_data <- m_create_layer_data(.result_per_dam = result_per_dam_sp[[par$species]],
                                        .dam_rios_shp = dam_rios_shp,
                                        .params = par,
                                        predreact())
      dam_layer(layer_data$dam_layer)
      dam_data(layer_data$dam_data)
      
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
      
    }
  })
})
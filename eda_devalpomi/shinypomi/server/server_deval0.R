# Settings for devalpomi ------------------------------

## reactive values for dam rvdam
rvdam <-reactiveValues()
rvdam$op_id_pere <- vector()



# le updateselectinput pour espece est gere dans server_mont0

# Liste des select input pour lesquels on veut refaire les calculs

input_discrete_vars_D <- list(
  selectize_migration = updateSelectInput,
  selectize_repartition = updateSelectInput,
  selectize_ouvrages_potentiels = updateSelectInput
)

# Set up a listener for each discrete that will filter the values to the right list
# and update the sliders with update_histoslider

lapply(names(input_discrete_vars_D), function(var) {
  # We don't want updates to other variables to then
  # cause an update to this variable
  do_update <- reactiveVal(TRUE)
  # e.g observeEvent(selectize_espece, ...)
  observeEvent(input[[var]], ignoreInit = TRUE, ignoreNULL = FALSE, {
    if (input$nav == "montepomi") {
      return() 
      # this is only for devalpomi variables, do nothing
    } 
    if (var == "selectize_migration" & input$selectize_espece == "sat" & input$selectize_migration != "Constant (salmo)") {
           # pas de calcul possible
      return()
    }
    if (var == "selectize_migration" & input$selectize_espece == "eel" & input$selectize_migration == "Constant (salmo)") {
          # pas de calcul possible
      return()
    }
    # Je pense que la partie ci dessous ne s'applique qu'au histosilder... 
    # TODO test change here.
    if (!do_update()) return()
    do_update(FALSE)
    on.exit(do_update(TRUE), add = TRUE) 
    # Calculations
    rvdam$op_id_pere <- vector()
    ldeval <- d_filter_select_input(input,ldeval_origin = shiny_deval_list)
    # restrict dataset d
    if (is.null(ldeval))return()
    d <- ldeval$tablemortalitydam[d_filter_index(ldeval$tablemortalitydam, input), ] 
    
  })
})

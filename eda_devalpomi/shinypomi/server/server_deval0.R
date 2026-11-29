# reactive values for the devalpomi part ----------------

# species offered in the sidebar (shared with montepomi) but without devalpomi data (ala, lpm)
msg_no_deval_data <- sprintf(
  "Pas de données Devalpomi pour cette espèce, choisir : %s",
  paste(names(CHOICES$espece)[CHOICES$espece %in% names(DEVAL_CHOICES)], collapse = " ou ")
)

# list_deval : a list according to selection criteria
list_deval <- reactive({
  validate(need(input$nav == "devalpomi", message = "Wait for devalpomi"))
  validate(need(!is.null(input$selectize_espece), message = "wait selectize null"))
  validate(need(input$selectize_espece %in% names(DEVAL_CHOICES), message = msg_no_deval_data))
  if (input$selectize_espece == "sat" ) {
    validate(need(input$selectize_espece == "sat" & input$selectize_migration == "Constant (salmo)", 
                  message = "You can just have constant (salmo) migration pattern for sat"))
  }
  if (input$selectize_espece == "eel") {
    validate(need(
      input$selectize_espece == "eel" & (input$selectize_migration == "Vilaine" |
                                           input$selectize_migration == "Elorn" |
                                           input$selectize_migration == "Touques" |
                                           input$selectize_migration == "Loire"),
      message = "You cannot have constant salmo for eel"
    ))
  }
  
  ldeval <- d_filter_select_input(input,ldeval_origin = shiny_deval_list)
  # restrict dataset according to histosilders
  # TODO
  #ldeval$tablemortalitydam <- ldeval$tablemortalitydam[d_filter_index(ldeval$tablemortalitydam, names(input_numeric_vars)), ]
  validate(need(!is.null(ldeval), message = "combinaison impossible"))
  ldeval
  
})  

# reactive value for layer
list_deval_layer <- reactive({
  validate(need(input$nav == "devalpomi", message = "Wait for devalpomi"))
  validate(need(!is.null(input$selectize_espece), message = "wait selectize null"))
  validate(need(input$selectize_espece %in% names(DEVAL_CHOICES), message = msg_no_deval_data))
  if (input$selectize_espece == "sat" ) {
    validate(need(input$selectize_espece == "sat" & input$selectize_migration == "Constant (salmo)", 
                  message = "You can just have constant (salmo) migration pattern for sat"))
  }
  if (input$selectize_espece == "eel") {
    validate(need(
      input$selectize_espece == "eel" & (input$selectize_migration == "Vilaine" |
                                           input$selectize_migration == "Elorn" |
                                           input$selectize_migration == "Touques" |
                                           input$selectize_migration == "Loire"),
      message = "You cannot have constant salmo for eel"
    ))
  }
  ldevallayer <- d_get_mortdam_layer(
    ldeval_origin = shiny_deval_list,
    espece. = input$selectize_espece,
    basin. = "Loire-Bretagne",
    repartition. = input$selectize_repartition,
    migration. = input$selectize_migration,
    model_missing. = input$selectize_ouvrages_potentiels,
    idsegment = deval_basin()$idsegment)
  ldevallayer$mortouvrage_layer <- ldevallayer$mortouvrage_layer[d_filter_index(ldevallayer$mortouvrage_layer, input), ]
  ldevallayer
})

# basin selected in the sidebar (#96): name and segments (NULL for the whole
# Loire-Bretagne area), shared by the value boxes, the map and the dam table
deval_basin <- reactive({
  list(
    label = d_basin_label(input$selectize_bassin, CHOICES$bassin),
    idsegment = d_basin_segments(
      codes = input$selectize_bassin,
      data = DEVAL_SEGMENTS,
      grands_ensembles = GRANDS_ENSEMBLES,
      basin_segments = ui_mont_basin_segments
    )
  )
})

#reactive values for summary devalpomi
val_deval <- reactive({
  validate(need(input$nav == "devalpomi", message = "Wait for devalpomi"))
  summarize_devalpomi(list_deval(), species = input$selectize_espece,
                      idsegment = deval_basin()$idsegment)
})

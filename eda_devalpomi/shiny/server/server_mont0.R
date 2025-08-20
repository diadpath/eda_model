# this file holds the main logic of the server


params <- reactive({
  list(server="distant",
       species=input$selectize_espece,
       year=2022,
       var=c("cs_height_10_pco30","cs_height_14_p"),
       dam_rios = "dam_rios_p_sp")
})


input_discrete_vars <- list(
  selectize_espece = updateSelectInput,
  selectize_secteur = updateSelectInput,
  selectize_migration = updateSelectInput,
  selectize_repartition = updateSelectInput,
  selectize_ouvrages_potentiels = updateSelectInput
)
# create layer



list_mont_layer <- reactive({
  validate(need(!is.null(input$selectize_espece), message= "wait selectize null"))
  lml <- get_mortouvrage_layer(
    ldeval_origin = shiny_deval_list,
    espece. = input$selectize_espece,
    basin. = "Loire-Bretagne",
    repartition. = input$selectize_repartition,
    migration. = input$selectize_migration,
    model_missing.=input$selectize_ouvrages_potentiels)
  ldevallayer$mortouvrage_layer <- ldevallayer$mortouvrage_layer[filter_index(ldevallayer$mortouvrage_layer, input), ]
  ldevallayer
}) 
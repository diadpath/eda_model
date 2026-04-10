d_filter_select_input <- function(input, ldeval_origin){
  
  espece. <- input$selectize_espece
  # TODO 2025 change to account for basin, not selecting a list, but
  # filtering after.
  basin. <- "Loire-Bretagne"
  repartition.=input$selectize_repartition
  migration.=input$selectize_migration
  model_missing.=input$selectize_ouvrages_potentiels   
  ldeval <- ldeval_origin[[espece.]][[basin.]][[repartition.]][[migration.]][[model_missing.]]
  if (!is.null(ldeval)){
    # distance_sea, prod_amont, mort_ouvrage
    # when building data (build_data_for_shiny) prod_mod_actu is replaced with prod_mod_pristine in pristine(sat) and nsilverwd with eel and 
    # nsilver_pmax_tr in transport scenarios so I always use nsilver and prod_mod_actu for production
    tablehppdbeel <- ldeval_origin[[espece.]][[basin.]]$tablehppdbeel
    ldeval$tablemortalitydam <- ldeval$tablemortalitydam %>%
      inner_join(tablehppdbeel %>% select(op_id, idsegment), by= c("op_id_pere"="op_id"))  %>% # to get idsegment...
      distinct(op_id_pere, .keep_all  = TRUE) %>% # this one removes duplicated values when joining
      inner_join(ldeval$data %>% select(idsegment, prod_mod_actu, nsilver, distanceseam), by = "idsegment")
  }
  # applique le filtre des données numériques
  return(ldeval)
}
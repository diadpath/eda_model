

filter_select_input <- function(input, ldeval_origin){

  espece. <- input$selectize_espece
  basin. <- input$selectize_secteur
  repartition.=input$selectize_repartition
  migration.=input$selectize_migration
  model_missing.=input$selectize_ouvrages_potentiels   
  ldeval <- shiny_deval_list[[espece.]][[basin.]][[repartition.]][[migration.]][[model_missing.]]
  # distance_sea, prod_amont, mort_ouvrage
  # when building data (build_data_for_shiny) prod_mod_actu is replaced with prod_mod_pristine in pristine(sat) and nsilverwd with eel and 
  # nsilver_pmax_tr in transport scenarios so I always use nsilver and prod_mod_actu for production
  table_hpp <- shiny_deval_list$tablehppdbeel
  ldeval$tablemortalitydam <- ldeval$tablemortalitydam %>%
      inner_join(table_hpp %>% select(op_id, idsegment), by= c("op_id_pere"="op_id"))  %>% # to get idsegment...
      distinct(op_id_pere, .keep_all  = TRUE) %>% # this one removes duplicated values when joining
      inner_join(ldeval$data %>% select(idsegment, prod_mod_actu, nsilver, distanceseam), by = "idsegment")
  # applique le filtre des données numériques
  return(ldeval)
}



filter_index <- function(d, input) {
  idx <- rep(TRUE, nrow(d))
  for (var in names(d)) {
    idx <- idx & filter_col(d, var, input)
  }
  idx & !is.na(idx)
}

filter_col <- function(d, var, input) {
  vals <- d[[var]]
  inputvarname <- str_c("selectize_", var)
  input_val <- input[[inputvarname]]
  if (is.null(input_val) || identical(input_val, "")) {
    return(TRUE)
  }
  # If character, return the variable corresponding to the input
  # so far we are extracting from lists we don't want that
#    if (is.character(vals) || is.factor(vals) || is.logical(vals)) {
#      return(d[[var]] %in% input_val)
#    }
  
  # N.B. between() will remove NAs, which we probably don't
  # want to remove until the slider is considered 'active'
  # here active tests that the slider has been moved
  rng <- range(vals, na.rm = TRUE)
  active <- isTRUE(rng[1] <= input_val[1] || input_val[2] <= rng[2])
  
  if (!active) {
    return(TRUE)
  }
  
  dplyr::between(vals, input_val[1], input_val[2])
}

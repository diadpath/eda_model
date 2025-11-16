# op_id.="978fe84f-a337-490e-b674-ad283f9522e8"
getdam <-function(ldeval, op_id.){
  tablehppdam <- 	 ldeval$tablemortalitydam %>% 
      filter(op_id_pere==op_id.) 
  return(tablehppdam)		
}

getdamorigin <-function(input, ldeval_origin, op_id.){
  tablehppdamorigin <- 	 ldeval_origin[[input$selectize_espece]][["Loire-Bretagne"]]$tablehppdbeel %>% filter(op_id==op_id.) %>%
      filter(is.na(op_op_id)) 
  return(tablehppdamorigin)		
}

#' ldeval_origin = shiny_deval_list; espece. = "eel"; basin.="Bretagne"; repartition.="Current";	migration.="Vilaine";	model_missing.="FALSE"
#' # NOTE THIS FUNCTION REQUIRES TO LOAD PACKAGE sf
get_mortouvrage_layer <- function(
    ldeval_origin,
    espece.="eel",
    basin.="Loire-Bretagne",
    repartition.="Current",
    migration.="Vilaine",
    model_missing.="FALSE"){
  #browser()
  # get maps and merge with data -----------------
  bv_layer <- ldeval_origin[[espece.]][[basin.]]$bv_layer	
  tablemortalityturbine <- ldeval_origin[[espece.]][[basin.]][[repartition.]][[migration.]][[model_missing.]][["tablemortalityturbine"]]
  tablemortalitydam <- ldeval_origin[[espece.]][[basin.]][[repartition.]][[migration.]][[model_missing.]][["tablemortalitydam"]]
  data <- ldeval_origin[[espece.]][[basin.]][[repartition.]][[migration.]][[model_missing.]][["data"]]
  tablehppdbeel <- ldeval_origin[[espece.]][[basin.]][["tablehppdbeel"]] 

  
  
  if (nrow(bv_layer)!=nrow(data)) warning(sprintf("difference in rows nrow(bv_layer)=%s, nrow(data)=%s",nrow(bv_layer),nrow(data)))
  
  bv_layer <- inner_join(bv_layer, data, by= "idsegment") %>% select(idsegment,geom, nb_mort,mort_rate,nsilver)
  
  bv_layer$mort_rate_all <- bv_layer$mort_rate
  # by putting zero to NA we reduce average mortality
  bv_layer$mort_rate_all[is.na(bv_layer$mort_rate_all )] <- 0
  bv_layer$taux_mortalite <- 100*bv_layer$mort_rate
  
  nb_bassin <- round(sum(bv_layer$nsilver,na.rm=TRUE))
  nb_aval_bassin <- sum(bv_layer$nsilver[is.na(bv_layer$nb_mort)],na.rm=TRUE)
  
  
  hpp_layer <-  ldeval_origin[["hpp_layer"]] %>% distinct() # juste op_id et the_geom
  # bug il y a des valeurs dupliquées dans HPP layer parce que pour certains ouvrages on a plusieurs dates
  
  mortouvrage_layer <- 
      inner_join(hpp_layer,tablehppdbeel, by = "op_id") %>% 
      filter(is.na(op_op_id)) %>% 
      select("op_id", "op_placename", "id_original",  "ob_id",   "po_obstruction_height", 
          "po_downs_pb", "po_downs_water_depth", "date_last_update", "author_last_update", 
          "comment_update", "mitigation_measure_no_id", 
          "hpp_id", "hpp_name", "hpp_main_grid_or_production", "hpp_presence_bypass", 
          "hpp_total_flow_bypass", "hpp_orient_flow_no_id", "hpp_presence_of_bar_rack", 
          "hpp_bar_rack_space", "hpp_surface_bar_rack", 
          "hpp_inclination_bar_rack", "hpp_presence_bypass_trashrack", "hpp_nb_trashrack_bypass",
          "hpp_turb_max_flow", "hpp_reserved_flow", "hpp_flow_trashrack_bypass", "hpp_max_power",
          "hpp_orientation_bar_rack", "hpp_id_original", "hpp_source", "googlemapscoods", 
          "idsegment", "cnfemale300450", "cnfemale450600", "cnfemale600750", "cnfemale750", 
          "cnmale150300", "cnmale300450", "cnmale450600", "cnsilver150300", "cnsilver300450", 
          "cnsilver450600", "cnsilver600750", "cnsilver750", "cnsilver", 
          "code_hydro_station", "station_idsegment", "station_q50", "station_source_flow", "station_surfacebvm2", 
          "idsegment_q50", "idsegment_source_flow", "idsegment_surfacebvm2") %>%
      inner_join(tablemortalitydam,by=c("op_id"="op_id_pere")) 
  # On a des duplicats car la fonction segment_mortality
  # ne renvoit que des op_id_pere (calcul des mortalités sur un ensemble d'ouvrage en parallèle)
  # du coup le join ci dessus va renvoyer plusieurs lignes répétées.
  
  
  
  # order
  mortouvrage_layer <- mortouvrage_layer[rev(order(mortouvrage_layer$net_nb_killed,mortouvrage_layer$potential_nb_killed,na.last = FALSE)),]
  mortouvrage_layer$num <- NA
  if (sum(mortouvrage_layer$potential_nb_killed>0, na.rm=TRUE)  >10 ){ 
    mortouvrage_layer$num[1:10] <- 1:10
    mortouvrage_layer$num[mortouvrage_layer$potential_nb_killed==0 & !is.na(mortouvrage_layer$potential_nb_killed)] <- NA
  } else       					# in that case the number to write is less than 10
  {
    mortouvrage_layer$num <- 1:length(mortouvrage_layer$num)
    # set NA to non positive numbers
    mortouvrage_layer$num[mortouvrage_layer$potential_nb_killed==0 & !is.na(mortouvrage_layer$potential_nb_killed)] <- NA
  }
  Encoding(	mortouvrage_layer$op_placename) <- "UTF-8"
  mortouvrage_layer<- mortouvrage_layer %>% mutate(op_placename=stri_trans_general(op_placename, "Latin-ASCII"))
  #				mortouvrage_layer$num2 <- 1:nrow(mortouvrage_layer)
  #				mortouvrage_layer$num2[!is.na(mortouvrage_layer$potential_nb_killed)&mortouvrage_layer$potential_nb_killed==0] <- NA
  return(list(bv_layer=bv_layer, mortouvrage_layer=mortouvrage_layer))
}


filter_select_input <- function(input, ldeval_origin){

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

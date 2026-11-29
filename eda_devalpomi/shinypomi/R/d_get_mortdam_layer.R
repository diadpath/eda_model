#' return maps of mortality rates during the downstream migration according to choices espece, basin ....
#' @param ldeval_origin shiny_deval_list
#' @param espece. One of  "eel" "salmon", default "eel"
#' @param basin. "Loire-Bretagne" (only one choice to reduce size of the app)
#' @param repartition. default "Current";	
#' @param migration. default "Vilaine"
#' @param model_missing. default "FALSE" do we want to model missing values
#' @param idsegment NULL for the whole area, otherwise the segments of the basin
#' selected in the sidebar (d_basin_segments(), #96), the river segments and the
#' dams are restricted to these segments before the dams are ranked
#' @return a list with two elements, `mortouvrage_layer` a table ordered according
#' to the number of deadfish net_nb_killed and if equal potential_nb_killed with detailed values
#' for the dam and size structure of eel coming from upstream and `bv_layer`
#' a table with columns nb_mort, mort_rate, nsilver. The layer values allow to plot map.
#' @note THIS FUNCTION REQUIRES TO LOAD PACKAGE sf
#'  
#' @examples 
#' d_get_mortdam_layer <- function(
#'    ldeval_origin=shiny_deval_list,
#'    espece.="eel",
#'    basin.="Loire-Bretagne",
#'    repartition.="Current",
#'    migration.="Vilaine",
#'    model_missing.="FALSE") 
#' #ldeval_origin=shiny_deval_list; espece. = "eel";basin.="Bretagne"; repartition.="Current";	migration.="Vilaine";	model_missing.="FALSE"
d_get_mortdam_layer <- function(
    ldeval_origin,
    espece.="eel",
    basin.="Loire-Bretagne",
    repartition.="Current",
    migration.="Vilaine",
    model_missing.="FALSE",
    idsegment = NULL){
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
  
  #nb_bassin <- round(sum(bv_layer$nsilver,na.rm=TRUE))
  #nb_aval_bassin <- sum(bv_layer$nsilver[is.na(bv_layer$nb_mort)],na.rm=TRUE)
  
  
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

  # restriction to the selected basin (#96): river segments and dams located in the basin
  if (!is.null(idsegment)) {
    bv_layer <- bv_layer[bv_layer$idsegment %in% idsegment, ]
    mortouvrage_layer <- mortouvrage_layer[mortouvrage_layer$idsegment %in% idsegment, ]
  }

  # order
  mortouvrage_layer <- mortouvrage_layer[rev(order(mortouvrage_layer$net_nb_killed,mortouvrage_layer$potential_nb_killed,na.last = FALSE)),]
  mortouvrage_layer$num <- NA
  if (sum(mortouvrage_layer$potential_nb_killed>0, na.rm=TRUE)  >10 ){ 
    mortouvrage_layer$num[1:10] <- 1:10
    mortouvrage_layer$num[mortouvrage_layer$potential_nb_killed==0 & !is.na(mortouvrage_layer$potential_nb_killed)] <- NA
  } else       					# in that case the number to write is less than 10
  {
    # seq_len and not 1:length, a basin can have no hydropower dam (#96)
    mortouvrage_layer$num <- seq_len(nrow(mortouvrage_layer))
    # set NA to non positive numbers
    mortouvrage_layer$num[mortouvrage_layer$potential_nb_killed==0 & !is.na(mortouvrage_layer$potential_nb_killed)] <- NA
  }
  Encoding(	mortouvrage_layer$op_placename) <- "UTF-8"
  mortouvrage_layer<- mortouvrage_layer %>% mutate(op_placename=stri_trans_general(op_placename, "Latin-ASCII"))
  #				mortouvrage_layer$num2 <- 1:nrow(mortouvrage_layer)
  #				mortouvrage_layer$num2[!is.na(mortouvrage_layer$potential_nb_killed)&mortouvrage_layer$potential_nb_killed==0] <- NA
  return(list(bv_layer=bv_layer, mortouvrage_layer=mortouvrage_layer))
}

#' Function used twice in observeEvent selectize espece and selectize sector server_mont1
#' updates pred, dam_layer, and dam_data and return them
#' @param .result_per_dam A dataset in which the individual effect of dam has been simulated
#' see Rmd individual_dam_effect. The size of the dots in map will be returned, it corresponds to
#' delta the change in number of juvenile when the dam is removed
#' @param .dam_rios_shp The object dam_rios with both shapes for segments and dams filled
#' @param .params The parameters used (passed to m_create_dam_layer)
#' @param pred A list produced by fn_dataset_model_basin_scenario with 3 elements :
#' dataset the dataset to predict the models (based on idsegments)
#' dam_rioss An object of class dam_rioss eventually reduced to the sub basin  
#' rrps The height predicted when there is no height.
#' @returns A list with three elements :
#' `dam_layer` : a layer for dams,
#' `dam_data` a dataset with columns `id`,`id_original`,`op_placename`,`po_obstruction_height`,
#' `po_presence_pass`,`ouvrage_aval` (utilisé pour le shiny pour indiquer d'aller chercher les ouvrages en aval)
#' predwithsize Same as `pred`  but with values for `rank_dist`, `perc_flow` and `size` added to 
#' `pred$dam_rioss@datadam`
#' `Size` is the effect of the dams removal in terms of juvenile gain, `perc_flow`
#' is the percentage of the flow in the segment compared to the estuary, and `rank_dist`
#' is a ranking of the dams in the basin (subselection according to the distance to the sea,
#' and the flow)

m_create_layer_data <- function(.result_per_dam, .dam_rios_shp, .params, pred){
  
  # this function can be computed with datasets having or not having (init) the size attribute joined
  if (!"size" %in% colnames(pred$resinit$dam_rioss@datadam)){
    pred$resinit$dam_rioss@datadam <-  left_join(pred$resinit$dam_rioss@datadam,
                                             .result_per_dam |> select(ob_id,rank_dist,perc_flow,rank, delta),
                                             join_by(ob_id)) |> rename(size = delta)
  }
  browser()
  # see in m_create_dam_layer, currently only selected is_latest_period in damrioss@datadam
  dam_layer <- m_create_dam_layer(
    dam_rios_sub. = pred$resinit$dam_rioss,
    dam_rios_shp. = .dam_rios_shp,
    params.= .params,
    size = TRUE)
  
  dam_data <- dam_layer |>
    sf::st_drop_geometry() |>
    select( -hpred, -googlemapscoods, -source_h_chute) |>
    mutate(ouvrage_aval = FALSE, supprime_ligne = FALSE)
  
  return(list("dam_layer" = dam_layer, "dam_data" = dam_data, resinitwithsize=pred$resinit))
}
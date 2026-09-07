
#' this function will build the dataset to be used in m_mapview_dam
#' @param dam_rios_sub. The subset on the basin, `dam_rios_sub.@datadam` may  
#'  contain the whole area or be reduced to a sub-basin
#' @param dam_rios_shp. A dam rios object with the shpdam slot filled.
#' @param param. The list of parameters
#' @param pop_gain boolean, is the pop_gain from dam removal to be included in layer ?

m_create_dam_layer <- function(dam_rios_sub.,  dam_rios_shp., params., pop_gain = FALSE) {
  
  layer <- dam_rios_shp.@shpdam |>
    st_transform(crs = 4326) |>
    select(-idsegment) |>
    inner_join(filter(dam_rios_sub.@datadam,is_latest_period), by = join_by(op_id)) |>
    filter(!duplicated(ob_id)) |> # BUG I DON'T UNDERSTAND WHY
    # note : dam_rios has been filtered on data in test_shiny_server.qmd but not for datadam.
    # here I only select the latest version, that might need to be changed if we want to
    # display the history of the dam.
    left_join(
      dam_rios_sub.@dbeel_view_pass |> 
        filter(species == convert_code_to_species(params.$species)) |> 
        select(-all_of(c("id_original", "op_id"))),
      by = join_by(ob_id)
    ) 
  layer$id <- seq_len(nrow(layer))
  if (pop_gain) {
    layer <- layer |>
      select(
        id,
        # op_id,
        id_original,
        op_placename,
        po_obstruction_height,
        hpred,
        po_presence_pass,
        googlemapscoods,
        source_h_chute,
        pop_gain)
  }  else {
    layer <- layer |>
      select(
        id,
        # op_id,
        id_original,
        op_placename,
        po_obstruction_height,
        hpred,
        po_presence_pass,
        googlemapscoods,
        source_h_chute
      )
  }
  return(layer)
}

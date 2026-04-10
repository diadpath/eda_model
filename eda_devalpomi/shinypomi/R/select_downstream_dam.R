#' Returns a table with dams pre filled for shiny, including the downstream dams
#' as several dams might be on the same segment, only the dams located downtream
#' from the current dam are selected

#'@param dam_rios An object of class `BaseEdaRiosRiversegmentsDam` 
#'@param resinit The dataset with initial predictions
#'@param ouv_id A vector of id_original of selected dams
# pred <- predreact()
# selected_dam = ouv_id
select_downstream_dam <- function(pred, ouv_id){
  datadam <- pred$resinit$dam_rioss@datadam
  dam_rn_dwn <- pred$resinit$dam_rioss@dam_rn_dwn

  op_id_sel <- datadam[datadam$id_original %in% ouv_id, "op_id"]
  # dans le tableau dam_rn_dwn, recherche du segment source
  idsegment <- dam_rn_dwn |> filter(op_id %in% op_id_sel) |>
    filter(vecteurchemin == idsegmentsource) |> 
    pull(idsegmentsource)
  # contient tous les ouvrages aval y compris ceux du segment
  dam_rn_dwn_sel <- dam_rn_dwn |> filter(idsegmentsource == idsegment)
  #On sépare ce qui se passe à l'aval et sur le segment
  vraiment_aval <- dam_rn_dwn_sel |> filter(idsegmentsource != vecteurchemin)
  sur_le_segment <- dam_rn_dwn_sel |> filter(idsegmentsource == vecteurchemin)
  # On va rechercher la position sur le segment des ouvrages selectionnés
  # qu'on va remettre dans le tableau avec un nouveau nom de colonne (postion_ouvrage_selectionne)
  ouvrages_actuels <-  sur_le_segment |> 
    filter(op_id %in% op_id_sel) |> 
    select(idsegmentsource, position_ouvrage_segment) |>
    rename(position_ouvrage_selectionne = position_ouvrage_segment)
   # jointure pour remettre la colonne qui va bien 
  sur_le_segment <- sur_le_segment |> filter(!op_id %in% op_id_sel) |> left_join(ouvrages_actuels, by = "idsegmentsource") 
  # selection parmi les ouvrages du segment de ceux qui sont en aval
  sur_le_segment <- sur_le_segment |> filter(position_ouvrage_segment < position_ouvrage_selectionne)  |> 
    select(-position_ouvrage_selectionne)
  dam_rn_dwn_sel <- rbind(vraiment_aval, sur_le_segment)
  id_original_aval <- dam_rn_dwn_sel |> select(op_id) |> inner_join(datadam, by = join_by(op_id)) |> 
    pull(id_original)
  return(id_original_aval)
}
                          
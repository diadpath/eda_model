#' Recherche du sous bassin contenant les ouvrages sélectionnés
#' @description Utilisé dans server_mont2.R lorsque le calcul du scénario est lancé
#' sans sous bassin sélectionné ("tous"). Les sous bassins étant imbriqués (Alagnon
#' dans Allier dans Loire), on renvoie le plus petit sous bassin de la liste
#' contenant tous les ouvrages.
#' @param id_original Un vecteur de codes ROE des ouvrages sélectionnés
#' @param dam_rios Un objet de classe `BaseEdaRiosRiversegmentsDam` (tous les bassins)
#' @param dam_rios_shp Un objet dam_rios avec le slot shpdam (contient l'idsegment de l'ouvrage)
#' @param basin_segments La table `ui_mont_basin_segments` (sous_bassin, idsegment)
#' générée dans build/build_data_for_shiny_montepomi.R
#' @returns Une liste avec `sous_bassin` le code du plus petit sous bassin contenant
#' tous les ouvrages (NULL si aucun), et `sous_bassins_ouvrages` les codes des plus
#' petits sous bassins de chacun des ouvrages. Si `sous_bassins_ouvrages` contient
#' plusieurs valeurs, les ouvrages sont sur des sous bassins différents et le calcul
#' sera fait sur un bassin plus grand.
m_find_subbasin <- function(id_original, dam_rios, dam_rios_shp, basin_segments) {
  op_id_sel <- dam_rios@datadam |>
    filter(id_original %in% !!id_original) |>
    distinct(op_id) |>
    pull(op_id)
  idsegment_sel <- dam_rios_shp@shpdam |>
    sf::st_drop_geometry() |>
    filter(op_id %in% op_id_sel, !is.na(idsegment)) |>
    distinct(idsegment) |>
    pull(idsegment)
  if (length(idsegment_sel) == 0) {
    return(list(sous_bassin = NULL, sous_bassins_ouvrages = character()))
  }
  basin_size <- basin_segments |> count(sous_bassin, name = "n_segments")
  # plus petit sous bassin de chaque segment d'ouvrage
  sous_bassins_ouvrages <- basin_segments |>
    filter(idsegment %in% idsegment_sel) |>
    inner_join(basin_size, by = join_by(sous_bassin)) |>
    group_by(idsegment) |>
    slice_min(n_segments, n = 1, with_ties = FALSE) |>
    pull(sous_bassin) |>
    unique()
  # plus petit sous bassin contenant tous les segments
  candidates <- basin_segments |>
    filter(idsegment %in% idsegment_sel) |>
    count(sous_bassin, name = "n_found") |>
    filter(n_found == length(idsegment_sel)) |>
    inner_join(basin_size, by = join_by(sous_bassin)) |>
    arrange(n_segments)
  if (nrow(candidates) == 0) {
    return(list(sous_bassin = NULL, sous_bassins_ouvrages = sous_bassins_ouvrages))
  }
  return(list(sous_bassin = candidates$sous_bassin[1], sous_bassins_ouvrages = sous_bassins_ouvrages))
}

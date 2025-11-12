#' @param prediction
#' @param rivermap Le jeu de données rivières (rn par défaut)
#' @param modèle Le type sortie
m_mapview <- function(
    predictions,
    rivermap = rn,
    output = c("density_actu",
               "pred_n_actu",
               "delta_pred_n",
               "delta_density",
               "pred_n",
               "density",
               "pred_habitat"),
    dark_mode = c("light", "dark"),
    max. = NULL) {
  modele <- match.arg(modele)
  dark_mode <- match.arg(dark_mode)
  layer <- rivermap %>%
    st_transform(crs = 4326) %>%
    inner_join(predictions)

  options(warn = -1)
  if (is.null(max.)) {
    m <- mapview(layer,
      map.types =
        switch(dark_mode,
          "dark" = c("CartoDB.DarkMatter", "Esri.WorldShadedRelief"),
          "light" = c("Esri.NatGeoWorldMap", "GeoportailFrance.orthos")
        ),
      zcol = output
    )
  } else {
    m <- mapview(layer,
      map.types =
        switch(dark_mode,
          "dark" = c("CartoDB.DarkMatter", "Esri.WorldShadedRelief"),
          "light" = c("Esri.NatGeoWorldMap", "GeoportailFrance.orthos")
        ),
      zcol = output,
      at = pretty(c(0, max.), n = 10)
    )
  }
  return(m)
  options(warn = 0)
}

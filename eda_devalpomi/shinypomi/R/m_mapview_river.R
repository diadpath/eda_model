#' Mapview de l'effet du scenario d'enlèvement d'ouvrage
#' @param predictions Le jeu de données des prédictions fourni dans shiny par predreact() can have no values 
#' if predict  = "none" but must be restricted to the subbasins in the shiny app
#' auquel cas seul le rivermap geom est utilisé
#' @param rivermap Le jeu de données rivières (rn par défaut)
#' @param output Le type de sorties, density_actu,pred_n_actu,delta_pred_n,
#' delta_density,pred_n,density,pred_habitat,none
#' @param dark_mode "dark" ou "light"
#' @param max. default NULL, la valeur max de la sortie passée à pretty(c(0, max.), n = 10)
#' @returns Un objet mapview
m_mapview_river <- function(
    predictions,
    rivermap = rn,
    output = c("density_actu",
               "pred_n_actu",
               "delta_pred_n",
               "delta_density",
               "pred_n",
               "density",
               "pred_habitat",
               "pred_delta",
               "pred_gamma",
               "none"),
    dark_mode = c("light", "dark"),
    max. = NULL) {
  output <- match.arg(output)
  dark_mode <- match.arg(dark_mode)

    layer <- rivermap %>%
    st_transform(crs = 4326) %>%
    inner_join(predictions)
  
   options(warn = -1)
  if (output == "none"){
    m <- mapview(layer,
            map.types =
              switch(dark_mode,
                     "dark" = c("CartoDB.DarkMatter", "Esri.WorldShadedRelief"),
                     "light" = c("Esri.NatGeoWorldMap", "GeoportailFrance.orthos")
              ),
            color = switch(dark_mode,
                           "dark" = "#7ad3ff",
                           "light" ="#1a89ec"),
            legend= FALSE)
            
  } else  if (is.null(max.)) {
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

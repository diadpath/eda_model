#' @param modele
m_mapview <- function(
    predictions,
    rivermap = rn,
    modele = c("delta", "density", "habitat", "number"),
    dark_mode = c("light", "dark")) {
  modele <- match.arg(modele)
  dark_mode <- match.arg(dark_mode)
  layer <- rivermap %>%
    st_transform(crs = 4326) %>%
    left_join(predictions)
  layer <- layer %>% mutate(
    # delta = pred_delta,
    # density = pred_delta * pred_gamma,
    habitat = pred_habitat,
    number = pred_n
  )
  palnum <- colorNumeric("PuRd",
    domain = c(0, max(layer[[modele]], na.rm = TRUE))
  )
  options(warn = -1)
  m <- mapview(layer,
    map.types =
      switch(dark_mode,
        "dark" = c("CartoDB.DarkMatter", "Esri.WorldShadedRelief"),
        "light" = c("Esri.NatGeoWorldMap", "GeoportailFrance.orthos")
      ),
    zcol = modele
  )
  return(m)
  options(warn = 0)
}

#' @param modele
m_mapview <- function(
    predictions,
    rivermap = rn,
    modele = c("delta", "density", "habitat", "number", "gain"),
    dark_mode = c("light", "dark"),
    max_density = NULL) {
  modele <- match.arg(modele)
  dark_mode <- match.arg(dark_mode)
  layer <- rivermap %>%
    st_transform(crs = 4326) %>%
    inner_join(predictions)
  layer <- layer %>% mutate(
    delta = pred_delta,
    density = pred_delta * pred_gamma / 100,
    habitat = pred_habitat,
    number = pred_n
  )

  options(warn = -1)
  if (is.null(max_density)) {
    m <- mapview(layer,
      map.types =
        switch(dark_mode,
          "dark" = c("CartoDB.DarkMatter", "Esri.WorldShadedRelief"),
          "light" = c("Esri.NatGeoWorldMap", "GeoportailFrance.orthos")
        ),
      zcol = modele
    )
  } else {
    m <- mapview(layer,
      map.types =
        switch(dark_mode,
          "dark" = c("CartoDB.DarkMatter", "Esri.WorldShadedRelief"),
          "light" = c("Esri.NatGeoWorldMap", "GeoportailFrance.orthos")
        ),
      zcol = modele,
      at = pretty(c(0, max_density), n = 10)
    )
  }
  return(m)
  options(warn = 0)
}

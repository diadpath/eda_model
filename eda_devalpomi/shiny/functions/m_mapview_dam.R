#' this function will plot the dams, intended to be used in conjunction
#' with other mapviews
#' @param dam_rios_shp. A dam rios object with the shpdam slot filled.
#' @param dam_rios_sub. The subset on the basin
#' @param values The data associated with dam points to show on hover or click
m_mapview_dam <- function(
    dam_rios_sub.,
    dam_rios_shp.,
    values = c("po_obstruction_height", "hpred"),
    dark_mode = c("light", "dark")) {
  if (is.null(dam_rios_shp.@shpdam)) stop("The m_mapview_dam method is expected to
  run with a dataset where @shpdam is filled")
  dark_mode <- match.arg(dark_mode)
  layer <- dam_rios_shp.@shpdam %>%
    st_transform(crs = 4326) %>%
    select(-idsegment) %>%
    inner_join(dam_rios_sub.@datadam, by = join_by(op_id)) %>%
    left_join(dam_rios_sub.@dbeel_view_pass %>% select(-all_of(c("id_original", "op_id"))), by = join_by(ob_id)) %>%
    mutate(label = sprintf(
      '%s <br>
					code: %s <a href="%s" target="_blank">google</a> <br>
					h: %1.2f,<br>
					hpred:%1.2f,<br>',
      stringi::stri_trans_general(layer$op_placename, "latin-ascii"),
      layer$id_original,
      layer$googlemapscoods,
      layer$po_obstruction_height,
      layer$hpred
    ))
  # see if needed

  getColor <- function(layer) {
    mapply(
      FUN = function(pres, h) {
        if (h == 0) {
          "blue"
        } else if (pres & !is.na(pres)) {
          "green"
        } else if (!pres & !is.na(pres)) {
          "red"
        } else {
          "grey"
        }
      },
      layer$po_presence_pass,
      layer$hpred
    )
  }
  layer$color <- getColor(layer)

  # getIcon <- function(layer) {
  #   sapply(layer$po_obstruction_height, function(h) {
  #     if (is.na(h)) {
  #       "tree"
  #     } else {
  #       "ios-close"
  #     }
  #   })
  # }


  # icons <- awesomeIcons(
  #   icon = getIcon(layer),
  #   iconColor = "black",
  #   library = "ion",
  #   markerColor = getColor(layer)
  # )

  leaflet_map <- leaflet() %>%
    addProviderTiles(switch(dark_mode,
      "dark" = providers$CartoDB.DarkMatter,
      "light" = providers$Esri.NatGeoWorldMap,
      group = "fond"
    )) %>%
    addCircleMarkers(
      data = layer,
      popup = ~label,
      color = ~color,
      layerId = ~op_id,
      clusterOptions = markerClusterOptions()
    )

  m <- mapview()
  m@map <- leaflet_map

  return(m)
}

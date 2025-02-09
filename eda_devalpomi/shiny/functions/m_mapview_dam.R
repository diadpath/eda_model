#' this function will plot the dams, intended to be used in conjunction
#' with other mapviews
#' @param dam_rios_shp. A dam rios object with the shpdam slot filled.
#' @param dam_rios_sub. The subset on the basin
create_dam_layer <- function(dam_rios_sub., dam_rios_shp.) {
  layer <- dam_rios_shp.@shpdam |>
    st_transform(crs = 4326) |>
    select(-idsegment) |>
    inner_join(dam_rios_sub.@datadam, by = join_by(op_id)) |>
    left_join(
      dam_rios_sub.@dbeel_view_pass |>
        select(-all_of(c("id_original", "op_id"))),
      by = join_by(ob_id)
    )
  layer$id <- seq_len(nrow(layer))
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



m_mapview_dam <- function(
    layer.,
    dark_mode = c("light", "dark")) {
  if (is.null(dam_rios_shp.@shpdam)) {
    stop("The m_mapview_dam method is expected to run
    with a dataset where @shpdam is filled")
  }
  dark_mode <- match.arg(dark_mode)
  layer <- layer.
  getlabel <- function(layer) {
    layer |>
      mutate(label = sprintf(
        '%s <br>
					code: %s <a href="%s" target="_blank">google</a> <br>
					h: %1.2f,<br>
					hpred:%1.2f,<br>
          source:%s,<br>
          passe fonctionnelle:%s',
        stringi::stri_trans_general(layer$op_placename, "latin-ascii"),
        layer$id_original,
        layer$googlemapscoods,
        layer$po_obstruction_height,
        layer$hpred,
        layer$source_h_chute,
        layer$po_presence_pass
      )) |>
      pull(label)
  }
  getcolor <- function(layer) {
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
  layer$color <- getcolor(layer)
  layer$label <- getlabel(layer)

  leaflet_map <- leaflet::leaflet() |>
    leaflet::addProviderTiles(switch(dark_mode,
      "dark" = leaflet::providers$CartoDB.DarkMatter,
      "light" = leaflet::providers$Esri.NatGeoWorldMap,
      group = "fond"
    )) |>
    leaflet::addCircleMarkers(
      data = layer,
      popup = ~label,
      color = ~color,
      layerId = ~id,
      clusterOptions = leaflet::markerClusterOptions()
    )

  m <- mapview::mapview()
  m@map <- leaflet_map

  return(m)
}

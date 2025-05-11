#' this function will plot the dams, intended to be used in conjunction
#' with other mapviews
#' @param dam_rios_shp. A dam rios object with the shpdam slot filled.
#' @param dam_rios_sub. The subset on the basin
create_dam_layer <- function(dam_rios_sub., dam_rios_shp.,size = FALSE) {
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
  if (size){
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
        size)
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
  }

  
  
  #' Note if radius = TRUE then layer must have a column size
  m_mapview_dam <- function(
    layer.,
    dark_mode = c("light", "dark"),
    radius = FALSE) {
    
    dark_mode <- match.arg(dark_mode)
    layer <- layer.
    if (radius & !"size" %in% colnames(layer)) {
      stop("With radius set to TRUE, layer must have a column named size")
      layer$size <- NA # for getcolor to always work below
    }
    getlabel <- function(layer, radius) {
      if (! radius){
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
          layer$po_presence_pass,
        )) |>
        pull(label)
      } else {
        layer |>
          mutate(label = sprintf(
            '%s <br>
					code: %s <a href="%s" target="_blank">google</a> <br>
					h: %1.2f,<br>
					hpred:%1.2f,<br>
          source:%s,<br>
          passe fonctionnelle:%s,<br>
          prod_juveniles:%1.2f',
            stringi::stri_trans_general(layer$op_placename, "latin-ascii"),
            layer$id_original,
            layer$googlemapscoods,
            layer$po_obstruction_height,
            layer$hpred,
            layer$source_h_chute,
            layer$po_presence_pass,
            layer$size
          )) |>
          pull(label)
        }
    }
    getcolor <- function(layer) {
      mapply(
        FUN = function(pres, h, size) {
          if (h == 0) {
            ifelse (is.na(size), "blue","cyan")
          } else if (pres & !is.na(pres)) {
            ifelse (is.na(size), "forestgreen","green")
          } else if (!pres & !is.na(pres)) {
            ifelse (is.na(size),"red","orange")
          } else {
            ifelse (is.na(size),"grey","grey90")
          }
        },
        layer$po_presence_pass,
        layer$hpred,
        layer$size
      )
    }
    layer$color <- getcolor(layer)
    layer$label <- getlabel(layer, radius)
    
    if (radius){
 
      layer$size = 1+log(layer$size+1) #  range 1-13
      layer$size[is.na(layer$size)] <- 0.01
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
        radius = ~size,
        layerId = ~id
      )
    } else {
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
    }
    
    m <- mapview::mapview()
    m@map <- leaflet_map
    
    return(m)
  }
  
  

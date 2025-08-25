#' this function will plot the dams, intended to be used in conjunction
#' with other mapviews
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
    getlabel <- function(layer, .radius) {
      if (! .radius){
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
    getcolor <- function(layer, .radius) {
      if (.radius){
      mapply(
        FUN = function(pres, h, size) {
          if (h == 0) {
            ifelse (is.na(size), "blue","cyan")
          } else if (pres & !is.na(pres)) {
            ifelse (is.na(size), "darkgreen","limegreen")
          } else if (!pres & !is.na(pres)) {
            ifelse (is.na(size),"red","orange")
          } else {
            ifelse (is.na(size),"grey","black")
          }
        },
        layer$po_presence_pass,
        layer$hpred,
        layer$size
      )
    } else {
      mapply(
          FUN = function(pres, h) {
            if (h == 0) {
             "blue"
            } else if (pres & !is.na(pres)) {
              "forestgreen"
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
    }
   
    layer$color <- getcolor(layer, .radius=radius)
    layer$label <- getlabel(layer, .radius=radius)
    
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
      ) |>
      leaflet::addLegend(
        position="topright",
        colors = c("blue","cyan","darkgreen","limegreen","red","orange", "grey","black"),
        labels = c("h=0, prod=NA", "h=0, prod !=NA", "Presence passe, prod=NA", "Presence passe, prod !=NA", "Pas de passe, prod=NA", "Pas de passe, prod!=NA", "h predite, prod NA", "h predite, prod!=NA"),
        opacity = 1)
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
        ) |>
        leaflet::addLegend(
          position="topright",
          colors = c("blue","forestgreen","red", "grey"),
          labels = c("h=0", "Avec passe", "Sans passe", "h predite"),
          opacity = 1)
    }
    
    m <- mapview::mapview()
    m@map <- leaflet_map
    
    return(m)
  }
  
  

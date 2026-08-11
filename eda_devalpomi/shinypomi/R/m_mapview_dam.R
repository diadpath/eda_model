#' this function will plot the dams, intended to be used in conjunction
#' with other pviews
#' @note if radius = TRUE then layer must have a column pop_gain
#' @param layer. The layer of dams produced by `m_create_layer_data`
#' @param dark_mode "light" or "dark"
#' @param dam_mode  One of "scenario" (provide a table with modified dams),  "individual_dam_effect", "cluster"
#' @param tab_scenario The table of dam scenario to be passed if dam_mode = "scenario"
  m_mapview_dam <- function(
    layer.,
    dark_mode = c("light", "dark"),
    dam_mode = c("scenario",  "individual_dam_effect", "cluster"),
    tab_scenario = NULL) {
    
    dark_mode <- match.arg(dark_mode)
    dam_mode <- match.arg(dam_mode)
    if (!is.null(tab_scenario) & dam_mode == "individual_dam_effect") stop("provide a tab_scenario (selected_dam()) if dam_mode = scenario")
    radius <- dam_mode == "individual_dam_effect"
    layer <- layer.
    if (radius & !"pop_gain" %in% colnames(layer)) {
      stop("With radius set to TRUE, layer must have a column named pop_gain")
      layer$pop_gain <- NA # for getcolor to always work below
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
            layer$pop_gain
          )) |>
          pull(label)
        }
    }
    getcolor <- function(layer, .radius) {
      if (.radius){
      mapply(
        FUN = function(pres, h, pop_gain) {
          if (h == 0) {
            ifelse (is.na(pop_gain), "blue","cyan")
          } else if (pres & !is.na(pres)) {
            ifelse (is.na(pop_gain), "darkgreen","limegreen")
          } else if (!pres & !is.na(pres)) {
            ifelse (is.na(pop_gain),"red","orange")
          } else {
            ifelse (is.na(pop_gain),"grey","black")
          }
        },
        layer$po_presence_pass,
        layer$hpred,
        layer$pop_gain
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
    
    if (dam_mode == "individual_dam_effect"){
 
      layer$pop_gain = 1+log(layer$pop_gain+1) #  range 1-13
      layer$pop_gain[is.na(layer$pop_gain)] <- 0.01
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
        radius = ~pop_gain,
        layerId = ~id
      ) |>
      leaflet::addLegend(
        position="topright",
        colors = c("blue","cyan","darkgreen","limegreen","red","orange", "grey","black"),
        labels = c("h=0, prod=NA", "h=0, prod !=NA", "Presence passe, prod=NA", "Presence passe, prod !=NA", "Pas de passe, prod=NA", "Pas de passe, prod!=NA", "h predite, prod NA", "h predite, prod!=NA"),
        opacity = 1)
    
    } else if (dam_mode == "scenario") {
      
      if (is.null(tab_scenario)) stop("You should load a tab_scenario to use m_mapview_dam with option scenario")
      # test for change only in the subset where data has changed and then join
      # the remainder of the table
      layerscenario <- layer |> 
        select(id_original, po_obstruction_height, po_presence_pass, hpred) |>
      rename(hold = po_obstruction_height, passold =po_presence_pass) |>
      inner_join(        tab_scenario, by = join_by(id_original))
      layeroutside <- layer[!layer$id_original %in% layerscenario$id_original,]
      layerscenario$po_presence_pass[is.na(layerscenario$po_presence_pass)] <- FALSE
      layerscenario$passold[is.na(layerscenario$passold)] <- FALSE
      testchangepass <- layerscenario$po_presence_pass != layerscenario$passold
      layerscenario$po_obstruction_height[is.na(layerscenario$po_obstruction_height)] <- 0
      layerscenario$hold[is.na(layerscenario$hold)] <- 0
      testchangeheight <- layerscenario$po_obstruction_height != layerscenario$hold
      testchangehpred <- layerscenario$hpred != layerscenario$hold
      #Attention may not have sense if the model does not use hpred 
      layerscenario$color[testchangeheight | testchangepass | testchangehpred]<- "orange"
      layer <- layerscenario |> select(-hold,-passold) |>
        bind_rows(layeroutside)
      leaflet_map <- leaflet::leaflet() |>
        leaflet::addProviderTiles(switch(dark_mode,
                                         "dark" = leaflet::providers$CartoDB.DarkMatter,
                                         "light" = leaflet::providers$OpenTopoMap,
                                         group = "fond"
        )) |>
        leaflet::addCircleMarkers(
          data = layer,
          popup = ~label,
          color = ~color,
          layerId = ~id,
          clusterOptions = NULL
        ) |>
        leaflet::addLegend(
          position="topright",
          colors = c("blue","forestgreen","red", "grey", "orange"),
          labels = c("h=0", "Avec passe", "Sans passe", "h predite", "scenario"),
          opacity = 1)
      
    } else if (dam_mode == "cluster") {
      
      leaflet_map <- leaflet::leaflet() |>
        leaflet::addProviderTiles(switch(dark_mode,
                                         "dark" = leaflet::providers$CartoDB.DarkMatter,
                                         "light" = leaflet::providers$Esri.WorldImagery,
                                         group = "fond"
        )) |>
        leaflet::addProviderTiles(switch(dark_mode,
                                         "dark" = leaflet::providers$Stadia.AlidadeSatellite,
                                         "light" = leaflet::providers$GeoportailFrance.orthos,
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
  
  

# draw_gt2basinmap <- function() {
# 	pal <- colorFactor("viridis", domain = NULL)
#
# 	mymapgt2basinmap <- leaflet(gt6_basin)%>%
# 			addProviderTiles(providers$Esri.WorldPhysical, group="background_map") %>%
# 			addPolygons(
# 					smoothFactor = 0.5,
# 					opacity = 1.0,
# 					fillOpacity = 0.8,
# 					fillColor = ~pal(basin),
# 					color="black",
# 					weight=1,
# 					layerId = gt6_basin$id,
# 					highlightOptions = highlightOptions(color = "white", weight = 2,
# 							bringToFront = TRUE)) %>%
# 			addLegend( "topleft",
# 					pal=pal,
# 					values=gt6_basin$basin,
# 					title = "Basins for mortality",
# 					opacity = 0.8)
# 	return(mymapgt2basinmap)
# }

# espece. <- "eel" ; basin.= "Loire-Bretagne"; repartition.="Current";migration.="Vilaine";model_missing.="TRUE";dark_mode = "light"
# load("shinydata/shiny_deval_list.Rdata")
# ldeval_layer <-d_get_mortdam_layer(
#   ldeval_origin = shiny_deval_list,
#    espece.,
#    basin.,
#    repartition.,
#    migration.,
#    model_missing.)

d_mapview <- function(
    ldeval_layer,
    dark_mode = "light",
    ouvrages_potentiels = FALSE) {
  # browser()
  mortouvrage_layer <- ldeval_layer$mortouvrage_layer
  bv_layer <- ldeval_layer$bv_layer
  # feature.id = TRUE (below) uses rownames() as the marker click id in shiny
  # (input$carte_mortalite_marker_click$id) — hpp_id is unique per row/marker.
  # tibbles silently ignore rownames<- (deprecated), so drop the tbl classes
  # first to get plain data.frame/sf row name behaviour.
  class(mortouvrage_layer) <- setdiff(class(mortouvrage_layer), c("tbl_df", "tbl"))
  rownames(mortouvrage_layer) <- mortouvrage_layer$hpp_id
  mortouvrage_layer <- mortouvrage_layer %>%
    # "inputted" is the label produced by the current segment_mortality() (S4/BaseEdaRiosRiversegmentsDamTurb.R);
    # "imputed" is kept for compatibility with shiny_deval_list.Rdata files built by older code versions.
    # "unknown" (no value at all, not even imputed) stays NA on purpose: nothing to plot.
    mutate(mode = recode(mode, calculated = "calcul", inputted = "moyenne", imputed = "moyenne", .default = NA_character_))
  mortouvrage_layer$mode <- as.factor(mortouvrage_layer$mode)
  mortouvrage_layer$`id_original (ouvrage pere)` <- mortouvrage_layer$id_original
  mortouvrage_layer$`id_original (ouvrage fils)` <- mortouvrage_layer$hpp_id_original
  palnum <- colorNumeric("PuRd", domain = c(0, max(mortouvrage_layer$net_nb_killed, na.rm = TRUE)))
  palnum2 <- colorNumeric("Reds", domain = c(0, max(mortouvrage_layer$net_nb_killed, na.rm = TRUE)))
  # palf <- colorFactor("RdYlBu", domain=mortouvrage_layer$mode)
  # previewColors(colorFactor("RdYlBu", domain=mortouvrage_layer$mode), unique(mortouvrage_layer$mode))
  Encoding(mortouvrage_layer$hpp_name) <- "UTF-8"
  mortouvrage_layer$label <- sprintf(
    '%s <br>
					code: %s source: %s <a href="%s" target="_blank">google</a> <br>
					nb mort net: %1.0f,<br>
					nb mort potentiel:%1.0f,<br>
					taux mort.: %1.2f',
    stringi::stri_trans_general(mortouvrage_layer$hpp_name, "latin-ascii"),
    mortouvrage_layer$hpp_id_original,
    mortouvrage_layer$hpp_source,
    mortouvrage_layer$googlemapscoods,
    mortouvrage_layer$net_nb_killed,
    mortouvrage_layer$potential_nb_killed,
    mortouvrage_layer$mort_rate
  )
  mortouvrage_layer$cex <- sqrt(200 * mortouvrage_layer$net_nb_killed / sum(mortouvrage_layer$potential_nb_killed, na.rm = TRUE))
  # mortouvrage_layer$cex[is.na(  mortouvrage_layer$cex)] <- 0 # otherwise seo

  mortouvrage_layer$mort_rate <- round(mortouvrage_layer$mort_rate, 2)
  mortouvrage_layer$potential_nb_killed <- round(mortouvrage_layer$potential_nb_killed)
  mortouvrage_layer$net_nb_killed <- round(mortouvrage_layer$net_nb_killed)

  options(warn = -1)
  m <- mapview(bv_layer,
    map.types =
      switch(dark_mode,
        "dark" = c("CartoDB.DarkMatter", "Esri.WorldShadedRelief"),
        "light" = c("Esri.NatGeoWorldMap", "GeoportailFrance.orthos")
      ),
    zcol = "mort_rate_all"
  )
  if (sum(mortouvrage_layer$mode == "calcul", na.rm = TRUE) > 0) {
    m <- m + mapview(mortouvrage_layer[mortouvrage_layer$mode == "calcul", ],
      zcol = "net_nb_killed",
      color = "green",
      col.region = RColorBrewer::brewer.pal(9, "YlGn"),
      cex = "cex",
      legend = TRUE,
      popup = popupTable(mortouvrage_layer[mortouvrage_layer$mode == "calcul", ],
        zcol = c(
          "id_original (ouvrage pere)",
          "id_original (ouvrage fils)",
          "hpp_source",
          "op_placename",
          "mort_rate",
          "net_nb_killed",
          "potential_nb_killed"
        )
      ),
      layer.name = "Nb mort net (calcul)",
      feature.id = TRUE
    )
  }
  if (ouvrages_potentiels) {
    if (sum(mortouvrage_layer$mode == "moyenne", na.rm = TRUE) > 0) {
      m <- m + mapview(mortouvrage_layer[mortouvrage_layer$mode == "moyenne", ],
        zcol = "net_nb_killed",
        color = "red",
        col.region = RColorBrewer::brewer.pal(9, "PuRd"),
        cex = "cex",
        legend = TRUE,
        popup = popupTable(mortouvrage_layer[mortouvrage_layer$mode == "moyenne", ],
          zcol = c(
            "id_original (ouvrage pere)",
            "id_original (ouvrage fils)",
            "hpp_source",
            "op_placename",
            "mort_rate",
            "net_nb_killed",
            "potential_nb_killed"
          )
        ),
        layer.name = "Nb mort net (interpoles)",
        feature.id = TRUE
      )
    }
  }
  return(m)
  options(warn = 0)
}

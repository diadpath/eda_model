# plotly function
###############################################################################



#draw_gt2basinmap <- function() {
#	pal <- colorFactor("viridis", domain = NULL)
#	
#	mymapgt2basinmap <- leaflet(gt6_basin)%>%
#			addProviderTiles(providers$Esri.WorldPhysical, group="background_map") %>%
#			addPolygons(
#					smoothFactor = 0.5,
#					opacity = 1.0, 
#					fillOpacity = 0.8,
#					fillColor = ~pal(basin),
#					color="black",
#					weight=1,
#					layerId = gt6_basin$id,
#					highlightOptions = highlightOptions(color = "white", weight = 2,
#							bringToFront = TRUE)) %>%
#			addLegend( "topleft",
#					pal=pal,
#					values=gt6_basin$basin,
#					title = "Basins for mortality",
#					opacity = 0.8)
#	return(mymapgt2basinmap)
#}

#espece. <- "eel" ; basin.= "Loire"; repartition.="Current";migration.="Vilaine";model_missing.="TRUE"

#ldeval_layer <-d_get_mortdam_layer(
#    shiny_list=shiny_deval_list,
#    espece.,
#    basin.,
#    repartition.,
#    migration.,
#    model_missing.)

m_map <- function(
    ldeval_layer,
    dark_mode = "light"
){
	
#  ll <- d_get_mortdam_layer(basin.=basin,
#      repartition.=repartition,
#      migration.=migration,
#      model_missing.=model_missing)	
  #browser()
	mortouvrage_layer <- ldeval_layer$mortouvrage_layer 
	bv_layer <- ldeval_layer$bv_layer	
  mortouvrage_layer <- mortouvrage_layer %>% mutate(mode=recode(mode,calculated = "calcul", 
                                                                inputted = "moyenne", .default = NA_character_)) 
  mortouvrage_layer$mode <- as.factor(mortouvrage_layer$mode)
  palnum <- colorNumeric("viridis", domain = bv_layer$taux_mortalite) # TODO check colors dark and light mode
	palf <- colorFactor("RdYlBu", domain=mortouvrage_layer$mode) 
	# previewColors(colorFactor("RdYlBu", domain=mortouvrage_layer$mode), unique(mortouvrage_layer$mode))
	Encoding(mortouvrage_layer$hpp_name)  <- "UTF-8"
	mortouvrage_layer$label <- sprintf('%s <br> 
					code: %s source: %s <a href="%s" target="_blank">google</a> <br>
					nb mort net: %1.0f,<br> 
					nb mort potentiel:%1.0f,<br> 
					taux mort.: %1.2f',
			stringi::stri_trans_general(mortouvrage_layer$hpp_name,"latin-ascii"), 
			mortouvrage_layer$hpp_id_original, 
			mortouvrage_layer$hpp_source,
			mortouvrage_layer$googlemapscoods,
			mortouvrage_layer$net_nb_killed,
			mortouvrage_layer$potential_nb_killed,
			mortouvrage_layer$mort_rate
	)
	leaflet(bv_layer) %>% 
      # enable dark mode
			addProviderTiles(switch(dark_mode, "dark"=providers$CartoDB.DarkMatter, "light"=providers$Esri.NatGeoWorldMap, group="fond")) %>%
		
			addPolylines(color=~palnum(taux_mortalite)) %>%	
			
			addCircleMarkers(data=mortouvrage_layer,
					color = ~ palf(mode),
					fillColor = ~ palf(mode),
					fillOpacity = 0.8,
					opacity = 0.9,            
					weight = 1,
					stroke = TRUE,
					radius = 200*mortouvrage_layer$net_nb_killed/sum(mortouvrage_layer$potential_nb_killed, na.rm=TRUE), 
					popup = ~label,
					layerId = ~op_id) %>%	# this will then be op_id_pere in tablemortalityturbine and tablemortalitydam
			
			addLegend(data=bv_layer,
					pal = palnum, 
					position="bottomright", 
					values = bv_layer$taux_mortalite, 
					title = "Taux mort.", 
					group="colors")%>%	
			
			addLegend(data=mortouvrage_layer,
					pal = palf, 
					position="bottomleft", 
					group = "circles",
					values = mortouvrage_layer$mode, 
					title = "Mode calcul") %>%
			addLayersControl(overlayGroups = c("circles","colors"), position = c("topright"))

}

# -----------------------------------
# GT2 Mortality Results
# -----------------------------------

loadgt2 <- function(){
	load("GT2_data/gt2list.Rdata",envir=gt2_envir)
}

trashgt2 <- function(){
	rm(list=ls(gt2_envir), envir=gt2_envir)
	gc()
} 





output$gt2basinmap <- renderLeaflet({
			draw_gt2basinmap()
		})

# -----------------------------------
# Plotly migration eel
# -----------------------------------

# CEDRIC here I get a warning, bar objects don't have attributes 'mode'
output$gt2ploteelmig <- renderPlotly({
			req(input$gt2eelmig)
			ggplot(mf, aes(Q, Percentage, fill=loc)) +
					geom_line(aes(color = loc)) + 
					geom_point(aes(color=loc)) +
					geom_col( alpha=0.5, data= subset(mf, loc==input$gt2eelmig), show.legend =FALSE)+
					scale_colour_manual(values=c(greensudo,orangesudo,bluesudo))+
					scale_fill_manual(values=c(greensudo,orangesudo,bluesudo)) +
					theme_bw()
		})

# here a warning
#Valid attributes include:
#		'type', 'visible', 'showlegend', 'legendgroup', 'opacity', 'name', 'uid', 'ids', 'customdata', 'meta', 'selectedpoints', 'hoverinfo', 'hoverlabel', 'stream', 'transforms', 'uirevision', 'x', 'x0', 'dx', 'y', 'y0', 'dy', 'xperiod', 'yperiod', 'xperiod0', 'yperiod0', 'xperiodalignment', 'yperiodalignment', 'text', 'texttemplate', 'hovertext', 'hovertemplate', 'textposition', 'insidetextanchor', 'textangle', 'textfont', 'insidetextfont', 'outsidetextfont', 'constraintext', 'cliponaxis', 'orientation', 'base', 'offset', 'width', 'marker', 'offsetgroup', 'alignmentgroup', 'selected', 'unselected', 'r', 't', '_deprecated', 'error_x', 'error_y', 'xcalendar', 'ycalendar', 'xaxis', 'yaxis', 'idssrc', 'customdatasrc', 'metasrc', 'hoverinfosrc', 'xsrc', 'ysrc', 'textsrc', 'texttemplatesrc', 'hovertextsrc', 'hovertemplatesrc', 'textpositionsrc', 'basesrc', 'offsetsrc', 'widthsrc', 'rsrc', 'tsrc', 'key', 'set', 'frame', 'tr [... truncated] 
# comes from ggplotly.... don't know how to get rid of that		




## -----------------------------------
## Observer for polygons
## -----------------------------------

observe({
			# debug : basin.= "Adour"; repartition.="Current";migration.="Vilaine";model_missing.="TRUE"	
			basin. <- selected_basins_gt2$basin
			validate(need(length(basin.)>0, 'Select a basin'))
			repartition.=input$gt2eelmodel
			migration.=input$gt2eelmig
			model_missing.=as.character(input$checkboxgt2missing)
			rvgt2m$tablemortalitydam <- 
					gt2_envir$gt2list[[basin.]][[repartition.]][[migration.]][[model_missing.]][["tablemortalitydam"]]
			rvgt2m$tablemortalityturbine <- 
					gt2_envir$gt2list[[basin.]][[repartition.]][[migration.]][[model_missing.]][["tablemortalityturbine"]]
			main_results. <- gt2_envir$gt2list[[basin.]][[repartition.]][[migration.]][[model_missing.]][["main_results"]]
			rvgt2m$main_results <- main_results.
			
			isolate(
					output$gt2mortalitymap <- renderLeaflet({
								validate(need(length(basin.)>0, 'Select a basin'))
								gt2m_map(
										basin=basin.,
										repartition=input$gt2eelmodel,
										migration=input$gt2eelmig,
										model_missing=as.character(input$checkboxgt2missing))
							})
			
			)	
			
			output$gt2htmlsummary <- 
					renderUI({
								
								validate(need(length(basin.)>0, 'Select a basin'))
								main_results. <- rvgt2m$main_results
								
								fluidPage(
								  div(paste("BASIN : ",stringi::stri_trans_general(basin.,  "latin-ascii")), style = "color:#92d050;font-size: 32px;", align = "center"), 
								  br(),
								HTML(
										paste(
												"<div style = 'background-color: #EDA479; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
												paste("<p><li>", 
														"The number of fish dead in the basin is ",
														"N &#8224 : <strong>",main_results.$'Ndagger(sumnbmort)',"</strong></li><br>",
														"<li>","This must be compared to the total silver production ",
														"N : <strong>",main_results.$N,"</strong></li><br>",
														"<li>","Dividing number of eel dead by basin wide production gives a <span class='bigger'> basin wide mortality rate of : ",
														"T &#8224: <strong>",main_results.$T_dagger,"% </strong></span></li><br>",
														"<li>","In their <span class='bigger'> course downstream the average mortality rate is ", 
														"&#120591 &#950 : <strong>", 100*main_results.$mean_tau_zetta,"%</strong> </span></li> <br>",
														"<li>","If we only choose those eels coming from upstream Hydropower plants (HPP), the mortality is ",
														"&#120591 &#950 up : <strong>", 100*main_results.$mean_tau_zetta_up,"%</strong></li><br>",
														"<li>","This is low but the percentage of population downstream from the first HPP dam is ",
														"Ndown : <strong>",main_results.$Ndown,"%</strong></li><br>",																	
														"<li>","Finally, when crossing HPP dams, <span class='bigger'>the average mortality rate is ",
														"&#120591 : <strong>",100*main_results.$mean_tau,"%</strong></span></li><br>",
														"</p>",
														"</div>")
										)
								)
								)
							})
		})

## use reactive values to store the data you generate from observing the shape click
rvgt2m <- reactiveValues()
rvgt2m <- list()
#Create 0 row data.frame
rvgt2m$myDf <- data.frame(lat = numeric(), lon = numeric(), id = numeric())
rvgt2m$tablemortalitydam <-data.frame()
rvgt2m$tablemortalityturbine <- data.frame()

selected_basins_gt2 <- reactiveValues()
selected_basins_gt2$basin <- vector()


observeEvent(input$gt2basinmap_shape_click, {
			
			event <- input$gt2basinmap_shape_click
			#print(str(event))
			
			rvgt2m$myDf[1,] <- c(event$lat, event$lng, event$id)						
			
			basin. <- gt6_basin %>% 
					st_drop_geometry()%>%
					filter(id== event$id)%>%
					pull(basin)
			selected_basins_gt2$basin <-basin. 
			output$gt2textbasinselected <- renderText({
						basin.
					})
			pal <- colorFactor("viridis", domain = NULL)
			proxy <- leafletProxy("gt2basinmap", data = gt6_basin) %>%
					clearShapes() %>%
					clearControls() %>%
					addPolygons(
							smoothFactor = 0.5,
							opacity = 1.0, 
							fillOpacity = 0.8,
							color = ifelse(gt6_basin$id %in% rvgt2m$myDf$id,"red",NA),
							weight = ifelse(gt6_basin$id %in% rvgt2m$myDf$id,1,0),
							fillColor = ~pal(basin),
							layerId = gt6_basin$id,
							highlightOptions = highlightOptions(color = "white", weight = 2,
									bringToFront = TRUE)) %>%
					addLegend( "topleft",
							pal=pal,
							values=gt6_basin$basin,
							title = "Basins for mortality",
							opacity = 0.8)
			
		})



## -----------------------------------
## Datatable for dams
## -----------------------------------

observe({		
			output$gt2mortalitytable <- renderDT({
						#cat("datatable activated")
						#browser()
						basin. <- selected_basins_gt2$basin
						validate(need(length(basin.)>0, 'Select a basin'))
						repartition. <- input$gt2eelmodel
						migration. <- input$gt2eelmig
						model_missing. <- as.character(input$checkboxgt2missing)
						
						if (length(rvgt2mdam$op_id_pere)==0){							
							dt <- gt2mortalitytable(basin., repartition., migration., model_missing.,selected_dam=NULL)
						} else {
							dt <- gt2mortalitytable(basin., repartition., migration., model_missing., selected_dam=rvgt2mdam$op_id_pere)							
						}
						return(dt)						
					})			
		})




# adding a pulse marker when selected




observeEvent(input$gt2mortalitytable_rows_selected, {
			#browser()
			basin <- selected_basins_gt2$basin
			validate(need(length(basin)>0, 'Select a basin'))
			repartition <- input$gt2eelmodel
			migration <- input$gt2eelmig
			model_missing <- as.character(input$checkboxgt2missing)
			
			# get the original tables passed to DT
			ll <- get_mortouvrage_layer(basin.=basin,
					repartition.=repartition,
					migration.=migration,
					model_missing.=model_missing)	
			table_hpp <- ll$mortouvrage_layer
			
			table_hpp <- table_hpp  %>%	
					filter(!is.na(mort_rate)) %>%
					arrange(desc(potential_nb_killed)) 
			# test : row_selected <- table_hpp[1,]
			row_selected <- table_hpp[input$gt2mortalitytable_rows_selected,]
			
			proxy <- leafletProxy('gt2mortalitymap')
			if (! is.null(rvgt2mdam$op_id_pere)){
				# a dam was already selected 
				proxy %>% removeMarker(layerId = "pulsemarkerlayer") %>% 									       
						addPulseMarkers( lng = st_coordinates(row_selected)[1], 
								lat = st_coordinates(row_selected)[2], 
								layerId = "pulsemarkerlayer",          
								icon = makePulseIcon(color = greensudo,
										iconSize =  10, 
										animate = TRUE, 
										heartbeat = 3))						
			} else {				
				
				proxy %>%  									       
						addPulseMarkers( lng = st_coordinates(row_selected)[1], 
								lat = st_coordinates(row_selected)[2], 
								layerId = "pulsemarkerlayer",          
								icon = makePulseIcon(color = greensudo,
										iconSize =  10, 
										animate = TRUE, 
										heartbeat = 3))			}
			# finally set the reactive value
			rvgt2mdam$op_id_pere <- row_selected$op_id	
			
			
		})


## -----------------------------------
## Dams level results
## -----------------------------------
#

observe({		
			output$gt2turbinetable <- renderDT({
						basin. <- selected_basins_gt2$basin
						validate(need(length(basin.)>0, 'Select a basin'))
						validate(need(length(rvgt2mdam$op_id_pere)>0, "click on a dam"))
						repartition.=input$gt2eelmodel
						migration.=input$gt2eelmig
						model_missing.=as.character(input$checkboxgt2missing)
						tablemortalityturbine <- 
								gt2_envir$gt2list[[basin.]][[repartition.]][[migration.]][[model_missing.]][["tablemortalityturbine"]]
						gt2turbinetable(op_id_pere.=rvgt2mdam$op_id_pere, tablemortalityturbine)
					})			
		})



#
## reactive values
rvgt2mdam <-reactiveValues()
rvgt2mdam$op_id_pere <- vector()
#
#
observeEvent(input$gt2mortalitymap_marker_click,  {			
			basin <- selected_basins_gt2$basin
			validate(need(length(basin)>0, 'Select a basin'))
			repartition <- input$gt2eelmodel
			migration <- input$gt2eelmig
			model_missing <- as.character(input$checkboxgt2missing)
			
			# set the id in reactive value -------------------------
			rvgt2mdam$op_id_pere <- input$gt2mortalitymap_marker_click$id	
			
			# now get data
			ll <- get_mortouvrage_layer(basin.=basin,
					repartition.=repartition,
					migration.=migration,
					model_missing.=model_missing)	
			table_hpp <- ll$mortouvrage_layer
			
			table_hpp <- table_hpp  %>%	
					filter(!is.na(mort_rate)) %>%
					arrange(desc(potential_nb_killed)) 
			# test : row_selected <- table_hpp[1,]
			row_selected <- table_hpp[table_hpp$op_id==rvgt2mdam$op_id_pere,]
			
			# this is the same process as for datatable, remove and add marker
			proxy <- leafletProxy('gt2mortalitymap')
			if (! is.null(rvgt2mdam$op_id_pere)){
				# a dam was already selected 
				proxy %>% removeMarker(layerId = "pulsemarkerlayer") %>% 									       
						addPulseMarkers( lng = st_coordinates(row_selected)[1], 
								lat = st_coordinates(row_selected)[2], 
								layerId = "pulsemarkerlayer",          
								icon = makePulseIcon(color = greensudo,
										iconSize =  10, 
										animate = TRUE, 
										heartbeat = 1))						
			} else {				
				
				proxy %>%  									       
						addPulseMarkers( lng = st_coordinates(row_selected)[1], 
								lat = st_coordinates(row_selected)[2], 
								layerId = "pulsemarkerlayer",          
								icon = makePulseIcon(color = greensudo,
										iconSize =  10, 
										animate = TRUE, 
										heartbeat = 1))			}
			
		})

output$gt2plotlyflow <- renderPlotly({
			validate(need(length(rvgt2mdam$op_id_pere)>0, "click on a dam"))
			gt2mflow(op_id.=rvgt2mdam$op_id_pere)			
		})

output$gt2plotlysizeeel <- renderPlotly({
			validate(need(length(rvgt2mdam$op_id_pere)>0, "click on a dam"))
			gt2msizeeel(op_id.=rvgt2mdam$op_id_pere)			
		})

output$gt2plotlysexeel <- renderPlotly({
			validate(need(length(rvgt2mdam$op_id_pere)>0, "click on a dam"))
			gt2msexeel(op_id.=rvgt2mdam$op_id_pere)			
		})

output$gt2stationhydroreference <-renderUI({
			validate(need(length(rvgt2mdam$op_id_pere)>0, "click on a dam"))
			tt <- getdam(op_id.=rvgt2mdam$op_id_pere)
			fluidPage(
			  div("Flow extrapolation", style = "color:#92d050;font-size: 32px;", align = "center"), 
			  br(),
			HTML(
					paste(	
							"<div style = 'background-color: #EDA479; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
							paste("<p align='left'><li>", "Hydro station reference : <strong>",tt$code_hydro_station,"</strong></li><br>",
							      "<li>","at idsegment<strong>", tt$station_idsegment, "</strong></li><br>",
									"<li>","The value has been extrapolated to idsegment<strong>", tt$idsegment, "</strong></li><br>",
									"<li>","using",  tt$idsegment_source_flow ,"as flow source :<strong>",tt$idsegment_q50, "</strong></li><br>",
									#"Corresponding to a basin surface of ", tt$idsegment_surfacebvm2/10^6, " millions m2 "<br>",
									"<li>","The station Q50 (October to April) is <strong>",tt$station_q50,"m<sup>3</sup>/s</strong></li><br>",			
									"<li>","The extrapolated Q50 for the idsegment is <strong>" ,round(tt$segment_q_1004_50,2),"m<sup>3</sup>/s</strong></li></p>",
									"</div>")
					)
			)
			)
		})

output$gt2quantileflowmortality <- renderPlotly({
			basin. <- selected_basins_gt2$basin
			validate(need(length(basin.)>0, 'Select a basin'))
			validate(need(length(rvgt2mdam$op_id_pere)>0, "click on a dam"))
			repartition.=input$gt2eelmodel
			migration.=input$gt2eelmig
			model_missing.=as.character(input$checkboxgt2missing)
			tablemortalitydam <- 
					gt2_envir$gt2list[[basin.]][[repartition.]][[migration.]][[model_missing.]][["tablemortalitydam"]]		
			loc=input$gt2eelmig
			gt2flowmortality(op_id.=rvgt2mdam$op_id_pere, tablemortalitydam, loc.=loc)			
		})




# op_id_pere <- "62253ba8-fc29-47f2-822c-feae5a5403ca"
observe({
			output$gt2htmldam <- 
					renderUI({
								#browser()
								basin. <- selected_basins_gt2$basin								
								validate(need(length(basin.)>0, 'Select a basin'))
								validate(need(length(rvgt2mdam$op_id_pere)>0, "click on a dam"))								
								op_id_pere <- rvgt2mdam$op_id_pere
								thishpp <- getdam(op_id.=op_id_pere)
								dam <- gt2_envir$gt2list$datadam %>% 
										filter(op_id==op_id_pere) 
								# dam attached to this dam
								
								# dam attached to this dam
								op_list <- op_id_pere
								dams <- dam
								l0 <- 0
								l <-length(op_list)								
								while (l>l0){
									l0 <- length(op_list)
									# we take father dam in dam tables (not only HPP)
									op_list <- c(op_list,dams[!is.na(dams$op_op_id),"op_op_id"])
									op_list <- c(op_list,gt2_envir$gt2list$datadam$op_id[gt2_envir$gt2list$datadam$op_op_id%in%op_list & !is.na(gt2_envir$gt2list$datadam$op_op_id)])
									op_list <- unique(op_list)
									l <- length(op_list)
								}
								
								ouvrages_fils <- gt2_envir$gt2list$tablehppdbeel %>% 
										filter(op_op_id==op_id_pere) 
								op_list <- op_list[op_list!=op_id_pere]
								op_list <- op_list[op_list!=ouvrages_fils$op_id]
								autres_ouvrages <- gt2_envir$gt2list$datadam %>% filter(op_id %in% op_list) 
								Encoding(ouvrages_fils$hpp_name) <- "UTF-8"
								Encoding(autres_ouvrages$op_placename) <- "UTF-8"
								Encoding(thishpp$hpp_name)  <- "UTF-8"
								Encoding(thishpp$op_placename)  <- "UTF-8"
								Encoding(thishpp$author_last_update) <- "UTF-8"
								# this has been saved on Cedric Computer so always will be latin1
								ouvrages_fils$hpp_name <- stringi::stri_trans_general(ouvrages_fils$hpp_name, "latin-ascii")
								autres_ouvrages$op_placename <- stringi::stri_trans_general(autres_ouvrages$op_placename, "latin-ascii")
								
								fluidPage(
								  div("Dam level information", style = "color:#92d050;font-size: 32px;", align = "center"), 
								  br(),
								HTML(paste(
												"<div style = 'background-color: #67DBE6; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
												"<p align='left'><li> Dam:<strong>",stringi::stri_trans_general(thishpp$op_placename,"latin-ascii"),"</strong></li><br>",
												"<li>","Code:<strong>", thishpp$id_original, "</strong></li><br>",	
												"<li>","HPP:<strong>", stringi::stri_trans_general(thishpp$hpp_name, "latin-ascii"),"</strong></li><br>",
												"<li>","Code:<strong>", thishpp$hpp_id_original, "</strong></li><br>",												
												"<li>","Joined dams (hpp):<strong>", paste(apply(ouvrages_fils[,c("hpp_name","hpp_id_original")], 1, paste, collapse="-"),collapse=""), "</strong></li><br>",
												"<li>","Other joined dams:<strong>", paste(apply(autres_ouvrages[,c("op_placename", "id_original")], 1, paste, collapse="-"), collapse=""), "</strong></li><br>",
												"<li>","Dam height:<strong>", thishpp$po_obstruction_height, "m</strong></li><br>",
												"<li>","Comment on height:<strong>", paste(stringi::stri_trans_general(thishpp$author_last_update,"latin-ascii")," : ",thishpp$comment_update), "</strong></li><br>",
												"</div>")
										)
								)
							})
		})
output$gt2htmltrashrack <- 		renderUI({
			
			#browser()
			basin. <- selected_basins_gt2$basin								
			validate(need(length(basin.)>0, 'Select a basin'))
			validate(need(length(rvgt2mdam$op_id_pere)>0, "click on a dam"))								
			op_id_pere <- rvgt2mdam$op_id_pere
			thishpp <- getdam(op_id.=op_id_pere)		
			downstream_mitigation_measure <- thishpp$mitigation_measure_no_id
			downstream_mitigation_measure <- dplyr::recode(downstream_mitigation_measure,
					`282`="water intake", 
					`283`= "Fish friendly turbine",
					`284`= "Fish adapted Management")
			
			fluidPage(
			  div("Downstream migration information", style = "color:#92d050;font-size: 32px;", align = "center"), 
			  br(),
			  fluidRow(
			HTML(	
					"<div style = 'background-color: #67DBE6; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
					paste(
							"<p align='left'><li>", "HPP:<strong>", stringi::stri_trans_general(thishpp$hpp_name, "latin-ascii"),"</strong></li><br>",
							"<li>","Code:<strong>", thishpp$hpp_id_original, "</strong></li><br>",												
							"<li>","Downstream migration presence bypass:<strong>", thishpp$hpp_presence_bypass, "</strong></li><br>",
							"<li>","Downstream migration presence bar rack:<strong>",thishpp$hpp_presence_of_bar_rack,  "</strong></li><br>",
							"<li>","Bar rack space:<strong>",thishpp$hpp_bar_rack_space,  "</strong></li><br>",
							"<li>","Surface bar rack:<strong>",thishpp$hpp_surface_bar_rack,  "</strong></li><br>",
							"<li>","Inclination bar rack:<strong>",thishpp$hpp_inclination_bar_rack,  "</strong></li><br>",
							"<li>","Presence bypass on bar rack:<strong>",thishpp$hpp_presence_bypass_trashrack,  "</strong></li><br>",
							"<li>","Number of bypass on bar rack:<strong>",thishpp$hpp_nb_trashrack_bypass,"</strong></li><br>",
							"<li>","Total flow in the bypass:<strong>",thishpp$hpp_total_flow_bypass,"</strong></li><br>")
			)
			),br(),
			fluidRow(
			div("Downstream migration", style = "color:#92d050;font-size: 32px;", align = "center"), 
			br(),
			HTML(	
			  "<div style = 'background-color: #67DBE6; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
			  paste(
			    "<li>","Water depth downstream:","<strong>", thishpp$po_downs_water_depth, "</strong></li><br>",
			    "<li>","Dam Height:","<strong>", thishpp$po_obstruction_height, "m</strong></li><br>",
			    "<li>","Mitigation measure for downstream migration:","<strong>", downstream_mitigation_measure, "</strong></li><br>",				
							"</div>")				
			)
			)
			)
		})

output$gt2mcalculationcodetable <- renderDT({
			datatable(calculation_code_table,rownames=FALSE)
		})





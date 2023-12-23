# TODO: Add comment
# 
# Author: cedricbriandgithub
###############################################################################

#' basin.="Adour"; repartition.="Current";	migration.="Vilaine";	model_missing.="FALSE"
get_mortouvrage_layer <- function(
		basin.="Adour",
		repartition.="Current",
		migration.="Vilaine",
		model_missing.="FALSE"){
	
	# get maps and merge with data -----------------
	bv_layer <- gt2_envir$gt2list[[basin.]]$bv_layer	
	tablemortalityturbine <- gt2_envir$gt2list[[basin.]][[repartition.]][[migration.]][[model_missing.]][["tablemortalityturbine"]]
	tablemortalitydam <- gt2_envir$gt2list[[basin.]][[repartition.]][[migration.]][[model_missing.]][["tablemortalitydam"]]
	data <- gt2_envir$gt2list[[basin.]][[repartition.]][[migration.]][[model_missing.]][["data"]]
	tablehppdbeel <- gt2_envir$gt2list[["tablehppdbeel"]]
	stopifnot(nrow(bv_layer)==nrow(data))
	
	
	bv_layer <- inner_join(bv_layer, data, by= "idsegment") 
	
	bv_layer$mort_rate_all <- bv_layer$mort_rate
	# by putting zero to NA we reduce average mortality
	bv_layer$mort_rate_all[is.na(bv_layer$mort_rate_all )] <- 0
	bv_layer$mort_rate <- 100*bv_layer$mort_rate
	
	nb_bassin <- round(sum(bv_layer$nsilver,na.rm=TRUE))
	nb_aval_bassin <- sum(bv_layer$nsilver[is.na(bv_layer$nb_mort)],na.rm=TRUE)
	
	
	hpp_layer <-  gt2_envir$gt2list[["hpp_layer"]]
	mortouvrage_layer <- 
			left_join(hpp_layer,tablehppdbeel) %>% 
			filter(is.na(op_op_id)) %>% 
			select("op_id", "op_placename", "id_original",  "ob_id",   "po_obstruction_height", 
					"po_downs_pb", "po_downs_water_depth", "date_last_update", "author_last_update", 
					"comment_update", "mitigation_measure_no_id", 
					"hpp_id", "hpp_name", "hpp_main_grid_or_production", "hpp_presence_bypass", 
					"hpp_total_flow_bypass", "hpp_orient_flow_no_id", "hpp_presence_of_bar_rack", 
					"hpp_bar_rack_space", "hpp_surface_bar_rack", 
					"hpp_inclination_bar_rack", "hpp_presence_bypass_trashrack", "hpp_nb_trashrack_bypass",
					"hpp_turb_max_flow", "hpp_reserved_flow", "hpp_flow_trashrack_bypass", "hpp_max_power",
					"hpp_orientation_bar_rack", "hpp_id_original", "hpp_source", "googlemapscoods", 
					"idsegment", "cnfemale300450", "cnfemale450600", "cnfemale600750", "cnfemale750", 
					"cnmale150300", "cnmale300450", "cnmale450600", "cnsilver150300", "cnsilver300450", 
					"cnsilver450600", "cnsilver600750", "cnsilver750", "cnsilver", 
					"code_hydro_station", "station_idsegment", "station_q50", "station_source_flow", "station_surfacebvm2", 
					"idsegment_q50", "idsegment_source_flow", "idsegment_surfacebvm2") %>%
			inner_join(tablemortalitydam,by=c("op_id"="op_id_pere"))

	
	
	# order
	mortouvrage_layer <- mortouvrage_layer[rev(order(mortouvrage_layer$net_nb_killed,mortouvrage_layer$potential_nb_killed,na.last = FALSE)),]
	mortouvrage_layer$num <- NA
	if (sum(mortouvrage_layer$potential_nb_killed>0, na.rm=TRUE)  >10 ){ 
		mortouvrage_layer$num[1:10] <- 1:10
		mortouvrage_layer$num[mortouvrage_layer$potential_nb_killed==0 & !is.na(mortouvrage_layer$potential_nb_killed)] <- NA
	} else       					# in that case the number to write is less than 10
	{
		mortouvrage_layer$num <- 1:length(mortouvrage_layer$num)
		# set NA to non positive numbers
		mortouvrage_layer$num[mortouvrage_layer$potential_nb_killed==0 & !is.na(mortouvrage_layer$potential_nb_killed)] <- NA
	}
	Encoding(	mortouvrage_layer$op_placename) <- "UTF-8"
	mortouvrage_layer<- mortouvrage_layer %>% mutate(op_placename=stri_trans_general(op_placename, "Latin-ASCII"))
#				mortouvrage_layer$num2 <- 1:nrow(mortouvrage_layer)
#				mortouvrage_layer$num2[!is.na(mortouvrage_layer$potential_nb_killed)&mortouvrage_layer$potential_nb_killed==0] <- NA
	return(list(bv_layer=bv_layer, mortouvrage_layer=mortouvrage_layer))
}


# basin= "Adour"; repartition="Current";migration="Vilaine";model_missing="TRUE";selected_dam="62253ba8-fc29-47f2-822c-feae5a5403ca"	
gt2mortalitytable <- function(basin, repartition, migration, model_missing, selected_dam=NULL){

	ll <- get_mortouvrage_layer(basin.=basin,
			repartition.=repartition,
			migration.=migration,
			model_missing.=model_missing)	
	table_hpp <- ll$mortouvrage_layer%>% st_drop_geometry()

	mortalitytable <- table_hpp  %>%	
			select ("num","op_placename", "id_original","mort_rate","net_nb_killed", 
					"potential_nb_killed","mode") %>%
			filter(!is.na(mort_rate)) %>%
			arrange(desc(potential_nb_killed)) %>%
			DT::datatable(
					rownames=FALSE,          
					extensions = "Buttons",
					option=list(
							scroller = TRUE,
							scrollX = TRUE,
							scrollY = "500px",
							#lengthMenu=list(c(-1,5,20,50),c("All","5","20","50")),
							selection = "single", # for click event in table
							options=list(stateSave = TRUE), # for click event in table
							"pagelength"=-1,
							dom= "Blfrtip",
							buttons=list(
									list(extend="excel",
											filename = paste0(basin,"_",repartition,"_", migration,"_", model_missing,Sys.Date()))) 
					)) %>%
			DT::formatRound(columns=c('mort_rate', 'net_nb_killed','potential_nb_killed'), digits=c(2,0,0)) %>%
			formatStyle('net_nb_killed', 
					target='cell', 
					background = styleColorBar(range(table_hpp$potential_nb_killed, na.rm=T), "#95C300"),
					backgroundSize = '98% 88%',
					backgroundRepeat = 'no-repeat',
					backgroundPosition = 'center') %>%
			formatStyle('potential_nb_killed', 
					target='cell', 
					background = styleColorBar(range(table_hpp$potential_nb_killed, na.rm=T), "#DB6118"),
					backgroundSize = '98% 88%',
					backgroundRepeat = 'no-repeat',
					backgroundPosition = 'center') 
	if (!is.null(selected_dam)){
		selected_id_original <- table_hpp[table_hpp$op_id==selected_dam,"id_original"]%>%pull()
		mortalitytable <- mortalitytable %>%
				formatStyle('id_original', target = 'row', 
						backgroundColor = styleEqual(table_hpp$id_original,
								ifelse(table_hpp$id_original==selected_id_original,bluesudo,' ')))	 
				
	}
	mortalitytable
}

eel_mortality_size<-function(
		Dr,
		Q,
		N,
		H,
		QND,
		size,
		typ=c("Kaplan","Francis","Pelton","Ichtyocompatible"))
{
	# --- initial tests -----------------------------------------
	
	typ[is.na(typ)]<-"NA"
	if (! all(typ%in%c("Kaplan","Francis","Pelton","Ichtyocompatible"))) 
		warning(sprintf("typ %s not processed, should be one of 'Kaplan', 'Francis', 'Pelton', 'Ichtyocompatible'", 
						unique( typ[!typ%in%c("Kaplan","Francis","Pelton","Ichtyocompatible")])))
	QND[is.na(QND)]<-"NA"
	if (! all(QND%in%c("QND","QN","ND","NA"))) {
		warning(sprintf("QND %s not processed, should be one of 'QND','QN','ND'", 
						unique(QND[!QND%in%c("QND","QN","ND")])))
	}
	if (size>1) warning("Size >1 : size should be provided in meter")
	# --- Check types -----------------------------------------	
	M <- rep(NA,length(typ))
	indexk <- typ=="Kaplan" & !is.na(typ)
	indexf <- typ=="Francis" & !is.na(typ)
	indexp <- typ=="Pelton" & !is.na(typ)
	indexi <- typ=="Ichtyocompatible" & !is.na(typ)
	
	# --- Kaplan ------------------------------------------------
	idxQND  <-  QND=="QND"
	idxQN  <-  QND=="QN"
	idxND  <-  QND=="ND"
	if (sum(indexk&idxQND)>0) 
		M[indexk&idxQND] <- pmin(100,12.42*size^1.36*Q[indexk&idxQND]^-0.22*Dr[indexk&idxQND]^-0.10*N[indexk&idxQND]^0.49)
	if (sum(indexk&idxQN)>0) 
		M[indexk&idxQN] <- pmin(100,6.59*size^1.63*Q[indexk&idxQN]^-0.24*N[indexk&idxQN]^0.63)
	if (sum(indexk&idxND)>0) 
		M[indexk&idxND] <- pmin(100,4.67*size^1.53*Dr[indexk&idxND]^-0.48*N[indexk&idxND]^0.6)
	# ---  Francis -----------------------------------------------
	if (sum(indexf)>0)
		M[indexf]  <-  
				100*sin((pi/180)*pmin(90,-17.98 + 45.62 *  H[indexf]^0.181 * Dr[indexf]^-0.207 * size^0.224))^2
	# --- Pelton --------------------------------------------------
	if (sum(indexp)>0)
		M[indexp] <- 100
	# --- ichtyocompatible ----------------------------------------
	if (sum(indexi)>0)
		M[indexi] <- 0	
	return(M)
}

calculation_code_table <- structure(list(`type calculation` = c("Full", "Suplementary assumptions", 
						"Missing equipment flow per turbine", "Missing number of blades (Kaplan)", 
						"Missing equipement flow", "Missing diameter Kaplan (N Q)", "Missing diameter Kaplan (Q)", 
						"Missing height", "Missing diameter Francis", "Mortality calculation used", 
						"Smolt Kaplan", "Smolt & eel Francis", "Smolt Pelton and VLH", 
						"Eel Kaplan (QND)", "Eel Kaplan (QN)", "Eel Kaplan (ND)", "Eel Pelton and VLH", 
						"Average all", "grid"), code = c("1", "2", "2_1", "2_2", "2_3", 
						"2_4", "2_5", "2_6", "2_7", "3", "3_1", "3_2", "3_3", "3_4", 
						"3_5", "3_7", "3_8", "4", "5"), description = c("All data required to calculate mortalities are there", 
						"See category below", "Assumption the turbines have equal flow and turbine flow missing is replaced by hpp max turbine flow", 
						"If the number of blades is not there suppose it's 4", "Devalpomi, auto consumption mean equiment flow, other dams (connected to grid) 75% of the module. (Not used currently)", 
						"Calculation of turbine diameter (From Rotation speed and Q) Gomes and Larinier, 2008", 
						"Calculation of turbine diameter (From Q)  Gomes and Larinier, 2008", 
						"Dam_height (not present in HPP table => collected at dam level)", 
						"Diameter francis (See Briand et al., 2015)", NA, "3_1 Bosc_Larinier_2000", 
						"3_2 Larinier_Dartiguelongue_1989 or \"Larinier_Travade_2002\"", 
						"3_3 Default for Pelton or VLH", "3_4 =  QND  Eel mortalities Gomes and larinier 2008", 
						"3_5 =  QN  Eel mortalities Gomes and larinier 2008", "3_7 =  ND  Eel mortalities Gomes and larinier 2008", 
						"3_8 =  Taux de mortalite pour les Pelton ou Ichtyocompatibles", 
						"The type of turbine is not known, we use the average mortality of all types of turbines.", 
						"A grid protects the intake")), row.names = c(NA, -19L), class = c("tbl_df", 
				"tbl", "data.frame"))


# basin.="Adour"; repartition.="Current";	migration.="Vilaine";	model_missing.="FALSE"
# tablemortalityturbine <- gt2list[[basin.]][[repartition.]][[migration.]][[model_missing.]][["tablemortalityturbine"]] 
# op_id_pere. <- "978fe84f-a337-490e-b674-ad283f9522e8"
#gt2turbinetable("77246bd8-3e79-452e-89ac-de41ebac2588", tablemortalityturbine)
gt2turbinetable <-  function(op_id_pere., tablemortalityturbine){
	
	#cat(nrow(tablemortalityturbine))
	tutu <- tablemortalityturbine %>% dplyr::filter(op_id_pere==op_id_pere.) %>%
			dplyr::select(type=typ_turbine_calcul,
					Dr=turb_diameter, 
					N=turb_rotation_speed,
					H=turb_hpp_height,
					Q=turb_max_turbine_flow,
					m50cm=1,
					m70cm=1,
					m90cm=1,
					mcurrent=mortality_eel,
					assumptions=typecalca) 
	
	tutu$QND[grepl("3_4",tutu$assumptions)] <- "QND"
	tutu$QND[grepl("3_5",tutu$assumptions)] <- "QN"
	tutu$QND[grepl("3_6",tutu$assumptions)] <- "ND"
	#browser()
	tutu <- tutu %>% 
			mutate(	m50cm=round(eel_mortality_size(Dr,Q,N,H,QND,size=0.5, typ=type),2),
							m70cm=round(eel_mortality_size(Dr,Q,N,H,QND,size=0.7, typ=type),2),
							m90cm=round(eel_mortality_size(Dr,Q,N,H,QND,size=0.9, typ=type),2),
							mcurrent=round(mcurrent,2)
			) %>% dplyr::select(-QND) %>%
			DT::datatable(
					rownames=FALSE)
	tutu
}


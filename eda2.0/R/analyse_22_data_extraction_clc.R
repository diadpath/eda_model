# Données CLC avec remplacement des NA 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#Changing the distance variables into kilometers
# data=ers_full
analyse_2_km<-function(data){
#Distance from sea calculated ussing "cum_len_sea" (distance from sea at the upstream node)
	#plus the length/2 for each segments
	#en km
	data$distance_sea<-(data$cum_len_sea+data$shape_leng/2)/1000
	
	# this is to be consistent with above for the most downstream segment
	data$distance_sea[data$nextdownid=="-9999"]<-((data$shape_leng[data$nextdownid=="-9999"])/2)/1000
	
#Distance source en km
	# changement 2014 pour cohérence, on ramène à la moitié du segment.
	data$distance_source<-(data$distance_source+data$shape_leng/2)/1000
	
#Distance relative (to take into acount the transformations in km and for distance_sea)
	data$relative_distance<-data$distance_sea/(data$distance_sea+data$distance_source)
	
#Densité de drainage
	#data$drainage_density<-/
	
#cumulative nb dams relative to the distance to the sea
	data$cnbdams_dsea<-data$cs_nbdams/data$distance_sea
	
#Calculation of work)
	data$work[data$elev_mean>=0]=sqrt(data$elev_mean[data$elev_mean>=0]*data$distance_sea[data$elev_mean>=0])+data$distance_sea[data$elev_mean>=0]
	
	return(data)
}


analyse_2_clc<-function(data){
	
# remplissage des trous pour la clc (strahler=1)
	vect=c("catchment_area","art_11_13","art_14","arable_21","permcrop_22","pasture_23","hetagr_24","forest_31","natural_32_33","wetlands_4","inwat_51","marwat_52")
	vectup=paste("up_",vect,sep="")
	for (i in 1:length(vect)){
		data[data$strahler==1,vectup[i]]<-data[data$strahler==1,vect[i]]
	}
#Calcul des proportions pour la CLC avec catchment_area
	data$p_art_11_13<-data$art_11_13/data$catchment_area
	data$p_art_14<-data$art_14/data$catchment_area
	data$p_arable_21<-data$arable_21/data$catchment_area
	data$p_permcrop_22<-data$permcrop_22/data$catchment_area
	data$p_pasture_23<-data$pasture_23/data$catchment_area
	data$p_hetagr_24<-data$hetagr_24/data$catchment_area
	data$p_forest_31<-data$forest_31/data$catchment_area
	data$p_natural_32_33<-data$natural_32_33/data$catchment_area
	data$p_wetlands_4<-data$wetlands_4/data$catchment_area
	data$p_inwat_51<-data$inwat_51/data$catchment_area
	data$p_marwat_52<-data$marwat_52/data$catchment_area
	
	data$p_urban<-data$p_art_11_13+data$p_art_14
	data$p_agricultural<-data$p_arable_21+data$p_permcrop_22+data$p_hetagr_24
	data$p_no_impact<-data$p_forest_31+data$p_natural_32_33+data$p_pasture_23
#data$p_pasture<- not changed
	data$p_wet<-data$p_wetlands_4+data$p_inwat_51+data$p_marwat_52
	
	
	data$p_up_art_11_13<-data$up_art_11_13/data$up_catchment_area
	data$p_up_art_14<-data$up_art_14/data$up_catchment_area
	data$p_up_arable_21<-data$up_arable_21/data$up_catchment_area
	data$p_up_permcrop_22<-data$up_permcrop_22/data$up_catchment_area
	data$p_up_pasture_23<-data$up_pasture_23/data$up_catchment_area
	data$p_up_hetagr_24<-data$up_hetagr_24/data$up_catchment_area
	data$p_up_forest_31<-data$up_forest_31/data$up_catchment_area
	data$p_up_natural_32_33<-data$up_natural_32_33/data$up_catchment_area
	data$p_up_wetlands_4<-data$up_wetlands_4/data$up_catchment_area
	data$p_up_inwat_51<-data$up_inwat_51/data$up_catchment_area
	data$p_up_marwat_52<-data$up_marwat_52/data$up_catchment_area
	
	data$p_up_urban<-data$p_up_art_11_13+data$p_up_art_14
	data$p_up_agricultural<-data$p_up_arable_21+data$p_up_permcrop_22+data$p_up_hetagr_24
	data$p_up_no_impact<-data$p_up_forest_31+data$p_up_natural_32_33+data$p_up_pasture_23+data$p_up_wetlands_4+data$p_up_inwat_51+data$p_up_marwat_52
	data$p_up_wet<-data$p_up_wetlands_4+data$p_up_inwat_51+data$p_up_marwat_52
# adding the area from the catchment to the upstream catchment 
# where the strahler order is one (it was not calculated)
	
#Nouvelle variable regroupant no_impact et wet et qui correspond à up_no_impact
	data$p_unimpact<-data$p_no_impact+data$p_wet
	
#Calcul des surfaces de la CLC
	data$SurfCLC<-data$art_11_13+data$art_14+data$arable_21+data$permcrop_22+data$pasture_23+
			data$hetagr_24+data$forest_31+data$natural_32_33+data$wetlands_4+data$inwat_51+data$marwat_52
	data$SurfCLCup<-data$up_art_11_13+data$up_art_14+data$up_arable_21+data$up_permcrop_22+data$up_pasture_23+
			data$up_hetagr_24+data$up_forest_31+data$up_natural_32_33+data$up_wetlands_4+data$up_inwat_51+data$up_marwat_52
	
	data$Surf_agricultural<-data$arable_21+data$permcrop_22+data$hetagr_24
	data$Surf_urban<-data$art_11_13+data$art_14
	data$Surf_no_impact<-data$pasture_23+data$forest_31+data$natural_32_33
	data_Surf_wet<-data$wetlands_4+data$inwat_51+data$marwat_52
	data$Surf_unimpact<-data$art_11_13+data$art_14+data$arable_21+data$permcrop_22+data$pasture_23+
			data$hetagr_24+data$forest_31+data$natural_32_33+data$wetlands_4+data$inwat_51+data$marwat_52
	data$pSum<-data$p_art_11_13+data$p_art_14+data$p_arable_21+data$p_permcrop_22+
			data$p_hetagr_24+data$p_forest_31+data$p_natural_32_33+data$p_pasture_23+
			data$p_wetlands_4+data$p_inwat_51+data$p_marwat_52
#Calcul d'incertitude entre la valeur exacte (CLC) et la valeur approchée (catchment) 
	data$IncCLCcatch<-(data$SurfCLC-data$catchment_area)/data$SurfCLC
	return(data)
}

#ers<-analyse_2_clc(data=ers)
#ers_full<-analyse_2_clc(data=ers_full)
#ccm<-analyse_2_clc(ccm)


analyse_2_clc_surfaceCLC<-function(data){
	
# remplissage des trous pour la clc (strahler=1)
	vect=c("catchment_area","art_11_13","art_14","arable_21","permcrop_22","pasture_23","hetagr_24","forest_31","natural_32_33","wetlands_4","inwat_51","marwat_52")
	vectup=paste("up_",vect,sep="")
	for (i in 1:length(vect)){
		data[data$strahler==1,vectup[i]]<-data[data$strahler==1,vect[i]]
	}
	
#Calculation of CLC surfaces
	data$SurfCLC<-data$art_11_13+data$art_14+data$arable_21+data$permcrop_22+data$pasture_23+
			data$hetagr_24+data$forest_31+data$natural_32_33+data$wetlands_4+data$inwat_51+data$marwat_52
	data$SurfCLCup<-data$up_art_11_13+data$up_art_14+data$up_arable_21+data$up_permcrop_22+data$up_pasture_23+
			data$up_hetagr_24+data$up_forest_31+data$up_natural_32_33+data$up_wetlands_4+data$up_inwat_51+data$up_marwat_52
	
	data$Surf_agricultural<-data$arable_21+data$permcrop_22+data$hetagr_24
	data$Surf_urban<-data$art_11_13+data$art_14
	data$Surf_no_impact<-data$pasture_23+data$forest_31+data$natural_32_33
	data_Surf_wet<-data$wetlands_4+data$inwat_51+data$marwat_52
	data$Surf_unimpact<-data$art_11_13+data$art_14+data$arable_21+data$permcrop_22+data$pasture_23+
			data$hetagr_24+data$forest_31+data$natural_32_33+data$wetlands_4+data$inwat_51+data$marwat_52
	
#Calcul des proportions pour la CLC avec la surface de la CLC
	data$p_art_11_13<-data$art_11_13/data$SurfCLC
	data$p_art_14<-data$art_14/data$SurfCLC
	data$p_arable_21<-data$arable_21/data$SurfCLC
	data$p_permcrop_22<-data$permcrop_22/data$SurfCLC
	data$p_pasture_23<-data$pasture_23/data$SurfCLC
	data$p_hetagr_24<-data$hetagr_24/data$SurfCLC
	data$p_forest_31<-data$forest_31/data$SurfCLC
	data$p_natural_32_33<-data$natural_32_33/data$SurfCLC
	data$p_wetlands_4<-data$wetlands_4/data$SurfCLC
	data$p_inwat_51<-data$inwat_51/data$SurfCLC
	data$p_marwat_52<-data$marwat_52/data$SurfCLC
	
	data$p_urban<-data$p_art_11_13+data$p_art_14
	data$p_agricultural<-data$p_arable_21+data$p_permcrop_22+data$p_hetagr_24
	data$p_no_impact<-data$p_forest_31+data$p_natural_32_33+data$p_pasture_23
#data$p_pasture<- not changed
	data$p_wet<-data$p_wetlands_4+data$p_inwat_51+data$p_marwat_52
	
	
	data$p_up_art_11_13<-data$up_art_11_13/data$SurfCLCup
	data$p_up_art_14<-data$up_art_14/data$SurfCLCup
	data$p_up_arable_21<-data$up_arable_21/data$SurfCLCup
	data$p_up_permcrop_22<-data$up_permcrop_22/data$SurfCLCup
	data$p_up_pasture_23<-data$up_pasture_23/data$SurfCLCup
	data$p_up_hetagr_24<-data$up_hetagr_24/data$SurfCLCup
	data$p_up_forest_31<-data$up_forest_31/data$SurfCLCup
	data$p_up_natural_32_33<-data$up_natural_32_33/data$SurfCLCup
	data$p_up_wetlands_4<-data$up_wetlands_4/data$SurfCLCup
	data$p_up_inwat_51<-data$up_inwat_51/data$SurfCLCup
	data$p_up_marwat_52<-data$up_marwat_52/data$SurfCLCup
	
	data$p_up_urban<-data$p_up_art_11_13+data$p_up_art_14
	data$p_up_agricultural<-data$p_up_arable_21+data$p_up_permcrop_22+data$p_up_hetagr_24
	data$p_up_no_impact<-data$p_up_forest_31+data$p_up_natural_32_33+data$p_up_pasture_23+data$p_up_wetlands_4+data$p_up_inwat_51+data$p_up_marwat_52
	data$p_up_wet<-data$p_up_wetlands_4+data$p_up_inwat_51+data$p_up_marwat_52
# adding the area from the catchment to the upstream catchment 
# where the strahler order is one (it was not calculated)
	
#Nouvelle variable regroupant no_impact et wet et qui correspond à up_no_impact
	data$p_unimpact<-data$p_no_impact+data$p_wet
	
	data$pSum<-data$p_art_11_13+data$p_art_14+data$p_arable_21+data$p_permcrop_22+
			data$p_hetagr_24+data$p_forest_31+data$p_natural_32_33+data$p_pasture_23+
			data$p_wetlands_4+data$p_inwat_51+data$p_marwat_52
#Calcul d'incertitude entre la valeur exacte (CLC) et la valeur approchée (catchment) 
	data$IncCLCcatch<-(data$SurfCLC-data$catchment_area)/data$SurfCLC
	return(data)
}

#Geology - to calculate the percentage
analyse_2_geology<-function(data){
	data$p_non_calc_surf<-data$non_calc_surf/(data$non_calc_surf+data$very_calc_surf+data$mod_calc_surf)
	data$p_very_calc_surf<-data$very_calc_surf/(data$non_calc_surf+data$very_calc_surf+data$mod_calc_surf)
	data$p_mod_calc_surf<-data$mod_calc_surf/(data$non_calc_surf+data$very_calc_surf+data$mod_calc_surf)
	return(data)
}


if (secteur!="Meuse"){
	analyse_2_emu<-function(data,join_emu_wso){
# two problem
# first the layer joining wso and emu is missing 3 wso_id which correspond
# to 11 lines in the ccm dataframe.
# we use a subset from the ccm where these lines are missing (as there wont be any emu_name_short for those lines)
#second the join_emu_wso has some repeated lines I don(t know why) . So we remove them before the joining.
		rep<-indrepeated(join_emu_wso$wso_id) # 4 lines
		join_emu_wso<-join_emu_wso[-rep,]
		indexwithemu<-(data$wso_id%in%join_emu_wso$wso_id)
		sum(!indexwithemu)
		data<-merge(data,join_emu_wso[,c(1,3,4,5)],all.x=TRUE,all.y=FALSE)
		#data$emu_name_short[data$emu_name_short=="GB_Neag"]<-"IE_East"
		data$emu_name_short<-as.factor(data$emu_name_short)
		return(data)
	}
}	else {
	analyse_2_emu<-function(data,join_emu_wso1){	
# two problem
# data<-ers_full/ ers_full<-data /data<-ccm  ccm<-data
# first the layer joining wso and emu is missing 3 wso_id which correspond
# to 11 lines in the ccm dataframe.
# we use a subset from the ccm where these lines are missing (as there wont be any emu_name_short for those lines)
#second the join_emu_wso has some repeated lines I don(t know why) . So we remove them before the joining.
		rep<-duplicated(join_emu_wso1$wso1_id) # 4 lines
		sum(rep)
		join_emu_wso1<-join_emu_wso1[!rep,]
		indexwithemu<-data$wso1_id%in%join_emu_wso1$wso1_id
		sum(!indexwithemu)
		data<-merge(data,join_emu_wso1,by="wso1_id",all.x=TRUE,all.y=FALSE)
		#data$emu_name_short[data$emu_name_short=="GB_Neag"]<-"IE_East"
		return(data)
	}
}


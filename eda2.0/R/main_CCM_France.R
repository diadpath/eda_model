# Fichier de chargement et de calcul de la couche CCM
# Etat = fonctionnel
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand, Céline Jouanin
###############################################################################

#setwd("C:/Documents and Settings/cedric/Mes documents/Migrateur/programmes/workspace3.5/EDA")
source("EDACCM/init.r")
#########################"
# chargement des données
############################
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="France")
ccm<-loaddb(ccm)
roeccm<-new("BaseEdaCCMriversegmentsROE",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="France",
		joinschema="geobs2010",
		jointable="roe_ccm_500_final_gid",
		traveled_segments=vector())
roeccm<-loaddb(roeccm)
#########################"
# Calcul des distances à la mer
############################
roeccm1<-distance_sea_fromnodes(roeccm)
#roeccm1@data$cum_len_sea
#roeccm2<-distance_sea(roeccm)
# creation d'une vue franceriversegments
# cette vue ne contient que les gid selectionnés sur la France par la requète where
# essai sur une partie des vecteurs parcourus (vue v1 a regarder dans Qgis)
#viewvector(ccm,vecteurid=ccm@traveled_segments[1:1000],viewname="v1")
# j'essaie de vérifier que les distances mer sont équivalentes à celles dans rivernodes
#save(ccm,file="EDACCM/ccm.Rdata") load(file="EDACCM/ccm.Rdata")
import_column(roeccm1,newcolumn="cum_len_sea",newcolumntype="numeric",display=TRUE)
# Time difference of 4.273433 mins
#import_column(ccm,newcolumn="cum_len_sea",newcolumntype="numeric",display=FALSE)
# Time difference of 3.7164 mins => on gagne un  peu en affichant pas

#########################"
# Calcul des impacts des barrages
############################
roeccm<-cumulated_dam_impact(roeccm)
col=colnames(roeccm@dataroe)[ colnames(roeccm@dataroe)!="gid"]
stopifnot(all(roeccm@data[,"gid"]==roeccm@dataroe[,"gid"]))
roeccm@data[,col]<-roeccm@dataroe[,col]
import_columns(roeccm,columns=col,display=TRUE)
#########################"
# Calcul des impacts des barrages (bug BRETAGNE)
#######################################
# 27/11/2010
# the insert command require that columns are given in the requests otherwise they are put in random order;
# Therefore dams in the Vilaine Basin reinserted by hand have had wrong height. This is now corrected
roeccm<-new("BaseEdaCCMriversegmentsROE",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="Artois-Picardie",
		joinschema="geobs2010",
		jointable="roe_ccm_500_final",
		traveled_segments=vector())
roeccm<-loaddb(roeccm)
roeccm<-cumulated_dam_impact(roeccm)
col=colnames(roeccm@dataroe)[ colnames(roeccm@dataroe)!="gid"]
stopifnot(all(roeccm@data[,"gid"]==roeccm@dataroe[,"gid"]))
roeccm@data[,col]<-roeccm@dataroe[,col]
import_columns(roeccm,columns=col,display=TRUE)
############################

#########################"
# Calcul des temperatures
############################
# you have to run temperatures first
tmp<-new("BaseEdaCCMriversegmentstemp",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="France",
		joinschema="temperature",
		jointable="tmp_ccm",
		traveled_segments=vector())
tmp<-loaddb(tmp,silent=FALSE)
# the following will check that the column can be passed safely from datatemp -coming from tmp_ccm- to 
# data coming from riversegments
tmp<-pass_joined_column(tmp,newcolnames=c("winter","summer"))
# importing the column to the riversegments table
import_column(tmp,"winter",newcolumntype="numeric",display=TRUE)
import_column(tmp,"summer",newcolumntype="numeric",display=FALSE)#########################"
# the winter and summer temperatures per year will not be integrated, they remain in the joined table



#############################
# Calcul des % clc
############################
clc<-new("BaseEdaCCMriversegmentsclc",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="France",
		joinschema="clc",
		jointable="surf_area_final",
		traveled_segments=vector())
clc<-loaddb(clc,silent=FALSE)
upstream_area(clc,silent=TRUE,from=60000,to=67540)
# some bits of additional work
missing_ids=read.table(paste(datawd,"/dataEDAccm/id_manquants.csv",sep=""),sep=";",header=TRUE)
# here I just pass a vector of gids
upstream_area(clc,silent=FALSE,vect=missing_ids$gid)
#.. useless those have not been calculated anyway
###############################################################################
# Réintégration des données clc au niveau du primary catchment
##################################################################################
clc<-new("BaseEdaCCMriversegmentsclc",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="France",
		joinschema="clc",
		jointable="surf_area_final",
		traveled_segments=vector())
clc<-loaddb(clc,silent=FALSE)
clc<-pass_joined_column(clc,newcolnames=c("catchment_area",
				"artificial_surfaces_11_13",
				"artificial_vegetated_14",
				"arable_land_21",
				"permanent_crops_22",
				"pastures_23",
				"heterogeneous_agricultural_24",
				"forest_31",
				"natural_32_33",
				"wetlands_4",
				"inland_waterbodies_51",
				"marine_water_52"))
the_col=c("catchment_area",
		"artificial_surfaces_11_13",
		"artificial_vegetated_14",
		"arable_land_21",
		"permanent_crops_22",
		"pastures_23",
		"heterogeneous_agricultural_24",
		"forest_31",
		"natural_32_33",
		"wetlands_4",
		"inland_waterbodies_51",
		"marine_water_52")
for(i in 1:length(the_col)){
	import_column(clc,the_col[i],newcolumntype="numeric",display=TRUE)
}
#########################"
# Calcul des distances à la source
############################
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="France")
ccm<-loaddb(ccm)
#distance_source(ccm,silent=TRUE,from=1,to=10)
distance_source(ccm,silent=TRUE,from=160829)

#########################"
# chargement des données
############################
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="France")
ccm<-loaddb(ccm)
ccm1<-stream_order(ccm,silent=FALSE) # calculates shreeve stream order
import_column(ccm1,newcolumn="shree",newcolumntype="numeric",display=FALSE)

ccm2<-bassin_area(ccm,silent=FALSE)
#vérification : ccm2@data[ccm2@data$wso_id=="304532",c("wso_id","wso1_id","catchment_area","up_catchment_area","up_area")]
import_column(ccm2,newcolumn="up_area",newcolumntype="numeric",display=FALSE)

#A voir pour l'import des données UGA
#import_column(ccm,newcolumn="uga",newcolumntype="numeric",display=FALSE)

#Ajout d'autre variables
#Calcul du rang de Sheidegger -- ALTER TABLE ccm21.riversegments ADD COLUMN scheid numeric
ccm@data$scheid<-ccm@data$shree*2
#Calcul des distances relatives -- ALTER TABLE ccm21.riversegments ADD COLUMN distance_relative numeric
ccm@data$distance_relative<-ccm@data$cum_len_sea/(ccm@data$cum_len_sea+ccm@data$distance_source)  
import_column(ccm,newcolumn="scheid",newcolumntype="numeric",display=FALSE)
import_column(ccm,newcolumn="distance_relative",newcolumntype="numeric",display=FALSE)

ccm<-loaddb_all(ccm)
ccm@data$c_area<-ccm@data$area/1000000
import_column(ccm,newcolumn="c_area",newcolumntype="numeric",display=FALSE)
import_column(ccm,newcolumn="temp_mean",newcolumntype="numeric",display=FALSE)
import_column(ccm,newcolumn="rain_mean",newcolumntype="numeric",display=FALSE)
import_column(ccm,newcolumn="slope_mean",newcolumntype="numeric",display=FALSE)
import_column(ccm,newcolumn="elev_mean",newcolumntype="numeric",display=FALSE)

#############################################
######################################
# Final data building
#####################################
##############################################
#-----------------------------------------
# Loading data for the riversegments
#------------------------------------------
source("EDACCM/init.r")
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="France")
# the following query will take at least 3 minutes for france... Be patient...
# the geometries of the riversegments are not imported in R.
ccm<-loaddb_all(ccm)

#Sauvegarde des données pour avoir l'ensemble des river segments de la CCM pour la France
save(ccm,file=paste(datawd,"/dataEDAccm/ccm.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ccm.RData",sep=""))

#-----------------------------------------
# loading electrofishing results
#-----------------------------------------------
# chargement de BDMAP et mise en forme maintenant reporté dans traitement oracle.R
#load(paste(datawd,"/dataEDAcommun/t_densite_final18-mai-2010.Rdata",sep=""))
#load(paste(datawd,"/dataEDAcommun/t_densite_final02-septembre-2010.Rdata",sep=""))
load(paste(datawd,"/dataEDAcommun/t_densite_final04-novembre-2010_1.Rdata",sep=""))
# jointure entre la ccm et les peches...
# creation d'une classe permettant d'aller chercher la table de jointure
bd_map<-new("BaseEdaCCMriversegmentsbdmap",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="France",
		joinschema="bd_map",
		jointable="bdmap_ccm_gid",
		traveled_segments=vector())
bd_map<-loaddb(bd_map)
# inserting data for riversegments manually
bd_map@data<-ccm@data
bd_map@databdmap<-merge(bd_map@data,bd_map@databdmap,by="gid")
# to buid the model we only keep the riversegments with an electrofishing station
bd_map@databdmap<-bd_map@databdmap[!is.na(bd_map@databdmap$st_codecsp),]
bd_map@databdmap=merge(bd_map@databdmap,t_densite_final,by="st_codecsp") # 21716 lines
# All electrofished riversegments
ers_full=bd_map@databdmap
# adding the area from the catchment to the upstream catchment 
# where the strahler order is one (it was not calculated)
#vect=c("catchment_area","art_11_13","art_14","arable_21","permcrop_22","pasture_23","hetagr_24","forest_31","natural_32_33","wetlands_4","inwat_51","marwat_52")
#vectup=paste("up_",vect,sep="")
#for (i in 1:length(vect)){
#	ers_full[ers_full$strahler==1,vectup[i]]<-ers_full[ers_full$strahler==1,vect[i]]
#}

save(ers_full,file=paste(datawd,"/dataEDAccm/ers_full3.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers_full3.RData",sep=""))
#pour s'assurer que le code CSP est bien en character
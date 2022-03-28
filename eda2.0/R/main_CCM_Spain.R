# Fichier de chargement et de calcul de la couche CCM
# Etat = fonctionnel
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################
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
		zonegeo="Spain_Atl")
ccm<-loaddb(ccm)# 58585 lines
#########################"
# Calcul des distances à la mer
############################
ccm1<-distance_sea_fromnodes(ccm)
import_column(ccm1,newcolumn="cum_len_sea",newcolumntype="numeric",display=TRUE)
#########################"
# Calcul dams
############################
roeccm<-new("BaseEdaCCMriversegmentsROE",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="Spain_Atl",
		joinschema="oria",
		jointable="obstacles_ccm_500",
		traveled_segments=vector())
roeccm<-loaddb(roeccm)
roeccm<-cumulated_dam_impact(roeccm)
col=colnames(roeccm@dataroe)[colnames(roeccm@dataroe)!="gid"]
stopifnot(all(roeccm@data[,"gid"]==roeccm@dataroe[,"gid"]))
roeccm@data[,col]<-roeccm@dataroe[,col]
# on a chargé les riversegments sur l'espagne et il n'y a eu de calculs sur aucun
# donc on peut supprimer les NA dans riversegments
#sbp "sum_barheight_percatchment"
sbp<-tapply(roeccm@data$c_height,roeccm@data$wso_id,sum)
# bwd =basins without dams
(bwd=names(sbp[sbp==0]))
# retrieving basins without data
roeccm@data<-roeccm@data[!(roeccm@data$wso_id%in%as.numeric(bwd)),]
print(nrow(roeccm@data))
import_columns(roeccm,columns=col,display=TRUE) # 9s

#############################
# Calcul des % clc
############################
clc<-new("BaseEdaCCMriversegmentsclc",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="Spain_Atl",
		joinschema="clc",
		jointable="surf_area_final_spain",
		traveled_segments=vector())
clc<-loaddb(clc,silent=FALSE)
# this will be written in riversegments
upstream_area(clc,silent=TRUE,from=4820,to=10000)
upstream_area(clc,silent=TRUE,from=10001,to=20000)
upstream_area(clc,silent=TRUE,from=20001,to=30000)
upstream_area(clc,silent=TRUE,from=30001,to=40000)
upstream_area(clc,silent=TRUE,from=40001,to=50000)
upstream_area(clc,silent=TRUE,from=50001,to=58585)
###############################################################################
# Réintégration des données clc au niveau du primary catchment
##################################################################################
clc<-new("BaseEdaCCMriversegmentsclc",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="Spain_Atl",
		joinschema="clc",
		jointable="surf_area_final_spain",
		traveled_segments=vector())
clc<-loaddb(clc,silent=FALSE)
# this will be written in riversegments as well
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
	import_column(clc,the_col[i],newcolumntype="numeric",display=TRUE,askbeforeforefill=FALSE)
	# the argument askbeforeforefill=FALSE cause the column to be filled but not dropped before filling
}

#########################"
# Calcul des distances à la source
############################
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="Spain_Atl")
ccm<-loaddb(ccm)
#distance_source(ccm,silent=TRUE,from=1,to=nrow(data))
distance_source(ccm,silent=TRUE,from=1)
distance_source(ccm,silent=TRUE,from=56250)
#########################"
# chargement des données
############################
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="Spain_Atl")
ccm<-loaddb(ccm)
ccm1<-stream_order(ccm,silent=FALSE) # calculates shreeve stream order
#Valider puis valider
import_column(ccm1,newcolumn="shree",newcolumntype="numeric",display=FALSE)

ccm2<-bassin_area(ccm,silent=FALSE)
#save(ccm2,file=paste(datawd,"/dataEDAccm/ccm2_spain.RData",sep=""))
#load(file=paste(datawd,"/dataEDAccm/ccm2_spain.RData",sep=""))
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
		zonegeo="Basque")
# the following query will take at least 3 minutes for france... Be patient...
# the geometries of the riversegments are not imported in R.
ccm<-loaddb_all(ccm)

#Sauvegarde des données pour avoir l'ensemble des river segments de la CCM pour l'espagne
save(ccm,file=paste(datawd,"/dataEDAccm/ccm_spain.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ccm_spain.RData",sep=""))

#-----------------------------------------
# loading electrofishing results
#-----------------------------------------------
dbeel<-new("BaseEdaCCMriversegmentsdbeel",
		baseODBC="baseODBCdbeel",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="Basque",
		joinschema="oria",
		jointable="oria_ccm_500",
		dataprovider="Esti Diaz", # permits selection of SPAIN in the view
		namesourcedatadbeel="oria.stationdbeel", # table containing stations identifier not present in the dbeel.observation_places table
		namestid="st_id", # name of the primary key in the original station table (i.e. the daughter table namesourcedatadbeel)
		viewoperation="dbeel.view_electrofishing")
dbeel<-loaddb(dbeel)
save(dbeel,file=paste(datawd,"/dataEDAccm/dbeel_spain.RData",sep=""))
# 88 electrofishing stations.
# inserting data for riversegments manually
dbeel@data<-ccm@data
dbeel<-calculatedensities(dbeel)
# in practise we join ccm<gid>jointable<st_id>sourcedatadbeel<op_id>view_electrofishing
dbeel@datajoindbeel<-merge(dbeel@datajoindbeel,dbeel@data,by="gid")
dbeel@datajoindbeel<-merge(dbeel@datajoindbeel,dbeel@sourcedatadbeel,by="st_id")
dbeel@datadbeel<-merge(dbeel@datajoindbeel,dbeel@datadbeel,by="op_id")
names(dbeel@datadbeel)[names(dbeel@datadbeel)=="wso1_id.x"]<-"wso1_id"
dbeel@datadbeel<-dbeel@datadbeel[,-match("wso1_id.y",names(dbeel@datadbeel))]
ers_full<-dbeel@datadbeel
# correction des nbpas
# on accorde le bénéfice du doute aux densités nulles, si elles sont nulles et NA dans nbp1 le nombre de passage est 2
	ers_full$ef_nbpas[is.na(ers_full$nbp1)&ers_full$totalnumber==0&is.na(ers_full$ef_nbpas)]<-2  
	ers_full$ef_nbpas[!is.na(ers_full$nbp1)&is.na(ers_full$nbp2)&is.na(ers_full$ef_nbpas)]<-1  # aucun remplacement
	ers_full$ef_nbpas[!is.na(ers_full$nbp1)&!is.na(ers_full$nbp2)&is.na(ers_full$nbp3)&is.na(ers_full$ef_nbpas)]<-2 # aucun remplacement
# notre calcul des densités n'est pas toujours faisable...	
# si on a des densités et on a NA pour p1 on remplace par leurs densités
	ers_full$d[is.na(ers_full$nbp1)&!is.na(ers_full$density)&ers_full$ef_nbpas==2&!is.na(ers_full$ef_nbpas)]<-ers_full$density[is.na(ers_full$nbp1)&!is.na(ers_full$density)&ers_full$ef_nbpas==2&!is.na(ers_full$ef_nbpas)]/10000
	ers_full$d[is.na(ers_full$ef_nbpas)]
# il y a un problème d'incohérence entre densités et nombres. toutes les densités nulles pour lesquelles j'ai un nombre <-NA
ers_full$d[ers_full$d==0&ers_full$totalnumber>0&!is.na(ers_full$d)]<-NA
save(ers_full,file=paste(datawd,"/dataEDAccm/ers_full_oria.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers_full_oria.RData",sep=""))


#Load the table riversegments_basquebasins
source("EDACCM/init.r")
basquebasins=new("BaseEda",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments_basquebasins",
		prkey="wso1_id")
basquebasins<-loaddb(basquebasins)
save(basquebasins,file=paste(datawd,"/dataEDAccm/basquebasins.RData",sep=""))



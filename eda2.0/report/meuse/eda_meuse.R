### R code from vignette source 'eda_meuse.Rnw'
### Encoding: ISO8859-1

###################################################
### code chunk number 1: init
###################################################
#rm(list=ls(all=TRUE)) # nettoyage complet
# pour charger le init au début

getUsername <- function(){
	name <- Sys.info()[["user"]]
	return(name)
}
rivernetwork<-"CCM" 
secteur<-"Meuse"
ccmMeuseSize<-"Meuse_Fr_Be" # "Meuse_entiere"
if(getUsername() == 'cedric.briand') 	setwd("C:/Users/cedric.briand/Documents/workspace/EDA/")
if(getUsername() == 'user') setwd("C:/Users/user/workspace/trunk/")
source("EDACCM/init.r") # réinitialise tout
#citation("RPostgreSQL")
graphics.off() 
require(sqldf)
require(RPostgreSQL)
require(stacomirtools)
require(stringr)
require('Hmisc')
require(graphics)
library(RColorBrewer)
library(plyr)
require(ggplot2)
require(reshape2)
library(gam)
library(stringr)
library(ggplot2)
library(car)

if(getUsername() == 'cedric.briand')
{
	options(sqldf.RPostgreSQL.user = "postgres", 
			sqldf.RPostgreSQL.password = passworddistant,
			sqldf.RPostgreSQL.dbname = "eda2",
			sqldf.RPostgreSQL.host = "1.100.1.6",# w3.eptb-vilaine.fr 1.100.1.6
			sqldf.RPostgreSQL.port = 5432)
	t<-tryCatch(sqldf("select gid from ccm21.riversegments limit 1"),error=function(e) e)
	is_simple_error <- function(x) inherits(x, "simpleError")
	if (is_simple_error(t)){
		cat("database call using 1.100.1.6 failed, trying remote access")
		options(sqldf.RPostgreSQL.user = "postgres", 
				sqldf.RPostgreSQL.password = passworddistant,
				sqldf.RPostgreSQL.dbname = "eda2",
				sqldf.RPostgreSQL.host = "w3.eptb-vilaine.fr", 
				sqldf.RPostgreSQL.port = 5432)
		t<-tryCatch(sqldf("select gid from ccm21.riversegments limit 1"),error=function(e) e)
		if (is_simple_error(t)) warning("distant call using w3.eptb-vilaine.fr failed, check connection to the database")
		
	}
	prod_saumon<-"ouvragelb"
	bd_saumon<-"ouvragelb"
	setwd("C:/Users/cedric.briand/Documents/workspace/EDA/sweave")
	ddatawd<-"C:/Users/cedric.briand/Documents/workspace/EDA/sweave/data"
	shpwd<-str_c(datawd,"/dataEDAccm/shape/")
	imgwd<-"C:/Users/cedric.briand/Documents/workspace/EDA/sweave/images/"
	edawd="C:/Users/cedric.briand/Documents/workspace/EDA/"
}
if(getUsername() == 'user')
{
	options(sqldf.RPostgreSQL.user = "postgres", 
			sqldf.RPostgreSQL.password = passworddistant,
			sqldf.RPostgreSQL.dbname = "eda2",
			sqldf.RPostgreSQL.host = "1.100.1.6",# 109.2.236.82 ou 1.100.1.6
			sqldf.RPostgreSQL.port = 5432)
	t<-tryCatch(sqldf("select gid from ccm21.riversegments limit 1"),error=function(e) e)
	is_simple_error <- function(x) inherits(x, "simpleError")
	if (is_simple_error(t)){
		cat("database call using 1.100.1.6 failed, trying remote access")
		options(sqldf.RPostgreSQL.user = "postgres", 
				sqldf.RPostgreSQL.password = passworddistant,
				sqldf.RPostgreSQL.dbname = "eda2",
				sqldf.RPostgreSQL.host = "w3.eptb-vilaine.fr", 
				sqldf.RPostgreSQL.port = 5432)
		t<-tryCatch(sqldf("select gid from ccm21.riversegments limit 1"),error=function(e) e)
		if (is_simple_error(t)) stop("distant call using w3.eptb-vilaine.fr failed, check connection to the database")		
	}
	setwd("C:/Users/user/workspace/trunk/sweave")
	datawd<-"C:/Users/user/workspace/EDAdata"
	ddatawd<-"C:/Users/user/workspace/trunk/sweave/data"
	shpwd<-str_c(datawd,"/dataEDAccm/shape/")
	imgwd<-"C:/Users/user/workspace/trunk/sweave/images/"
	edawd="C:/Users/user/workspace/trunk/"
}
sanitizeLatexS <- function(str) {
	gsub('([#$%&~_\\^\\\\{}])', '\\\\\\\\\\1', str, perl = TRUE);
}
sn <- function(x,scientific=FALSE,digits=0)
{
	if (class(x)=="character") {                
		warning("sn appliqué a un character")
		return(x)
	}
	if (length(x)==0) {                
		warning("sn length 0")
		return("???")
	}
	if (x==0) return("0")
	ord <- floor(log(abs(x),10))
	if (scientific==FALSE&ord<9){
		if (digits==0) {
			digits=max(1,ord) # digits must be >0
			nsmall=0
		}else {
			nsmall=digits
		}
		x<-format(x,big.mark="~",small.mark="~",digits=digits,nsmall=nsmall)
		return(str_c("$",as.character(x),"$"))                
	} else {
		x <- x / 10^ord
		if (!missing(digits)) x <- format(x,digits=digits)
		if (ord==0) return(as.character(x))
		return(str_c("$",x,"\\\\times 10^{",ord,"}$"))
	}
}
wd<-getwd()



###################################################
### code chunk number 2: main_CCM_Meuse (eval = FALSE)
###################################################
## #############################################
## ######################################
## # Final data building
## #####################################
## ##############################################
## #-----------------------------------------
## # Loading data for the riversegments
## #------------------------------------------
## ccm=new("BaseEdaCCMriversegments",
## 		baseODBC="baseODBCccm",
## 		schema="ccm21",
## 		table="riversegments",
## 		prkey="wso1_id",
## 		zonegeo="Meuse")
## 
## # the following query will take at least 3 minutes for france... Be patient...
## # the geometries of the riversegments are not imported in R.
## ccm<-loaddb_all(ccm) 
## nrow(ccm@data) # 4238
## ccm@data<-ccm@data[duplicated(ccm@data$wso1_id)==FALSE,]
## nrow(ccm@data)
## 
## #------------------------------------------------------------------
## #Sauvegarde de la CCM: 
## #------------------------------------------------------------------
## 
## # Si on a des données de pêches de la hollande et de l'Allemagne, prendre:
## if (ccmMeuseSize=="Meuse_entiere"){
## 	save(ccm,file=str_c(datawd,"/dataEDAccm/ccm_Meuse.RData"))
## 	load(file=str_c(datawd,"/dataEDAccm/ccm_Meuse.RData"))
## }
## #Si on a que les données de belgique et de France:
## if (ccmMeuseSize=="Meuse_Fr_Be"){
## 	secteur<-"Meuse"
## 	source(str_c(edawd,"EDACCM/analyse_22_data_extraction_clc.R"))
## 	join_emu_wso1<-sqldf("select * from uga2010.join_emu_wso1")
## 	ccm@data<-analyse_2_emu(ccm@data,join_emu_wso1=join_emu_wso1)
## 	ccm@data<-subset(ccm@data,ccm@data$emu_cty_id=="FR"|ccm@data$emu_cty_id=="BE"|ccm@data$emu_cty_id=="LU")# 2512 lignes
## 	save(ccm,file=str_c(datawd,"/dataEDAccm/ccm_Meuse.RData"))
## 	#load(file=str_c(datawd,"/dataEDAccm/ccm_Meuse.RData"))
## }
## nrow(ccm@data) # 3022 ou 2512
## #str_c("(",paste(ccm@data$wso1_id,collapse=","),")")
## #-----------------------------------------
## # loading electrofishing results
## #-----------------------------------------------
## 
## dbeel<-new("BaseEdaCCMriversegmentsdbeel",
## 		baseODBC="baseODBCccm",
## 		schema="ccm21",
## 		table="riversegments",
## 		prkey="wso1_id",
## 		zonegeo="Meuse",
## 		joinschema="dbeel",
## 		jointable="observation_places_ccm_500",
## 		traveled_segments=vector(),
## 		dataprovider=character(length = 0), # permits selection of Belgium data 
## 		namesourcedatadbeel="dbeel.observation_places", 
## 		namestid="op_gislocation", # name of the primary key in the original station table (i.e. the daughter table namesourcedatadbeel)
## 		viewoperation="dbeel.view_electrofishing")
## # Attention de faire retourner dbeel.observations_places_ccm_500
## dbeel<-loaddb(dbeel)
## # data from the dbeel database loaded: 59280 lines
## # data from the dbeel database daughter table loaded: 90060 lines
## # data from the joinschema.jointable loaded: 72524 lines =projection
## 
## ##str(dbeel)
## # 889 projected stations at 500 m from a ccm segment
## # 914 stations
## #inserting data for riversegments manually
## dbeel@data<-ccm@data
## # nrow(dbeel@data) #3022
## #colnames(dbeel@datadbeel) y a PAS de wso1_id et en plus y a 0 lignes
## #colnames(dbeel@data) y a un wso1_id
## #colnames(dbeel@datajoindbeel) y a un wso1_id
## #unique(dbeel@datadbeel$ob_period)
## dbeel<-calculatedensities(dbeel) #fait
## 
## # Pour joindre les deux tables il faut récupérer les wso1_id de dbeel.observation_places_ccm_500
## # join<-sqldf("select wso1_id, op_id from dbeel.observation_places_ccm_500",dbname="eda2")
## # summary(join)
## # colnames(join)
## # dbeel@datajoindbeel<-merge(dbeel@datadbeel,join,by="op_id") 
## #jointure entre la projection et les données de la CCM
## dbeel@datajoindbeel<-merge(dbeel@datajoindbeel,dbeel@data,by="wso1_id")
## #nrow(dbeel@datajoindbeel) #3861
## 
## # select * from dbeel@datadbeel join dbeel.observation_places_ccm_500 on op_id=op_id
## # min(dbeel@datadbeel$ob_starting_date,na.rm=TRUE) # "1991-07-08"
## # in practise we join ccm<gid>jointable<st_id>sourcedatadbeel<op_id>view_electrofishing
## 
## #colnames(dbeel@datajoindbeel)[colnames(dbeel@datajoindbeel)=="st_id"]<-"op_id" # observation places
## dbeel@datadbeel<-merge(dbeel@datajoindbeel,dbeel@datadbeel,by="op_id")
## stopifnot(sum(duplicated(dbeel@datadbeel$ob_id))==0)
## dbeel@datadbeel<-dbeel@datadbeel[!duplicated(dbeel@datadbeel$ob_id),]
## ers_full<-dbeel@datadbeel
## sum(duplicated(ers_full$ob_id))
## # nrow(ers_full) #  2752 lignes
## #####################################################
## ## Calcul des densité quand il n'y a qu'un passage ##
## #####################################################
## # On utilise le rapport Nb Y.eel p1/Nb methode Carl and Strub --> pourcentage
## # On l'affecte aux autes 
## head(ers_full)
## # la fonction met des zéro si na a tous les passages.
## ers_full[ers_full$ef_nbpas==1&!is.na(ers_full$ef_nbpas),"NCS"]<-NA #
## ers_full[is.na(ers_full$ef_nbpas),"NCS"]<-NA # des NA quand on ne connait pas les passages (des 0 dans la fonction au dessus)
## Navant<-sum(!is.na(ers_full$NCS)) # 571 - vercteur du nombre de NCS pas indiqué
## moyenne<-(mean((ers_full$nbp1/ers_full$NCS),na.rm=TRUE)) # 0.5538304 Moyennes du rapport Nb Y.eel p1/Nb methode Carl and Strub de toutes les pêches
## #hist((ers_full$nbp1/ers_full$NCS),na.rm=TRUE) #
## # Affectation de la moyenne:
## index<-is.na(ers_full$NCS)&!is.na(ers_full$nbp1&ers_full$nbp1!=0)
## ers_full$NCS[index]<-(ers_full$nbp1/moyenne)[index]
## ers_full$NCS[is.na(ers_full$NCS)&!is.na(ers_full$nbp1)&ers_full$nbp1==0]<-0
## Napres<-sum(!is.na(ers_full$NCS)) #  2552 - vercteur du nombre de NCS pas indiqué
## # donc + 141 NCs indiqués.
## ### Transformation en densité:
## ers_full$densCS<-ers_full$NCS/ers_full$ef_wetted_area
## Napres<-sum(!is.na(ers_full$densCS)) # 2491 car y a des surfaces mouillées non connu
## #nrow(ers_full)
## ers_full<-ers_full[!is.infinite(ers_full$densCS),] # une station surface nulle enlevée
## #ers_full<-chnames(ers_full,"op_id","st_id")
## save(list=c("Navant","Napres"),file=paste(datawd,"/dataEDAccm/NavantNapres.RData",sep=""))
## save(ers_full,file=paste(datawd,"/dataEDAccm/ers_full_Meuse.RData",sep=""))
## #load(file=paste(datawd,"/dataEDAccm/ers_full_Meuse.RData",sep=""))


###################################################
### code chunk number 3: map_electrofishing_meuse (eval = FALSE)
###################################################
## #############################################
## ######################################
## # Quickmap for check
## #####################################
## ##############################################
## 
## load(file=paste(datawd,"/dataEDAccm/ers_full_Meuse.RData",sep=""))
## #pgsql2shp -f "C:/Users/user/workspace/EDAdata/dataEDAccm/shape/mapstationmeuse" -h 1.100.1.6 -p 5432 -u postgres -g the_geom -r -k eda2 "select id,st_transform(the_geom,4326) as the_geom,op_id from dbeel.observation_places_ccm_500 where  op_gis_layername='BDMAP' or op_gis_layername='STATIONS';"
## #pgsql2shp -f "C:/Users/user/workspace/EDAdata/dataEDAccm/shape/mapobstaclemeuse" -h 1.100.1.6 -p 5432 -u postgres -g the_geom -r -k eda2 "select id,st_transform(the_geom,4326) as the_geom,op_id from dbeel.observation_places_ccm_500 where  op_gis_layername='OBSTACLES' or op_gis_layername='roe';"
## #pgsql2shp -f "C:/Users/user/workspace/EDAdata/dataEDAccm/shape/mapemumeuse" -h 1.100.1.6 -p 5432 -u postgres -g geom -r -k wgeel "select gid,geom,emu_coun_abrev,emu_name,emu_name_short from carto.t_emuagreg_ema where emu_coun_abrev='BE' or emu_coun_abrev='LU' or emu_coun_abrev='NL' or emu_name='Meuse'  or emu_name='Maas' or emu_name_short='FR_Arto' ;"
## #pgsql2shp -f "C:/Users/user/workspace/EDAdata/dataEDAccm/shape/Meu" -h 1.100.1.6 -p 5432 -u postgres -g the_geom -r -k eda2 "select wso1_id,ST_transform(ST_SimplifyPreserveTopology(the_geom,50),4326) as the_geom from ccm21.riversegments where wso1_id in (select wso1_id from europe.wso1 where area='Meuse');"
## # This command is used to generate a shape follow instructions
## # it will use the data 
## #exportshape(ccm,host="1.100.1.6",area="Meuse")
## 	
## # the following is developped in BaseEdamodel.R but I need models to make it run.
## # So I repeat everything manually there (no class method)
## library(sp)
## dsn=str_c(shpwd,"mapemumeuse",".shp")
## fond<-readOGR(dsn,"mapemumeuse")
## #print(CRSargs(CRS("+init=epsg:4326")))
## fond<-spTransform(fond,CRS("+init=epsg:4326"))
## #assign(x="fond",value=fond, envir=.GlobalEnv)
## #Elvira replace host="localhost" or use simply exportshape(ccm,area="Ireland")
## dsn=str_c(shpwd,"Meu",".shp")
## mapccm<-readOGR(dsn,"Meu")
## dsn=str_c(shpwd,"mapstationmeuse",".shp")
## mapstation<-readOGR(dsn,"mapstationmeuse")
## 
## #require(dplyr)
## #ers_full_fr<-dplyr::select(ers_full,name,ob_dp_name,densCS,ef_fishingmethod,ob_id,op_id,wso1_id)%.%
## #		filter(ob_dp_name =="Laurent Beaulaton")%.%
## #		group_by(op_id,name)%.%
## #		summarize(n = n())%.%
## #		arrange(op_id)				
## #tolower(ers_full_fr[,1])
## #		
## #
## #mapstationtest<-select(mapstation@data,op_id)%.%arrange(op_id)%.%group_by(op_id)%.%
## #		summarize(n = n())
## #mapstationtest[1,1]
## 
## nrow(mapstation@data) #12317
## mapstation@data[,"x"]<-coordinates(mapstation)[,1]
## mapstation@data[,"y"]<-coordinates(mapstation)[,2]
## 
## #mapstation@data$op_id%in%tolower(ers_full$op_id)
## # je ne prends pas toutes les stations....
## mapstation<-mapstation[mapstation@data$op_id%in%tolower(ers_full$op_id),]
## #891
## plot(fond,col="grey80")
## plot(mapccm,col="blue",add=TRUE)
## title(iconv("Meuse", "utf-8"))
## points(mapstation,
## 		col="red",
## 		bg="red",
## 		pch=21,
## 		cex=0.5
## )
## dens<-ers_full[,"densCS"]
## # mean density per station (all years)
## dens=data.frame(dens=tapply(dens,ers_full[,"op_id"],mean,na.rm=TRUE),op_id=names(
## 				tapply(dens,ers_full[,"op_id"],mean,na.rm=TRUE)))
## # summary(ers_full)
## mapstation@data<-merge(mapstation@data,dens,by="op_id",all.x=FALSE,all.y=TRUE)
## nb=data.frame(nb=tapply(ers_full[,"op_id"],ers_full[,"op_id"],length),
## 		op_id=names(tapply(ers_full[,"op_id"],ers_full[,"op_id"],length)))
## mapstation@data<-merge(mapstation@data,nb,by="op_id",all.x=FALSE,all.y=TRUE)
## bb<-bbox(mapstation)
## elargit<-function(bb,coeff1,coeff2){
## 	if (bb[1,1]<0){
## 		bb[1,1]<-bb[1,1]+bb[1,1]*coeff1
## 	} else{
## 		bb[1,1]<-bb[1,1]-bb[1,1]*coeff1
## 	}
## 	if (bb[1,2]<0){
## 		bb[1,2]<-bb[1,2]-bb[1,2]*coeff1
## 	} else{
## 		bb[1,2]<-bb[1,2]+bb[1,2]*coeff1
## 	}
## 	if (bb[2,1]<0){
## 		bb[2,1]<-bb[2,1]+bb[2,1]*coeff2
## 	} else{
## 		bb[2,1]<-bb[2,1]-bb[2,1]*coeff2
## 	}
## 	if (bb[2,2]<0){
## 		bb[2,2]<-bb[2,2]-bb[2,2]*coeff2
## 	} else{
## 		bb[2,2]<-bb[2,2]+bb[2,2]*coeff2
## 	}
## 	return(bb)
## }
## bb<-elargit(bb,0.001,0.005)
## png(file=str_c(imgwd,"carto_peches_meuse.png"))
## plot(fond,col="grey80",xlim=bb[1,],
## 		ylim=bb[2,])
## title(iconv("Observed densities per electrofishing eel.m-2", "utf-8"))
## mypalette= colorRampPalette(c("darkblue","orange","azure4","deeppink","red"))
## niveaux =cut(mapstation[["dens"]],c(-0.01,0,0.01,0.05,max(mapstation[["dens"]],na.rm=TRUE)))
## couleur=mypalette(length(levels(as.factor(niveaux))))[match(niveaux,levels(as.factor(niveaux)))]
## cex<-as.numeric(cut(mapstation[["nb"]],c(0,1,5,10,50,100)))/3
## cex.name<-levels(cut(mapstation[["nb"]],c(0,1,5,10,50,100)))
## points(mapstation,
## 		mapstation[["mean_dens"]],
## 		col=couleur,
## 		bg=couleur,
## 		pch=21,
## 		cex=cex)
## legend(    x= "bottomleft",
## 		title="Classes",
## 		legend= levels(niveaux)    ,
## 		pch=19,
## 		xjust=0,
## 		pt.cex=1.5,
## 		col=c(mypalette(length(levels(as.factor(niveaux))))),
## 		horiz=FALSE,
## 		bty="n" )
## legend( x= "bottomright",
## 		title="Nb",
## 		legend= cex.name,
## 		pch=19,
## 		col=c("grey"),
## 		pt.cex=unique(cex)[order(unique(cex))],
## 		horiz=FALSE,
## 		bty="n" )
## dev.off()
## ###############################""
## # Sorties graphiques pour la CCM
## # voir /EDAdata/dataEDAccm/graphiques
## ##################################
## 
## #map(ccm,bv="Meuse",
## #		var="distance_relative",
## #		zoom=6,
## #		loct=c(0.05,0.9),#loct coefficients de positionnement de la légende des percentiles
## #		loc=c(0.2,0.2), 
## #		mycut=NULL,
## #		palette="YlOrRd")  
## #require (RColorBrewer)
## #display.brewer.all()
## #map(ccm,bv="Meuse",
## #		var="cs_nbdams",
## #		zoom=6,
## #		loct=c(0.05,0.9),#loct coefficients de positionnement de la légende des percentiles
## #		loc=c(0.2,0.2), 
## #		mycut=c(0,5,10,30,50,100,200,220),
## #		palette="RdPu")


###################################################
### code chunk number 4: analyse_1
###################################################
# d ARE CALCULATED PER 100 m2 in analyse_21_data_extraction_dbeel
# suit ici le script de analyse1.R

load(file=paste(datawd,"/dataEDAccm/ccm_Meuse.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers_full_Meuse.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/NavantNapres.RData",sep=""))
ccm<-ccm@data   # nrow(ccm) 2512 lines 
ccm$uga<-"Meuse" 
ccm$distance_source[is.na(ccm$distance_source)]<-0
names(ccm)[grep("distance_relative",names(ccm))]<-"relative_distance"
names(ccm)[grep("elevation_mean",names(ccm))]<-"elev_mean"
ccm$relative_distance[is.na(ccm$relative_distance)]<-0
ccm$cum_len_sea[ccm$nextdownid=="-9999"]<-0
ccm$uga[is.na(ccm$uga)]<-"foreign"
ers_full$uga<-"Meuse"	
ers_full$distance_source[is.na(ers_full$distance_source)]<-0
names(ers_full)[grep("distance_relative",names(ers_full))]<-"relative_distance"
ers_full$relative_distance[is.na(ers_full$relative_distance)]<-0
ers_full<-chnames(ers_full,old_variable_name="densCS",new_variable_name="d")
source(str_c(edawd,"EDACCM/analyse_21_data_extraction_dbeel.R"))
anneemin<-min(as.character(ers$annee))
anneemax<-max(as.character(ers$annee))
years<-min(ers$annee):max(ers$annee)
NbYear<-length(years)
#Two methods to calculate the p value from the CLC :
#using the catchment_area with the function analyse_2_clc
#or the sum of the surface from the CLC with the function analyse_2_clc_surfaceCLC
source(str_c(edawd,"EDACCM/analyse_22_data_extraction_clc.R"))
# calculations of distances in km
ers<-analyse_2_km(data=ers)
ers_full<-analyse_2_km(data=ers_full)
ccm<-analyse_2_km(ccm)
#So if you want to use the surface from the CLC run this :
# the percentage are calculated according to the surface of the clc and not of catchment from ccm
# so the following is more accurate
ers<-analyse_2_clc_surfaceCLC(data=ers)
ers_full<-analyse_2_clc_surfaceCLC(data=ers_full)
ccm<-analyse_2_clc_surfaceCLC(ccm)
source(str_c(edawd,"EDACCM/analyse_23_data_extraction.R"))
save(ers,file=paste(datawd,"/dataEDAccm/ersok",secteur,".RData",sep=""))
stopifnot(nrow(ers[is.na(ers$uga),c("wso_id","wso1_id","cs_nbdams","ob_id","totalnumber","d")] )==0)
#Column to know which  wso1_id and wso_id are integrated into ERS data.
ccm$ersdata[ccm$wso1_id%in%ers$wso1_id[duplicated(ers$wso1_id)==FALSE]]<-2
ccm$ersdata[is.na(ccm$ersdata)]<-1
#Column to know the presence/absence into ERS
ers_full$prsabs[ers_full$totalnumber>0]<-1
ers_full$prsabs[ers_full$totalnumber==0]<-0
ers$prsabs[ers$totalnumber>0]<-1
ers$prsabs[ers$totalnumber==0]<-0
ersmeand<-tapply(ers$d,ers$wso1_id,mean,na.rm=TRUE)
ccm[match(names(ersmeand),ccm$wso1_id),"meand"]<-ersmeand

####################################
#correction des grosses vilaines
####################################
#ers$d[ers$ef_wetted_area==4]<-4*ers$d[ers$ef_wetted_area==4]/150
ers<-ers[ers$ef_wetted_area>30,] ### c'est pas possible sinon et les resultats mettent la zone # 2475
#ers[ers$nbp1==134&!is.na(ers$nbp1),] # deux lignes avec 134 c'est pas possible
#nrow(ers[ers$nbp1<133,]) / nrow(ers) # 
ers<-ers[!is.na(ers$totalnumber),]#2 474
ers<-ers[ers$totalnumber!=134,]   # 2472   # verif: ers[ers$totalnumber>133,]  pas de tailles, un passage, transport sure!
ers<-ers[ers$totalnumber!=32,]  # 2470
Ndata<-dim(ers)[1]
NdataBE<-dim(ers[ers$emu_coun_abrev=='BE',])[1]
Nbstation<-length(unique(ers$op_id))
NbstationBE<-length(unique(ers$op_id[ers$emu_coun_abrev=='BE']))

save(ccm,file=paste(datawd,"/dataEDAccm/ccm",secteur,".RData",sep=""))
save(ers,file=paste(datawd,"/dataEDAccm/ers",secteur,".RData",sep=""))
save(ers_full,file=paste(datawd,"/dataEDAccm/ers_full",secteur,".RData",sep=""))
#str_c("('",paste(ers$op_id[ers$ef_wetted_area==4],collapse="','"),"')")
#str_c("('",paste(ers$op_id[ers$d>10],collapse="','"),"')")


###################################################
### code chunk number 5: analyse10 (eval = FALSE)
###################################################
## load(file=paste(datawd,"/dataEDAccm/ccm",secteur,".RData",sep=""))
## load(file=paste(datawd,"/dataEDAccm/ers",secteur,".RData",sep=""))
## load(file=paste(datawd,"/dataEDAccm/ers_full",secteur,".RData",sep=""))
## Suivi2<-tapply(ers$N,ers$wso1_id,sum)
## Suivi2<-data.frame(wso1_id=names(Suivi2),N=Suivi2)
## ers<-merge(ers,Suivi2,all.x=T)
## Ndata<-dim(ers)[1]
## #ers$suiviok<-rep(0,Ndata)
## #Permet de repérer les stations où il y a eu un changement dans la méthode de prospection (suiviok=0)
## #ers$suiviok[ers$Suivi==ers$Suivi2]<-1
## #ersini<-ers
## #ers<-ersini
## #Conserve que les stations suivies au moins trois fois et
## #où il n'y a pas eu de changement dans la méthode de prospection
## #ers<-ers[ers$suiviok==1&ers$Suivi2>=3,]
## 
## 
## #test with deletion of temperature < 4
## #ers<-ers[ers$temp_mean>4,]
## #Columns to know the wso1_id and wso_id integrated into ERS for models
## ccm$ersdata[ccm$wso1_id%in%ers$wso1_id]<-2
## ccm$ersdata[is.na(ccm$ersdata)]<-1
## 
## require(hier.part)
## #detach(name=package:mgcv)
## library(gam)  
## # detach(mgcv)
## source(str_c(edawd,"EDAcommun/prg/outils/effet.R") )
## source(str_c(edawd,"EDAcommun/prg/outils/aide_modele.R") )
## #4 effects  (with the script f_modele2)
## source(str_c(edawd,"EDAcommun/prg/outils/f_modele2.R"))
## ers<-ers[ers$annee>=1990,]
## ers$month<-as.numeric(ers$month)
## #Selection of the variables in the model with 11 groups from CLC
## # rain et altitude differents entre ers et ccm,virés du modèle;
## var<-c("d","annee","month","elev_mean","temp_mean","distance_sea","cs_nbdams","cs_height",
## 		"c_area","relative_distance","distance_source","shree","scheid","strahler","p_unimpact",
## 		"p_agricultural","p_up_agricultural","p_up_no_impact")
## describe(ers[,var])
## ers$annee<-as.numeric(as.character(ers$annee))
## effet=list(c("s(annee,3)","s(month,3)","s(annee,3)+s(month,3)"),
## 		c("s(elev_mean,3)","s(temp_mean,3)"),
## 		c("s(distance_sea,3)", "s(cs_nbdams,3)", "s(cs_height,3)","s(distance_sea,3)+s(slope_mean,3)","s(cs_nbdams,3)+s(slope_mean,3)","s(cs_height,3)+s(slope_mean,3)",
## 				"s(distance_sea,3)+s(c_area,3)","s(cs_nbdams,3)+s(c_area,3)","s(cs_height,3)+s(c_area,3)"), 
## 		c("s(relative_distance,3)", "s(distance_source,3)","s(shree,3)","s(scheid,3)", "s(strahler,3)"),
## 		c("s(p_unimpact,3)","s(p_agricultural,3)","s(p_up_agricultural,3)","s(p_up_no_impact,3)"))   
## 
## options(width=80)
## modele<-f_modele2(effet,y="d")
## length(modele) 
## select<-ers$d>0  #selection of non null density
## result=gamaic(modele,poids=NULL,data=ers[select,],family=Gamma(link=log))
## print.aic.glm(resultat=result,nb_model=10,delta.aic=20000,kappa=FALSE,
## 		nb_digit_aic=1)
## save(result,file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_md_allmodel.RData",sep=""))
## 
## 
## 
## #mod<-gam(d~NULL,data=ers[ers$d>0,],family=Gamma(link=log))
## 
## #Best density model for France (s=4) md210, md198
## 
## 
## #Presence/absence model (logit link, binomiale distribution) 
## modele1<-f_modele2(effet,y="d!=0")
## length(modele1) 
## result1=gamaic(modele1,poids=NULL,data=ers,family=binomial())
## 
## print.aic.glm(resultat=result1,nb_model=10,delta.aic=100,kappa=FALSE,nb_digit_aic=1)
## print(summary(as.factor(ers$uga))) 
## save(result1,file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_mpa_allmodel.RData",sep=""))


###################################################
### code chunk number 6: Variables_analysis (eval = FALSE)
###################################################
## load(file=paste(datawd,"/dataEDAccm/ers",secteur,".RData",sep=""))
## ersini<-ers
## colnames(ers)
## names(ers)[grep("elev_mean",names(ers))]<-"ELEV"
## names(ers)[grep("alt_gradie",names(ers))]<-"ALT"
## names(ers)[grep("temp_mean",names(ers))]<-"TEMP"
## names(ers)[grep("rain_mean",names(ers))]<-"RAIN"
## names(ers)[grep("slope_mean",names(ers))]<-"SLOPE"
## names(ers)[grep("relative_distance",names(ers))]<-"REL_D"
## names(ers)[grep("distance_source",names(ers))]<-"D_SOURCE"
## names(ers)[grep("cum_len_sea",names(ers))]<-"D_SEA"
## names(ers)[grep("cs_score",names(ers))]<-"C_SCORE"
## names(ers)[grep("cs_nbdams",names(ers))]<-"C_DAMS"
## names(ers)[grep("p_up_agricultural",names(ers))]<-"PU_AGRI"
## names(ers)[grep("p_up_urban",names(ers))]<-"PU_URB"
## names(ers)[grep("p_up_no_impact",names(ers))]<-"PU_UNIMP"
## names(ers)[grep("p_agricultural",names(ers))]<-"P_AGRI"
## names(ers)[grep("p_urban",names(ers))]<-"P_URB"
## names(ers)[grep("p_unimpact",names(ers))]<-"P_UNIMP"
## names(ers)[grep("up_area",names(ers))]<-"UP_AREA"
## names(ers)[grep("p_non_calc_surf",names(ers))]<-"NON_CALC"
## names(ers)[grep("p_very_calc_surf",names(ers))]<-"VERY_CALC"
## mycol<-c("ELEV","ALT","TEMP","RAIN","SLOPE","REL_D","D_SOURCE","D_SEA","C_SCORE","C_DAMS","PU_AGRI","PU_URB",
## 			"PU_UNIMP", "P_AGRI","P_URB","P_UNIMP","UP_AREA")
## ugaList<-"Meuse"
## mycol<-mycol[colSums(ers[mycol])!=0]
## panel.cor <- function(x, y, digits=2, prefix="", cex.cor)
## {
## 	usr <- par("usr"); on.exit(par(usr))
## 	par(usr = c(0, 1, 0, 1))
## 	r1=cor(x,y,use="complete.obs",method="spearman")
## 	r <- abs(cor(x, y,use="complete.obs",method="spearman"))
## 	
## 	txt <- format(c(r1, 0.123456789), digits=digits)[1]
## 	txt <- paste(prefix, txt, sep="")
## 	if(missing(cex.cor)) cex <- 0.5/strwidth(txt)
## 	text(0.5, 0.5, txt, cex = cex * r)
## }
## panel.cor2 <- function(x, y, digits=2, prefix="", cex.cor)
## {
## 	usr <- par("usr"); on.exit(par(usr))
## 	par(usr = c(0, 1, 0, 1))
## 	r1=cor(x,y,use="complete.obs",method="spearman")
## 	r <- abs(cor(x, y,use="complete.obs",method="spearman"))
## 	
## 	txt <- format(c(r1, 0.123456789), digits=digits)[1]
## 	txt <- paste(prefix, txt, sep="")
## 	if(missing(cex.cor)) {
## 		if(r1<0.5) { cex <- 1.5}
## 		if(r>=0.5){cex <- 0.9/strwidth(txt)}
## 	}
## 	text(0.5, 0.5, txt, cex = cex)
## }
## panel.smooth2=function (x, y, col = par("col"), bg = NA, pch = par("pch"),
## 		cex = 1, col.smooth = "red", span = 2/3, iter = 3, ...)
## {
## 	points(x, y, pch = pch, col = col, bg = bg, cex = cex)
## 	ok <- is.finite(x) & is.finite(y)
## 	if (any(ok))
## 		lines(stats::lowess(x[ok], y[ok], f = span, iter = iter),
## 				col = 1, ...)
## }
## x11()
## mycol1<-c("distance_source","distance_sea","relative_distance","elevation_mean","slope_mean","altitudinal_gradie","rain_mean",
## 		"temperature_mean","nbdams","cs_nbdams","p_urban","p_up_urban")
## mycol1<-mycol1[mycol1%in%colnames(ers)] 
## pairs(ers[,mycol1], 
## 		lower.panel = panel.cor, upper.panel = panel.smooth2)
## 
## x11()
## png(filename=paste(imgwd,"Correlation_CaracteristicBV_",ugaList,".png",sep=""), width = 480, height = 480)
## mycol2<-c("elevation_mean","slope_mean","altitudinal_gradie","temperature_mean","rain_mean")
## mycol2<-mycol2[mycol2%in%colnames(ers)] 
## mycol2<-mycol2[colSums(ers[mycol2])!=0]
## pairs(ers[,mycol2],
## 		lower.panel = panel.cor, upper.panel = panel.smooth2)
## dev.off()
## require(corrgram)
## 	ugaList<-levels(as.factor(ers$uga))
## 	mycolBV<-mycol[mycol %in%c("D_SOURCE","D_SEA","REL_D","SLOPE","TEMP","ELEV","ALT","RAIN","UP_AREA")]
## 	png(filename=paste(imgwd,"Pairwise_Correlation_BV",ugaList,".png",sep=""), width = 500, height = 500)
## 	pairs(ers[,mycolBV], 
## 			lower.panel = panel.cor2, upper.panel = panel.smooth2,font.labels=2,cex.labels=1.073)
## 	dev.off()
## 	ugaList<-levels(as.factor(ers$uga))
## 	mycolImp<-mycol[mycol %in%c("C_DAMS","C_SCORE","P_URB","PU_URB","P_AGRI","PU_AGRI","PU_UNIMP","P_UNIMP")]
## 	png(filename=paste(imgwd,"Pairwise_Correlation_Impact",ugaList,".png",sep=""), width = 500, height = 500)
## 	pairs(ers[,mycolImp], 
## 			lower.panel = panel.cor2, upper.panel = panel.smooth2,font.labels=2,cex.labels=1.073)
## 	dev.off()
## 	graphics.off()	
## ers<-ersini 
## 
## ###############################################
## # Hierarchical cluster
## ######
## load(file=paste(datawd,"/dataEDAccm/ersMeuse",secteur,".RData",sep=""))
## load(file=paste(datawd,"/dataEDAccm/ers_fullMeuse",secteur,".RData",sep=""))
## load(file=paste(datawd,"/dataEDAccm/ccmMeuse",secteur,".RData",sep=""))
## ccm<-ccm$data
## require(Hmisc)
## names(ers)[grep("elev_mean",names(ers))]<-"elevation_mean"
## names(ers)[grep("alt_gradie",names(ers))]<-"altitudinal_gradie"
## names(ers)[grep("temp_mean",names(ers))]<-"temperature_mean"
## 
## 	mycol<-c("elevation_mean","altitudinal_gradie","slope_mean","temperature_mean","rain_mean",
## 			"relative_distance","distance_sea","distance_source","strahler","shree" ,"scheid","c_height",
## 			"cs_height" ,"p_up_agricultural","p_up_no_impact",
## 			"p_unimpact","p_agricultural",
## 			"cs_nbdams", "c_area")
## mycol<-mycol[mycol%in%colnames(ers)]   #Problem cs_score =0 for france !!! 
## mycol<-mycol[colSums(ers[mycol])!=0]
## 
## 
## v<-as.formula(paste("~",mycol,collapse="+"))
## vc<-varclus(v,data=ers[,mycol],similarity="spearman") 
## x11();
## ugaList<-levels(as.factor(ers$uga))
## png(filename=paste(imgwd,"Hierarchical_clustering_1",ugaList,".png",sep=""))
## par(mar=c(0,4.5,3.5,1));plot.varclus(vc)
## abline(h=0.6,col="red")  #to fix the threshold
## #mtext(secteur,side=3,padj=-1.7,font=2)
## dev.off()


###################################################
### code chunk number 7: Analyse_multiple (eval = FALSE)
###################################################
## #####################################################
## source(str_c(edawd,"/EDAcommun/prg/outils/effet.R")) 
## source(str_c(edawd,"/EDAcommun/prg/outils/aide_modele.R")) 
## source(str_c(edawd,"/EDAcommun/prg/outils/f_modele2.R")) 
## source(str_c(edawd,"/EDACCM/prediction_functions.R"))
## load(file=paste(datawd,"/dataEDAccm/ccm",secteur,".RData",sep=""))
## load(file=paste(datawd,"/dataEDAccm/ers",secteur,".RData",sep=""))
## load(file=paste(datawd,"/dataEDAccm/ers_full",secteur,".RData",sep=""))
## ers$annee<-as.numeric(as.character(ers$annee))
## ############################################################
## ers$ef_wetted_area[ers$ef_wetted_area<30] # verif 2475 lignes elles sont deja retirés
## 
## #Gamma Model -density (result)
## load(file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_md_allmodel.RData",sep=""))
## md0<-print.aic.glm(resultat=result,nb_model=10,delta.aic=20000,kappa=FALSE,
## 		nb_digit_aic=1)[1,1]
## form_md<-as.formula(str_c("d~",md0))
## md<-gam(form_md,data=ers[ers$d>0,],family=Gamma(link=log)) 
## 
## #Delta Model - presence-absence (result1)
## load(file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_mpa_allmodel.RData",sep=""))
## mpa0<-print.aic.glm(resultat=result1,nb_model=10,delta.aic=20000,kappa=FALSE,
## 		nb_digit_aic=1)[1,1]
## form_mpa<-as.formula(str_c("d!=0~",mpa0))
## mpa<-gam(form_mpa,data=ers,family=binomial())
## 
## save(form_md, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_md.Rdata"))
## save(form_mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_mpa.Rdata"))
## save(md, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"md.Rdata"))
## save(mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"mpa.Rdata"))
## # detach(package:mgcv)


###################################################
### code chunk number 8: Analyse_manuelle
###################################################
##############################################################
source(str_c(edawd,"/EDAcommun/prg/outils/effet.R")) 
source(str_c(edawd,"/EDAcommun/prg/outils/aide_modele.R")) 
source(str_c(edawd,"/EDAcommun/prg/outils/f_modele2.R")) 
source(str_c(edawd,"/EDACCM/prediction_functions.R"))
load(file=paste(datawd,"/dataEDAccm/ccm",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers_full",secteur,".RData",sep=""))
ers$annee<-as.numeric(as.character(ers$annee))
############################################################
#Gamma Model -density (result)
# Retrait des lignes où les surfaces wetted sont < 30m²
ers$ef_wetted_area[ers$ef_wetted_area<30] # verif 2475 lignes elles sont deja retirés

################## Presence absence model model##############
# On part des résultats de l'analyse multiple des meilleurs modeles pa et d
# Retrait des variables non significative ou très peu
# on charge le package mgcv (retrait des ddl et observation des résultats)
# retrait des variables peu significative et dont on ne peut biologiquement pas expliquer l'effet
# On observe si on doit remettre des ddl limites à certains endroits quand il en mange beaucoup de ddl
# Observation en parrallèle des AIC et résiduals déviance
# 
#Presence absence model de analyse multiple;
#form_mpa<-d != 0 ~ s(annee, 3) + s(rain_mean, 3) + s(cs_height, 3) + s(slope_mean, 3) + s(relative_distance, 3) + s(p_up_agricultural, 3)
#Density model de analyse multiple;
#form_md<-d ~ s(annee, 3) + s(elev_mean, 3) + s(distance_sea, 3) + s(strahler, 3) + s(p_up_no_impact, 3)

#require(mgcv)
####Formule finales####
##############################
## PA ##
form_mpa<-d != 0 ~ s(annee,5) + s(rain_mean,4) + cs_height + s(relative_distance,3)+s(distance_sea,3)
mpa<-gam(form_mpa, data=ers,family=binomial())
#summary(mpa) # Deviance=39.4%
#AIC(mpa) # 1590.645
aicmpa<-AIC(mpa)
require(PresenceAbsence)
threshold=0.4 
DATA=data.frame(ers[,"op_id"],ers[,"d"]>0,predict(mpa,type="response"))
matrice_confusion=cmx(DATA,threshold)
(K=Kappa(matrice_confusion))
K<<-K[,1]
pdevmpa<-(1-deviance(mpa)/mpa$null.deviance)*100
cat(str_c("percentage deviance =",round(pdevmpa,2)," \n"))
pbcl=sum(diag(matrice_confusion))/sum(matrice_confusion)# correctement prédits
#print(paste("correctly predicted",round(pbcl,2)))
predictpourC<-round(pbcl,2)
pcp=matrice_confusion[1,1]/sum (matrice_confusion[,1]) # present correctement prédits
#print(paste("present correctly predicted",round(pcp,2)))
predictpourcP<-round(pcp,2)
acp=matrice_confusion[2,2]/sum (matrice_confusion[,2]) # absent correctement prédit
#print(paste("absents correctly predicted",round(acp,2)))
predictpourcA<-round(acp,2)

#plot.gam(mpa,1)
#plot(md) # Graphes des curves:
mod<-mpa
png(filename=paste(imgwd,"Response_curve_MPA_Meuse.png",sep=""), width = 480, height = 600)
par(mfrow=c(3,min(4,round(length(labels(terms(mod)))/2))));plot.gam(mod,se=T,ask=FALSE)
dev.off()
pdev=1-(deviance(mpa)/mpa$null.deviance)
devmpapourcent<-round(pdev,2)
##############################
## D ##
form_md <-d ~ s(annee,8) + s(elev_mean,3) + distance_sea 
md<-gam(form_md,data=ers[ers$d>0,],family=Gamma(link=log))	
#summary(mpa)  # Deviance=39.4%
#AIC(md) # 545.5505
aicmd<-AIC(md) 
density_model<-md
pdevmd<<-1-(deviance(density_model)/density_model$null.deviance)
predictpourD<<-round(pdevmd,2)
#plot(md) # Graphes des curves:
density_model<-md
png(filename=paste(imgwd,"Response_curve_MD_Meuse.png",sep=""), width = 480, height = 600)
par(mfrow=c(2,min(4,round(length(labels(terms(density_model)))/2))));plot.gam(density_model,se=T,ask=FALSE)
dev.off()
pdev=1-(deviance(md)/md$null.deviance)
devmdpourcent<-round(pdev,2)

####################################
### Observation des résidus très élevés - jointure avec wso1_id
# NB: les lignes de prediction_1_density jusqu'au calcul des largeurs avant
#MD
#  ers$resid<-ers$d-ers$mdxmpa 
#  densités lors de la présence
#  ers[ers$d>0,"resmd"]<-resid(md)
#  Les densités remonte au dessus de 500m
#paste(ers$wso1_id[ers$elev_mean>500],collapse="','")
#paste(ers$distance_sea[ers$elev_mean>500],collapse="','") # c'est l'ambleve proche de la mer

#paste(ers$wso1_id[ers$resmd>2& !is.na(ers$resmd)],collapse="','") # ers$resid[ers$resid>2]
#paste(ers$wso1_id[ers$elev_mean>500],collapse="','")
# PA
#ers[ers$d,"resmpa"]<-resid(mpa) # Ne fonctionne pas, voir avec cedric
#paste(ers$wso1_id[ers$rain_mean>1100],collapse="','")
# observation rain_mean beaucoup présence quand rain_mean>1000
# 2 ddl sur distance sea
# paste(ers$wso1_id[ers$rain_mean>1100],collapse="','")
# paste(ers$wso1_id[ers$rain_mean<900],collapse="','")

###### Sauvegarde des modeles #############
save(form_md, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_md.Rdata"))
save(form_mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_mpa.Rdata"))
save(md, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"md.Rdata"))
save(mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"mpa.Rdata"))
# detach(package:mgcv)

### sauvegarde des modèles dans postgresql:
# script: prediction_1_dbeel_writing_model_Meuse.R


###################################################
### code chunk number 9: Gamchekmpa (eval = FALSE)
###################################################
## require(PresenceAbsence)
## threshold=0.4 
## # mod<-mpa
## gamcheck2<-function(mod,threshold=0.4){
## 	ugaList=levels(as.factor(ers$uga))
## 	print(form_mpa)
## 	summpa<-print(summary(mod))
## 	png(filename=paste(imgwd,"/RpngMPA_",ugaList,".png",sep=""), width = 480, height = 600)
## 	par(mfrow=c(2,min(4,round(length(labels(terms(mod)))/2))))
## 	cat(paste("graphique :",imgwd,"/Response_curve_MPA_",ugaList,".png",sep=""))
## 	plot.gam(mod,se=T)
## 	dev.off()
## 	png(filename=paste(imgwd,"/Response_point_MPA_",ugaList,".png",sep=""), width = 480, height = 600)
## 	par(mfrow=c(3,min(4,round(length(labels(terms(mod)))/2))))
## 	plot(mod,residuals=T)
## 	dev.off()
## 	png(filename=paste(imgwd,"/Response_Res&fitted_MPA_Meuse.png",sep=""), width = 480, height = 600)
## 	test_distribution(mod,graph=1)
## 	dev.off()
## 	#QQplot or histogram of the residuals for normality
## 	png(filename=paste(imgwd,"/hist_MPA_res_MPA_Meuse.png",sep=""), width = 480, height = 600)
## 	hist(residuals(mod))
## 	dev.off()
## 	#Residuals versus fitted values to verify homogeneity
## 	DATA=data.frame(ers[,"op_id"],ers[,"d"]>0,predict(mod,type="response"))
## 	png(filename=paste(imgwd,"/Model_quality_MPA_Meuse.png",sep=""), width = 480, height = 600)
## 	presence.absence.summary(DATA)
## 	dev.off()
## 	# presence.absence.accuracy(DATA)
## 	#matrice_confusion=cmx(DATA,threshold)
## 	pdevmpa<<-(1-deviance(mod)/mod$null.deviance)*100
## 	cat(str_c("percentage deviance =",round(pdev,2)," \n"))
## 	pbcl=sum(diag(matrice_confusion))/sum(matrice_confusion)# correctement prédits
## 	#print(paste("correctly predicted",round(pbcl,2)))
## 	predictpourC<<-round(pbcl,2)
## 	pcp=matrice_confusion[1,1]/sum (matrice_confusion[,1]) # present correctement prédits
## 	#print(paste("present correctly predicted",round(pcp,2)))
## 	predictpourcP<<-round(pcp,2)
## 	acp=matrice_confusion[2,2]/sum (matrice_confusion[,2]) # absent correctement prédit
## 	#print(paste("absents correctly predicted",round(acp,2)))
## 	predictpourcA<<-round(acp,2)
## 	(K=Kappa(matrice_confusion))
## 	#print("kappa=")
## 	Kp<<-print(K)
## 	K<<-K[,1]
## } 
## gamcheck2(mod=mpa,threshold=threshold)
## 
## # cf y a aussi cette ref a regarder: http://individual.utoronto.ca/andersen/soc6708/9.GAM.R


###################################################
### code chunk number 10: Gamchekmd (eval = FALSE)
###################################################
## density_model<-md
## gamcheck<-function(density_model){
## 	ugaList=levels(as.factor(ers$uga))
## 	print(form_md)
## 	summd<-print(summary(density_model))
## 	png(filename=paste(imgwd,"/Response_curve_MD_Meuse.png",sep=""), width = 480, height = 480)
## 	par(mfrow=c(2,min(4,round(length(labels(terms(density_model)))/2))));plot.gam(density_model,se=T,ask=FALSE)
## 	dev.off()
## 	# graphique des reponses des variables en points
## 	png(filename=paste(imgwd,"/Response_point_MD_Meuse.png",sep=""), width = 480, height = 480)
## 	par(mfrow=c(2,min(4,round(length(labels(terms(density_model)))/2))));plot(density_model,residuals=T) 
## 	dev.off()
## 	#Residual dev vs fitted
## 	png(filename=paste(imgwd,"/Response_Res&fitted_MD_Meuse.png",sep=""), width = 480, height = 480)
## 	test_distribution(density_model,graph=1)
## 	dev.off()
## 	#QQplot or histogram of the residuals for normality
## 	png(filename=paste(imgwd,"/Response_hist_residuals_MD_Meuse.png",sep=""), width = 480, height = 480)
## 	hist(residuals(density_model))
## 	dev.off()
## 	#Fitted_densty_mod_graphe
## 	png(filename=paste(imgwd,"/Fitted_Density_MD_Meuse.png",sep=""), width = 480, height = 480)
## 	mdlm<-lm(density_model$data$d~fitted(density_model))
## 	mdlm2<-lm(fitted(density_model)~density_model$data$d)
## 	plot(density_model$data$d~fitted(density_model),xlab=expression(paste("Predicted",hat(Y))),ylab="Observed Y")
## 	points(predict(mdlm)~fitted(density_model),type="l",col="red")
## 	dev.off()
## 	#Percentage of deviance
## 	df<-density_model$df.residual
## 	#DévianceExpliquée=1-DévianceRésiduelle/DévianceNulle
## 	#Le degré de concordance entre les observations et les valeurs ajustées par le modèle (Pearce & Ferrier 2000) est mesuré
## 	#Plus un modèle explique convenablement les variations de la réponse et plus la proportion de déviance expliquée est proche de 1.
## 	pdevmd<<-1-(deviance(density_model)/density_model$null.deviance)
## 	#print(c("percentage deviance explained",round(pdevmd,2)))
## 	predictpourD<<-round(pdevmd,2)
## }
## gamcheck(density_model)
## 


###################################################
### code chunk number 11: prediction_density
###################################################
###########################################################
#### Densité pour une date donnée
###########################################################
library(gam)
library(stringr)
library(ggplot2)
library(car)

################
# PREDICTIONS
################
# 1. Par ans:
# 2012
###########
############
YEAR=2013
#############
###################
form_md
data_for_pred<-fn_pred.set(mod=md,data=ccm,annee=YEAR,month=6,anneeasfactor=TRUE)$pred.set
data_for_pred$annee<-as.numeric(as.character(data_for_pred$annee))
ccm$pred_d<-predict(md,data_for_pred,type='response')
data_for_pred<-fn_pred.set(mod=mpa,data=ccm,annee=YEAR,month=6,anneeasfactor=TRUE)$pred.set
data_for_pred$annee<-as.numeric(as.character(data_for_pred$annee))
ccm$pred_mpa<-predict(mpa,data_for_pred,type='response')
ccm$mdxmpa<-ccm$pred_d*ccm$pred_mpa

ers$pred_d<-predict(md,fn_pred.set(mod=md,data=ers,annee=YEAR,month=6)$pred.set,type='response')
ers$pred_mpa<-predict(mpa,fn_pred.set(mpa,ers,YEAR,6)$pred.set,type='response')
ers$mdxmpa<-ers$pred_d*ers$pred_mpa

# Calcul des largeurs
load(file=str_c(datawd,"/dataEDAccm/predictions/riverwidthmodel",".Rdata"))
# loads lm_rw linear model for river width and ers_station
ccm$uga<-"Meuse"
ccm$uga<-as.factor(ccm$uga)
levels(ccm$uga)<-levels(ers_station$uga)[7]
ccm$riverwidth<-exp(predict(lm_rw,ccm,type="response"))  
ccm$riverarea<-(ccm$riverwidth*ccm$shape_leng)
# riverwidth (m)
ccm$riverareakm<-(ccm$riverwidth*ccm$shape_leng)/10^6   #(riverwidth (m) * shape_leng (m))/10^6 -->km²
ccm$nb_eel_per_segment<-ccm$pred_d*ccm$pred_mpa*ccm$riverarea/100  #Nb of eel per segment densities are calculated per 100 m2 

#############################
# Pour conditions pristines: Faire tourner avec 1980 et sauvegarder les résultats

####### Pour les résultats des prédictions par annnéees aller dans prediction tableau
# table_summary.tex par pays
# table_summary_ssb par sous bassins

###########################################################
#### Densité pour toutes les années
###########################################################
if (is.factor(ers$annee)){
	years<-unique(ers$annee)[order(unique(ers$annee))]
	anneeasfactor<-TRUE
} else {
	anneeasfactor<-FALSE
}
if(min(ers$annee)<=1980){
	years<-1980:max(ers$annee)
}else if(min(ers$annee>1980)){
	years<-min(ers$annee):max(ers$annee)
}
NbYear<-length(years)
# prediction for densities per river segment (lines) and year(columns)
ModelYear<-array(0,c(dim(ccm)[1],NbYear)) 
ModelYear_BE<-array(0,c(dim(ccm[(ccm$emu_coun_abrev=='BE')==TRUE,])[1],NbYear)) 
ModelYear_FR<-array(0,c(dim(ccm[(ccm$emu_coun_abrev=='FR')==TRUE,])[1],NbYear)) 
# ---------------------------------------
ModelYearS<-array(0,c(dim(ccm)[1],NbYear)) 
ModelYearS_BE<-array(0,c(dim(ccm[(ccm$emu_coun_abrev=='BE')==TRUE,])[1],NbYear)) # 1538 lignes
ModelYearS_FR<-array(0,c(dim(ccm[(ccm$emu_coun_abrev=='FR')==TRUE,])[1],NbYear)) # 968 lignes
# this is the calculation for the surface (S), so it will give us abundances per wso1 and year
# Now we will calculate the densities and abundances to fill into the previously defined matrix
for (i in 1:NbYear){
	year<-years[i]
	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
	ccm$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=ccm,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
	ccm$pred_d_pa<-ccm$pred_d*ccm$pred_pa
	ModelYear[,i]<-ccm$pred_d_pa	
	ModelYear_BE[,i]<-ccm$pred_d_pa[ccm$emu_coun_abrev=='BE']
	ModelYear_FR[,i]<-ccm$pred_d_pa[ccm$emu_coun_abrev=='FR']
	ModelYearS[,i]<-ccm$pred_d_pa/100*ccm$riverarea  # per 100m2
	ModelYearS_BE[,i]<-ccm$pred_d_pa[ccm$emu_coun_abrev=='BE']/100*ccm$riverarea[ccm$emu_coun_abrev=='BE']
	ModelYearS_FR[,i]<-ccm$pred_d_pa[ccm$emu_coun_abrev=='FR']/100*ccm$riverarea[ccm$emu_coun_abrev=='FR']
	ModelYearS<-as.data.frame(ModelYearS)
	ModelYearS_BE<-as.data.frame(ModelYearS_BE)
	ModelYearS_FR<-as.data.frame(ModelYearS_FR)
	colnames(ModelYearS)<-years  # dim 2512 34
	colnames(ModelYearS_BE)<-years # dim 1538 34
	colnames(ModelYearS_FR)<-years # dim 968 34
}

ModelYearCCM<-cbind(ccm,ModelYear) # to know to which wso correspond the above calculated data
ModelYear_BECCM<-cbind(ccm[(ccm$emu_coun_abrev=='BE')==TRUE,],ModelYear_BE)
ModelYear_FRCCM<-cbind(ccm[(ccm$emu_coun_abrev=='FR')==TRUE,],ModelYear_FR)
save(ModelYearCCM,file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCM",secteur,".RData",sep=""))
ModelYearCCMS<-cbind(ccm,ModelYearS)
ModelYearS_BECCM<-cbind(ccm[(ccm$emu_coun_abrev=='BE')==TRUE,],ModelYearS_BE)
ModelYearS_FRCCM<-cbind(ccm[(ccm$emu_coun_abrev=='FR')==TRUE,],ModelYearS_FR)
save(ModelYearCCMS,file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCMS",secteur,".RData",sep=""))
# load(file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCM",secteur,".RData",sep=""))
# load(file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCMS",secteur,".RData",sep=""))

#####Graphes#########
##Total number of Yellow eel per year#######
# melange BE et Total
##########################################
#png(filename = str_c(imgwd,"figure_modelyears",".png"))
png(filename=paste(imgwd,"figure_modelyears.png",sep=""))
par("mar"=c(5.1,4.1,1,4.1))
plot(colSums(ModelYearS,na.rm=TRUE)/1000,type="l",cex=0.8,xaxt="n",
		ylab="Number of yellow eel * 1000",xlab="Years",las=3,
		ylim=c(0,max(colSums(ModelYearS,na.rm=TRUE)/1000)))
points(colSums(ModelYearS,na.rm=TRUE)/1000,type="p",las=1,cex=0.8,pch="+")
axis(1, at=1:dim(ModelYearS)[2],labels = as.character(years),cex.lab=0.65)
tick<-pretty(colSums(ModelYearS,na.rm=TRUE)/1000*0.05)
ticky<-tick/0.05
axis(side=4, at=ticky,labels=tick,cex.lab=0.65)
mtext("silver eel *1000", side = 4, line = 2, cex = par("cex.lab"))
points(colSums(ModelYearS_BE/1000,na.rm=TRUE),type="l",las=3,col="red")
points(colSums(ModelYearS_BE/1000,na.rm=TRUE),type="p",las=1,cex=0.8,pch="+",col="red")
points(colSums(ModelYearS_FR/1000,na.rm=TRUE),type="l",las=3,col="green")
points(colSums(ModelYearS_FR/1000,na.rm=TRUE),type="p",las=1,cex=0.8,pch="+",col="green")
text(2,25,"FR",col="lawngreen")
text(2,100,"BE",col="red")
dev.off()

## Ici j au mis en toogle to comment car ça deconne il me met pas les xlab et ylab si je relance pas la fonction depuis predictionfunction.R
#png(filename = str_c(imgwd,"figure_modelyears_barplot",".png"))
#funresponsecurvemodelyears()
#dev.off()

#############Total number of Silver eel per year######
#x11(width=7.5,height=5);
#par(mar=c(2.5,6,1,1))
#plot(colSums(ModelYearS,na.rm=TRUE)*0.05,col="blue",type="l",ylab="Number of silver eel",xaxt="n",xlab="")
#points(colSums(ModelYearS,na.rm=TRUE)*0.05,type="p",las=1,cex=0.8,pch="+",col="darkblue")
#axis(1, at=1:dim(ModelYearS)[2],labels = years,cex.lab=0.65)
#dev.off()
###############Number of yellow eel per 100m²###########
#x11(width=7.5,height=5);
#par(mar=c(2.5,4,1,1))
#plot(100*colSums(ModelYearS,na.rm=TRUE)/sum(ccm$riverarea,na.rm=TRUE),type="l",col="black",ylab=iconv("Nb of Yellow eel per 100m²","UTF8"))
#dev.off()
###############Number of silver eel per 100 m²##########
##x11()
#plot(100*colSums(ModelYearS,na.rm=TRUE)*0.05/sum(ccm$riverarea),type="l",col="blue",ylab=iconv("Nb of Silver eel per 100m²","UTF8"))
#N_yellow_eel<-colSums(ModelYearS,na.rm=TRUE)
##dev.off()
#save(N_yellow_eel, file=paste(datawd,"/dataEDAccm/predictions/Nyelloweel",secteur,".RData",sep=""))



###################################################
### code chunk number 12: map_riverwidth (eval = FALSE)
###################################################
## # basé sur object je repasse dans l'object
## ccm1<-ccm
## load(file=paste(datawd,"/dataEDAccm/ccm_Meuse.RData",sep=""))
## ccm@data<-ccm1
## map(ccm,bv="Meuse",
## 		var="riverwidth",
## 		zoom=6,
## 		loct=c(0.05,0.9),#loct coefficients de positionnement de la légende des percentiles
## 		loc=c(0.2,0.2), 
## 		mycut=c(2,3,5,10,30),
## 		palette="YlOrRd")  
## 
## ccm<-ccm1
## rm(ccm1)


###################################################
### code chunk number 13: prediction_density_pristine_tables (eval = FALSE)
###################################################
## # J'ai sauvegardé en FALSE une fois les Tex déjà fait.
## # Il y a le script pour une table belgique et une table France  
## # IL faut lancer le script suivant le ccmP soit BE soit FR
## YEAR=1980
## ccmP<-ccm
## ccmP$cs_height<-0
## #############
## ###################
## form_md
## data_for_pred<-fn_pred.set(mod=md,data=ccmP,annee=YEAR,month=6,anneeasfactor=TRUE)$pred.set
## data_for_pred$annee<-as.numeric(as.character(data_for_pred$annee))
## ccmP$pred_d<-predict(md,data_for_pred,type='response')
## data_for_pred<-fn_pred.set(mod=mpa,data=ccmP,annee=YEAR,month=6,anneeasfactor=TRUE)$pred.set
## data_for_pred$annee<-as.numeric(as.character(data_for_pred$annee))
## ccmP$pred_mpa<-predict(mpa,data_for_pred,type='response')
## ccmP$mdxmpa<-ccmP$pred_d*ccmP$pred_mpa
## 
## ers$pred_d<-predict(md,fn_pred.set(mod=md,data=ers,annee=YEAR,month=6)$pred.set,type='response')
## ers$pred_mpa<-predict(mpa,fn_pred.set(mpa,ers,YEAR,6)$pred.set,type='response')
## ers$mdxmpa<-ers$pred_d*ers$pred_mpa
## 
## # Calcul des largeurs
## load(file=str_c(datawd,"/dataEDAccm/predictions/riverwidthmodel",".Rdata"))
## # loads lm_rw linear model for river width and ers_station
## ccmP$uga<-"Meuse"
## ccmP$uga<-as.factor(ccmP$uga)
## levels(ccmP$uga)<-levels(ers_station$uga)[7]
## ccmP$riverwidth<-exp(predict(lm_rw,ccmP,type="response"))  
## ccmP$riverarea<-(ccmP$riverwidth*ccmP$shape_leng)
## # riverwidth (m)
## ccmP$riverareakm<-(ccmP$riverwidth*ccmP$shape_leng)/10^6   #(riverwidth (m) * shape_leng (m))/10^6 -->km²
## ccmP$nb_eel_per_segment<-ccmP$pred_d*ccmP$pred_mpa*ccmP$riverarea/100  #Nb of eel per segment densities are calculated per 100 m2 
## 
## ssbassins<-sqldf("select * from belge.sous_bassin")
## ssbassins<-ssbassins[!is.na(ssbassins[,3])==TRUE,]# régions wso1_id
## ccmP<-merge(ccmP,ssbassins,by="wso1_id") # nrow(ccmP) 2390
## #ccmP$nb_eel_per_segment # abondances anguilles wso1_id
## listresult<-list()
## require('dplyr')
## ccmP$emu_coun_abrev<-as.factor(ccmP$emu_coun_abrev)
## ccmP0<-ccmP
## # Lancer l'un des deux pour avoir la table Belgique ou France 
## ccmP<-ccmP0[ccmP0$emu_coun_abrev=='BE',]
## 
## ########################################################
## listresult[["nbyellowtotal"]]<-sum(ccmP$nb_eel_per_segment,na.rm=T) # 96114.96 /14761.39 /131853.5
## listresult[["nbyellowemu"]]<-as.data.frame(select(ccmP,nb_eel_per_segment,emu_name_short)%.% group_by(emu_name_short)%.%summarize(Nb_yellow_eel=sum(nb_eel_per_segment,na.rm=T)))
## listresult[["nbyellowssb"]]<-as.data.frame(select(ccmP,nb_eel_per_segment,ss_bassin)%.% group_by(ss_bassin)%.%summarize(Nb_yellow_eel=sum(nb_eel_per_segment,na.rm=T)))			  						  
## listresult[["riverareakmemu"]]<-as.data.frame(select(ccmP,riverareakm,emu_name_short)%.% group_by(emu_name_short)%.%summarize(riverareakm=sum(riverareakm,na.rm=T)))
## listresult[["riverareakmssb"]]<-as.data.frame(select(ccmP,riverareakm,ss_bassin)%.% group_by(ss_bassin)%.%summarize(riverareakm=sum(riverareakm,na.rm=T)))
## listresult[["nbsilvertotal"]]<-sum(ccmP$nb_eel_per_segment,na.rm=T)*0.05 # 738.0693
## listresult[["densityper100m2"]]<-mean(ccmP$mdxmpa,na.rm=T) # 0.17276 anguille jaune / 100 m² densite moyenne predite
## listresult[["densityper100m2emu"]]<-as.data.frame(select(ccmP,mdxmpa,emu_name_short,na.rm=T)%.% group_by(emu_name_short)%.%summarize(densityper100m2=mean(mdxmpa,na.rm=T)))
## listresult[["densityper100m2ssb"]]<-as.data.frame(select(ccmP,mdxmpa,ss_bassin,na.rm=T)%.% group_by(ss_bassin)%.%summarize(densityper100m2=mean(mdxmpa,na.rm=T)))
## 
## print(select(ccmP,riverarea,emu_coun_abrev)%.% group_by(emu_coun_abrev)%.%summarize(surface=sum(ccmP$riverarea)))
## print(select(ccmP,riverarea,ss_bassin)%.% group_by(ss_bassin)%.%summarize(surface=sum(ccmP$riverarea)))
## 
## ## Silver eel (*0.05) by surface: 
## #print(sum(ccmP$riverarea)/10^6) # water surface area in km2
## #print(sum(ccmP$riverareakm,na.rm=T)) #déjà en 55.63351 km²
## #print("number of siver eel per 100 m²")
## #print(100*sum(ccmP$nb_eel_per_segment,na.rm=T)*0.05/sum(ccmP$riverarea,na.rm=T)) # 0.008638225 anguille argentée pour 100 m²
## #print(select(ccmP,nb_eel_per_segment,emu_coun_abrev,na.rm=T)%.% group_by(emu_coun_abrev)%.%summarize(Nb_yellow_eel=100*sum(nb_eel_per_segment,na.rm=T)*0.05/sum(ccmP$riverarea)))
## 
## listresult[["riverareakmtotal"]]<-sum(ccmP$riverareakm,na.rm=T)
## 
## # 1174 lignes
## #TABLE PAR SS-BASSINS BE:
## table_summary<-merge(listresult[["riverareakmssb"]],listresult[["nbyellowssb"]],by="ss_bassin")
## table_summary$Nb_silver_eel=table_summary$Nb_yellow_eel*0.05
## table_summary[nrow(table_summary)+1,]<-NA
## table_summary[nrow(table_summary),c(2,3,4)]<-colSums(table_summary[,c(2,3,4)],na.rm=TRUE)
## table_summary[nrow(table_summary),1]<-"All"
## table_summary[,c(3,4)]<-round(table_summary[,c(3,4)])
## table_summary[,2]<-round(table_summary[,2],3)
## table_summary<-merge(table_summary,listresult[["densityper100m2ssb"]],all.x=TRUE)[c(2:13,1),]
## table_summary[nrow(table_summary),5]<-listresult[["densityper100m2"]] # la moyenne des lignes du tableau n'est pas la moyenne totale
## table_summary[,5]<-round(table_summary[,5],3)
## table_summary[order(table_summary[,3],decreasing=FALSE),] 
## colnames(table_summary)<-c("Sub-basin","River area (km2)","Yellow eel","Silver eel","Density (eel.100m-2)")
## xtable_summary <- xtable(x = table_summary, 
## 		label = "table_prist_BE",
## 		digits=c(0,0,2,0,0,3),
## 		caption = c(str_c("Water surface and eel abundance in Belgian sub-basins, predictions for year ",YEAR),str_c("Predictions for BE",YEAR)))
## align(xtable_summary)<- c("l","l","r","r","r","r")
## hlines <- c(-1,0,nrow(table_summary)-1,nrow(table_summary))
## o<-print(xtable_summary, file = str_c(ddatawd,"/table_summary_ssb_BE_",YEAR,".tex"), 
## 		table.placement = "htbp",
## 		caption.placement = "bottom",
## 		NA.string = "",
## 		include.rownames=FALSE,
## 		hline.after = hlines)	
## 
## #TABLE PAR SS-BASSINS FR:
## ccmP<-ccmP0[ccmP0$emu_coun_abrev=='FR',]
## listresult[["nbyellowtotal"]]<-sum(ccmP$nb_eel_per_segment,na.rm=T) # 96114.96 /14761.39 /131853.5
## listresult[["nbyellowemu"]]<-as.data.frame(select(ccmP,nb_eel_per_segment,emu_name_short)%.% group_by(emu_name_short)%.%summarize(Nb_yellow_eel=sum(nb_eel_per_segment,na.rm=T)))
## listresult[["nbyellowssb"]]<-as.data.frame(select(ccmP,nb_eel_per_segment,ss_bassin)%.% group_by(ss_bassin)%.%summarize(Nb_yellow_eel=sum(nb_eel_per_segment,na.rm=T)))			  						  
## listresult[["riverareakmemu"]]<-as.data.frame(select(ccmP,riverareakm,emu_name_short)%.% group_by(emu_name_short)%.%summarize(riverareakm=sum(riverareakm,na.rm=T)))
## listresult[["riverareakmssb"]]<-as.data.frame(select(ccmP,riverareakm,ss_bassin)%.% group_by(ss_bassin)%.%summarize(riverareakm=sum(riverareakm,na.rm=T)))
## listresult[["nbsilvertotal"]]<-sum(ccmP$nb_eel_per_segment,na.rm=T)*0.05 # 738.0693
## listresult[["densityper100m2"]]<-mean(ccmP$mdxmpa,na.rm=T) # 0.17276 anguille jaune / 100 m² densite moyenne predite
## listresult[["densityper100m2emu"]]<-as.data.frame(select(ccmP,mdxmpa,emu_name_short,na.rm=T)%.% group_by(emu_name_short)%.%summarize(densityper100m2=mean(mdxmpa,na.rm=T)))
## listresult[["densityper100m2ssb"]]<-as.data.frame(select(ccmP,mdxmpa,ss_bassin,na.rm=T)%.% group_by(ss_bassin)%.%summarize(densityper100m2=mean(mdxmpa,na.rm=T)))
## print(select(ccmP,riverarea,emu_coun_abrev)%.% group_by(emu_coun_abrev)%.%summarize(surface=sum(ccmP$riverarea)))
## print(select(ccmP,riverarea,ss_bassin)%.% group_by(ss_bassin)%.%summarize(surface=sum(ccmP$riverarea)))
## listresult[["riverareakmtotal"]]<-sum(ccmP$riverareakm,na.rm=T)
## 
## table_summary<-merge(listresult[["riverareakmssb"]],listresult[["nbyellowssb"]],by="ss_bassin")
## table_summary$Nb_silver_eel=table_summary$Nb_yellow_eel*0.05
## table_summary[nrow(table_summary)+1,]<-NA
## table_summary[nrow(table_summary),c(2,3,4)]<-colSums(table_summary[,c(2,3,4)],na.rm=TRUE)
## table_summary[nrow(table_summary),1]<-"All"
## table_summary[,c(3,4)]<-round(table_summary[,c(3,4)])
## table_summary[,2]<-round(table_summary[,2],3)
## table_summary<-merge(table_summary,listresult[["densityper100m2ssb"]],all.x=TRUE)[c(2:7,1),]
## table_summary[nrow(table_summary),5]<-listresult[["densityper100m2"]] # la moyenne des lignes du tableau n'est pas la moyenne totale
## table_summary[,5]<-round(table_summary[,5],3)
## colnames(table_summary)<-c("Sub-basin","River area (km2)","Yellow eel","Silver eel","Density (eel.100m-2)")
## xtable_summary <- xtable(x = table_summary, 
## 		label = "table_prist_FR",
## 		digits=c(0,0,2,0,0,3),
## 		caption = c(str_c("Water surface and eel abundance in differents French sub-basins, predictions for year ",YEAR),str_c("Predictions for FR",YEAR)))
## align(xtable_summary)<- c("l","l","r","r","r","r")
## hlines <- c(-1,0,nrow(table_summary)-1,nrow(table_summary))
## o<-print(xtable_summary, file = str_c(ddatawd,"/table_summary_ssb_FR_",YEAR,".tex"), 
## 		table.placement = "htbp",
## 		caption.placement = "bottom",
## 		NA.string = "",
## 		include.rownames=FALSE,
## 		hline.after = hlines)	
## YEAR=2013


###################################################
### code chunk number 14: predictions_tableaux (eval = FALSE)
###################################################
## # je stocke tout dans une liste nommée listresult
## #ex pour afficher en latex sn(listresult[["nb_yellow_total"]])
## YEAR=2013
## ############ On choisis et on lace tout le script #########################
## # Une fois l'un fait il faut relancer le script de analyse 1 et prediction density premiere partie
## ccm0<-ccm
## ccm<-ccm0[ccm0$emu_coun_abrev=='BE',]
## 
## ###############################################
## ssbassins<-sqldf("select * from belge.sous_bassin")
## ssbassins<-ssbassins[!is.na(ssbassins[,3])==TRUE,]# régions wso1_id
## ccm<-merge(ccm,ssbassins,by="wso1_id") # nrow(ccm) 2390
## #ccm$nb_eel_per_segment # abondances anguilles wso1_id
## listresult<-list()
## require('dplyr')
## ccm$emu_coun_abrev<-as.factor(ccm$emu_coun_abrev)
## listresult[["nbyellowtotal"]]<-sum(ccm$nb_eel_per_segment,na.rm=T) # 96114.96 /14761.39 /131853.5
## listresult[["nbyellowemu"]]<-as.data.frame(select(ccm,nb_eel_per_segment,emu_name_short)%.% group_by(emu_name_short)%.%summarize(Nb_yellow_eel=sum(nb_eel_per_segment,na.rm=T)))
## listresult[["nbyellowssb"]]<-as.data.frame(select(ccm,nb_eel_per_segment,ss_bassin)%.% group_by(ss_bassin)%.%summarize(Nb_yellow_eel=sum(nb_eel_per_segment,na.rm=T)))			  						  
## listresult[["riverareakmemu"]]<-as.data.frame(select(ccm,riverareakm,emu_name_short)%.% group_by(emu_name_short)%.%summarize(riverareakm=sum(riverareakm,na.rm=T)))
## listresult[["riverareakmssb"]]<-as.data.frame(select(ccm,riverareakm,ss_bassin)%.% group_by(ss_bassin)%.%summarize(riverareakm=sum(riverareakm,na.rm=T)))
## listresult[["nbsilvertotal"]]<-sum(ccm$nb_eel_per_segment,na.rm=T)*0.05 # 738.0693
## listresult[["densityper100m2"]]<-mean(ccm$mdxmpa,na.rm=T) # 0.17276 anguille jaune / 100 m² densite moyenne predite
## listresult[["densityper100m2emu"]]<-as.data.frame(select(ccm,mdxmpa,emu_name_short,na.rm=T)%.% group_by(emu_name_short)%.%summarize(densityper100m2=mean(mdxmpa,na.rm=T)))
## listresult[["densityper100m2ssb"]]<-as.data.frame(select(ccm,mdxmpa,ss_bassin,na.rm=T)%.% group_by(ss_bassin)%.%summarize(densityper100m2=mean(mdxmpa,na.rm=T)))
## print(select(ccm,riverarea,emu_coun_abrev)%.% group_by(emu_coun_abrev)%.%summarize(surface=sum(ccm$riverarea)))
## print(select(ccm,riverarea,ss_bassin)%.% group_by(ss_bassin)%.%summarize(surface=sum(ccm$riverarea)))
## listresult[["riverareakmtotal"]]<-sum(ccm$riverareakm,na.rm=T)
## ###############################################################################################
## 
## #TABLE PAR SS-BASSINS BE:
## table_summary<-merge(listresult[["riverareakmssb"]],listresult[["nbyellowssb"]],by="ss_bassin")
## table_summary$Nb_silver_eel=table_summary$Nb_yellow_eel*0.05
## table_summary[nrow(table_summary)+1,]<-NA
## table_summary[nrow(table_summary),c(2,3,4)]<-colSums(table_summary[,c(2,3,4)],na.rm=TRUE)
## table_summary[nrow(table_summary),1]<-"All"
## table_summary[,c(3,4)]<-round(table_summary[,c(3,4)])
## table_summary[,2]<-round(table_summary[,2],3)
## table_summary<-merge(table_summary,listresult[["densityper100m2ssb"]],all.x=TRUE)[c(2:11,1),]
## table_summary[nrow(table_summary),5]<-listresult[["densityper100m2"]] # la moyenne des lignes du tableau n'est pas la moyenne totale
## table_summary[,5]<-round(table_summary[,5],3)
## table_summary[order(table_summary[,3],decreasing=FALSE),] 
## colnames(table_summary)<-c("Sub-basin","River area (km2)","Yellow eel","Silver eel","Density (eel.100m-2)")
## xtable_summary <- xtable(x = table_summary, 
## 		digits=c(0,0,2,0,0,3),
## 		label = "table_summary_ssb_BE",
## 		caption = c(str_c("Water surface and eel abundance in differents Belgian sub-basins, predictions for year ",YEAR),str_c("Predictions for BE",YEAR)))
## align(xtable_summary)<- c("l","l","r","r","r","r")
## hlines <- c(-1,0,nrow(table_summary)-1,nrow(table_summary))
## o<-print(xtable_summary, file = str_c(ddatawd,"/table_summary_ssb_BE_",YEAR,".tex"), 
## 		table.placement = "htbp",
## 		caption.placement = "bottom",
## 		NA.string = "",
## 		include.rownames=FALSE,
## 		hline.after = hlines)	
## ###############################################################################################
## ccm<-ccm0[ccm0$emu_coun_abrev=='FR',]
## ###############################################
## ssbassins<-sqldf("select * from belge.sous_bassin")
## ssbassins<-ssbassins[!is.na(ssbassins[,2])==TRUE,]# régions wso1_id
## ccm<-merge(ccm,ssbassins,by="wso1_id") # nrow(ccm) 2390
## #ccm$nb_eel_per_segment # abondances anguilles wso1_id
## listresult<-list()
## require('dplyr')
## ccm$emu_coun_abrev<-as.factor(ccm$emu_coun_abrev)
## listresult[["nbyellowtotal"]]<-sum(ccm$nb_eel_per_segment,na.rm=T) # 96114.96 /14761.39 /131853.5
## listresult[["nbyellowemu"]]<-as.data.frame(select(ccm,nb_eel_per_segment,emu_name_short)%.% group_by(emu_name_short)%.%summarize(Nb_yellow_eel=sum(nb_eel_per_segment,na.rm=T)))
## listresult[["nbyellowssb"]]<-as.data.frame(select(ccm,nb_eel_per_segment,ss_bassin)%.% group_by(ss_bassin)%.%summarize(Nb_yellow_eel=sum(nb_eel_per_segment,na.rm=T)))			  						  
## listresult[["riverareakmemu"]]<-as.data.frame(select(ccm,riverareakm,emu_name_short)%.% group_by(emu_name_short)%.%summarize(riverareakm=sum(riverareakm,na.rm=T)))
## listresult[["riverareakmssb"]]<-as.data.frame(select(ccm,riverareakm,ss_bassin)%.% group_by(ss_bassin)%.%summarize(riverareakm=sum(riverareakm,na.rm=T)))
## listresult[["nbsilvertotal"]]<-sum(ccm$nb_eel_per_segment,na.rm=T)*0.05 # 738.0693
## listresult[["densityper100m2"]]<-mean(ccm$mdxmpa,na.rm=T) # 0.17276 anguille jaune / 100 m² densite moyenne predite
## listresult[["densityper100m2emu"]]<-as.data.frame(select(ccm,mdxmpa,emu_name_short,na.rm=T)%.% group_by(emu_name_short)%.%summarize(densityper100m2=mean(mdxmpa,na.rm=T)))
## listresult[["densityper100m2ssb"]]<-as.data.frame(select(ccm,mdxmpa,ss_bassin,na.rm=T)%.% group_by(ss_bassin)%.%summarize(densityper100m2=mean(mdxmpa,na.rm=T)))
## print(select(ccm,riverarea,emu_coun_abrev)%.% group_by(emu_coun_abrev)%.%summarize(surface=sum(ccm$riverarea)))
## print(select(ccm,riverarea,ss_bassin)%.% group_by(ss_bassin)%.%summarize(surface=sum(ccm$riverarea)))
## listresult[["riverareakmtotal"]]<-sum(ccm$riverareakm,na.rm=T)
## ###############################################################################################
## 
## #TABLE PAR SS-BASSINS FR:
## table_summary<-merge(listresult[["riverareakmssb"]],listresult[["nbyellowssb"]],by="ss_bassin")
## table_summary$Nb_silver_eel=table_summary$Nb_yellow_eel*0.05
## table_summary[nrow(table_summary)+1,]<-NA
## table_summary[nrow(table_summary),c(2,3,4)]<-colSums(table_summary[,c(2,3,4)],na.rm=TRUE)
## table_summary[nrow(table_summary),1]<-"All"
## table_summary[,c(3,4)]<-round(table_summary[,c(3,4)])
## table_summary[,2]<-round(table_summary[,2],3)
## table_summary<-merge(table_summary,listresult[["densityper100m2ssb"]],all.x=TRUE)[c(2:6,1),]
## table_summary[nrow(table_summary),5]<-listresult[["densityper100m2"]] # la moyenne des lignes du tableau n'est pas la moyenne totale
## table_summary[,5]<-round(table_summary[,5],3)
## table_summary[order(table_summary[,3],decreasing=FALSE),] 
## colnames(table_summary)<-c("Sub-basin","River area (km2)","Yellow eel","Silver eel","Density (eel.100m-2)")
## xtable_summary <- xtable(x = table_summary, 
## 		digits=c(0,0,2,0,0,3),
## 		label = "table_summary_ssb_FR",
## 		caption = c(str_c("Water surface and eel abundance in differents French sub-basins, predictions for year ",YEAR),str_c("Predictions for FR",YEAR)))
## align(xtable_summary)<- c("l","l","r","r","r","r")
## hlines <- c(-1,0,nrow(table_summary)-1,nrow(table_summary))
## o<-print(xtable_summary, file = str_c(ddatawd,"/table_summary_ssb_FR_",YEAR,".tex"), 
## 		table.placement = "htbp",
## 		caption.placement = "bottom",
## 		NA.string = "",
## 		include.rownames=FALSE,
## 		hline.after = hlines)	
## ccm<-ccm0
## #nrow(ccm)


###################################################
### code chunk number 15: Parameters_bio_mortality
###################################################

##### Caractéristiques biologique de l'anguille
# Ici on a récupéré les valeurs utilisé pour EDA France, aucun travail a été fait pour avoir ces paramères sur la Meuse
# source("EDAccm/prediction_1_dbeel_parm.R")
t<-YEAR # L'année qu'on peux faire varier du coup suivant ce qu'on veut
M<-0.1386
Lifespan<-16  #Le durée moyenne de vie d'une anguille sur le cours d'eau
Lyellow<-8   # Age moyen de capture de l'anguille
wglass<-0.33*10^-3 #kg -- Poid moyen d'une civelle
wyellow<-300*10^-3   #kg -- Poid moyen d'une anguille jaune
wsilver<-0.800  #kg -- Poid moyen d'une anguille argenté
YglassTemps<-t-Lifespan # 
YellowTemps<-t-Lifespan+Lyellow #
yglass<-0 # Du coup on a 0 captures anguillettes
yyellow_BE<-54636*wyellow #kg source WKEPEMP p227
yyellow_FR<-6314.534*wyellow  # on a considéré que yyellowBE/BpotBE=yyellowFR/BpotFR =214.75587*(54635/1858.124)
ysilver<-0 # 0 captures anguille argentés # 9 tonnes mais on sait pas ou
tausilver_FR<- 0.57 
tausilver_BE<- 0.5 # source (70% plan de gestion, 50% france, répartition anguilles + aval => mortalité plus faible
tauminuslambdayellow<-Lifespan-Lyellow #

############################################################################

### Table des données biologiques utilisées;
Parameters<-c("Year","M(Natural mortality)","Life river (years)","Age catch (years)",
		"Weigth glass eel (Kg)", "Weigth yellow eel (Kg)","Weigth silver eel (Kg)",
		"glass eel catch","yellow and silver eel catch","Mortality turbines (%)")
Values_BE<-c(2012,0.1386,16,8,0.33,0.3,0.8,0,54636,0.5)
Values_FR<-c(2012,0.1386,16,8,0.33,0.3,0.8,0,6314,0.57)
PV <- data.frame(Parameters,Values_BE,Values_FR)
PV$Values_BE<-formatC(PV$Values_BE,digits=3,format="fg")
PV$Values_FR<-formatC(PV$Values_FR,digits=3,format="fg")
colnames(PV)=c("Parameters","Belgium","France")
xPV <- xtable(x = PV, 
		label = "parameters",
		caption = c("Parameters used to predict escapement","parameters"))
align(xPV)<- c("l","l","r","r")
o<-print(xPV, file = str_c(ddatawd,"/parameters.tex"), 
		table.placement = "htbp",
		caption.placement = "bottom",
		NA.string = "",
		include.rownames=FALSE)	


###################################################
### code chunk number 16: prediction_1_escapement_FR_BE (eval = FALSE)
###################################################
## ################ Bcurrent #######################################
## tausilver<-
## Bpot<-(colSums(ModelYearS,na.rm=TRUE)*0.05*wsilver)
## Bcurrent<-Bpot*(1-tausilver)-ysilver # Bcurrent 2013
## ##########  Bbest ############################
## #Sans l'effet barrage et l'effet champs mai du coup dans notre cas que l'effet barrage 
## years<-1980:max(ers$annee)
## NbYear<-length(years)
## ccm0<-ccm
## model_var_md<-fn_pred.set(mod=md,data=ccm0)$the_terms
## model_var_mpa<-fn_pred.set(mod=mpa,data=ccm0)$the_terms
## model_var<-unique(c(model_var_md,model_var_mpa))
## fnsetdefault<-function(var,default,dmv){
## 	if (var%in%colnames(dmv)) dmv[,var]<-default 
## 	dmv}
## ccm0<-fnsetdefault("cs_height",0,ccm0)
## ModelYear0S<-array(0,c(dim(ccm0)[1],NbYear))
## for(i in 1:length(years)){
## 	year<-years[i]
## 	ccm0$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm0,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
## 	ccm0$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=ccm0,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
## 	ccm0$pred_d_pa<-ccm0$pred_d*ccm0$pred_pa
## 	ModelYear0S[,i]<-ccm0$pred_d_pa*ccm$riverarea/100}
## #...........................................................;
## Bbest<-colSums(ModelYear0S,na.rm=T)*0.05*wsilver+
## 		yglass*(wsilver/wyellow)*exp(-M*Lifespan)+
## 		yyellow*(wsilver/wyellow)*exp(-M*(Lifespan-Lyellow))
## print(Bbest[length(Bbest)]) ## Bbest 2013
## ############# B pristine ##########################
## B0<-mean(Bbest[1:10])
## print(B0)
## ############ Représentation graphiques des 3Bs ##############
## ##Bcurrent, Bbest, Bo on the same graph
## #x11(width=7.5,height=5);
## #par(mar=c(2.5,4.5,1,1))
## #dev.print(pdf(file=str_c(imgwd,"/pcfrance.png"),width=7,height=7))	
## #png(filename=paste(imgwd,"/3Bs.png",sep=""))
## #plot(Bcurrent,col="red",type="l",ylab="Bcurrent, Bbest, Bpristine (B0) in kg",xaxt="n",ylim=c(0,max(Bbest,na.rm=T)),yaxs="i",lwd=2)
## #points(Bcurrent,type="p",las=1,cex=0.8,pch="+",col="red")
## #points(Bbest,type="l",las=1,cex=0.8,col="blue",lwd=2)
## #points(Bbest,type="p",las=1,cex=0.8,pch="+",col="blue")
## #points(B0,type="l",las=1,cex=0.8,col="black",lwd=2)
## #points(B0,type="p",las=1,cex=0.8,pch="+",col="black")
## #text(53,6000,"Bcurrent",col="red")
## #text(53,18000,"Bbest",col="blue")
## #text(53,22000,"B0",col="black")
## #abline(h=21452.13)
## #axis(1, at=1:length(1980:max(ers$annee)),labels = as.character(51:max(ers$annee)),cex.lab=0.65)
## #dev.off()


###################################################
### code chunk number 17: prediction_1_escapment_Belgique
###################################################
################ Bpot # Bcurrent #######################################
Bpot_BE<-(colSums(ModelYearS_BE,na.rm=TRUE)*0.05*wsilver)
Bcurrent_BE<-Bpot_BE*(1-tausilver_BE)-ysilver # Bcurrent 2013
##########  Bbest ############################
#Sans l'effet barrage et l'effet champs mai du coup dans notre cas que l'effet barrage 
years<-1980:max(ers$annee)
NbYear<-length(years)
ccm0<-ccm
model_var_md<-fn_pred.set(mod=md,data=ccm0)$the_terms
model_var_mpa<-fn_pred.set(mod=mpa,data=ccm0)$the_terms
model_var<-unique(c(model_var_md,model_var_mpa))
fnsetdefault<-function(var,default,dmv){
	if (var%in%colnames(dmv)) dmv[,var]<-default 
	dmv}
ccm0<-fnsetdefault("cs_height",0,ccm0)
ModelYear0S_BE<-array(0,c(dim(ccm[(ccm0$emu_coun_abrev=='BE')==TRUE,])[1],NbYear)) 
for(i in 1:length(years)){
	year<-years[i]
	ccm0$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm0,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
	ccm0$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=ccm0,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
	ccm0$pred_d_pa<-ccm0$pred_d*ccm0$pred_pa
	ModelYear0S_BE[,i]<-ccm0$pred_d_pa[ccm0$emu_coun_abrev=='BE']/100*ccm0$riverarea[ccm0$emu_coun_abrev=='BE']
}
colnames(ModelYearS_BE)<-years
#...........................................................;
Bbest_BE<-colSums(ModelYear0S_BE,na.rm=T)*0.05*wsilver+
		yglass*(wsilver/wyellow)*exp(-M*Lifespan)+
		yyellow_BE*(wsilver/wyellow)*exp(-M*(Lifespan-Lyellow))
print(Bbest_BE[length(Bbest_BE)]) ## Bbest 2013
############# B pristine ##########################
B0_BE<-mean(Bbest_BE[1:10])
print(B0_BE)
############ Représentation graphiques des 3Bs ##############
#Bcurrent, Bbest, Bo on the same graph # egalement en toogle to comment car il est vilain si je le lance pas ligne par ligne


png(file=str_c(imgwd,"3BsBE.png"),width=600,height=400)
par(mar=c(2.5,4.5,1,1))
plot(Bcurrent_BE,col="red",type="l",ylab="Bcurrent, Bbest, Bpristine (B0) in kg",xaxt="n",ylim=c(0,25000),yaxs="i",lwd=2)
points(Bcurrent_BE,type="p",las=1,cex=0.8,pch="+",col="red")
points(Bbest_BE,type="l",las=1,cex=0.8,col="blue",lwd=2)
points(Bbest_BE,type="p",las=1,cex=0.8,pch="+",col="blue")
points(B0_BE,type="l",las=1,cex=0.8,col="black",lwd=2)
points(B0_BE,type="p",las=1,cex=0.8,pch="+",col="black")
text(2,4000,"Bcurrent",col="red")
text(2,17000,"Bbest",col="blue")
text(2,22000,"B0",col="black")
abline(h=20210.22)
axis(1, at=1:length(1980:max(ers$annee)),labels = as.character(1980:max(ers$annee)),cex.lab=0.65)
# text(18,13000,"Do not trust this, \n missing data for catch!\n for illustration purpose only!", cex=2.5)
dev.off()

Indicators<-c('Bpot','Bcurrent','Bbest','B0')
Values<-c(print(Bpot_BE[length(Bpot_BE)]),print(Bcurrent_BE[length(Bcurrent_BE)]),print(Bbest_BE[length(Bbest_BE)]),print(B0_BE))
Values<-round(Values)
BsBE<-data.frame(Indicators,Values)
xBsBE <- xtable(x = BsBE, 
		digits=c(0,0,0),
		label = "TaBsBE",
		caption = str_c("Indicators of escapement for Belgium in 2013. The values are depending upon parameter choice. Do not trust this table!"))
align(xBsBE)<- c("l","l","r")
digit=c(0,0,0)
o<-print(xBsBE, file = str_c(ddatawd,"/3B_BE_2013.tex"), 
		table.placement = "htbp",
		caption.placement = "bottom",
		NA.string = "",
		include.rownames=FALSE)	


###################################################
### code chunk number 18: prediction_1_escapment_France
###################################################
################ Bcurrent #######################################
Bpot_FR<-(colSums(ModelYearS_FR,na.rm=TRUE)*0.05*wsilver)
Bcurrent_FR<-Bpot_FR*(1-tausilver_FR)-ysilver # Bcurrent 2013
##########  Bbest ############################
#Sans l'effet barrage et l'effet champs mai du coup dans notre cas que l'effet barrage 
years<-1980:max(ers$annee)
NbYear<-length(years)
ccm0<-ccm
model_var_md<-fn_pred.set(mod=md,data=ccm0)$the_terms
model_var_mpa<-fn_pred.set(mod=mpa,data=ccm0)$the_terms
model_var<-unique(c(model_var_md,model_var_mpa))
fnsetdefault<-function(var,default,dmv){
	if (var%in%colnames(dmv)) dmv[,var]<-default 
	dmv}
ccm0<-fnsetdefault("cs_height",0,ccm0)
ModelYear0S_FR<-array(0,c(dim(ccm[(ccm0$emu_coun_abrev=='FR')==TRUE,])[1],NbYear)) 
for(i in 1:length(years)){
	year<-years[i]
	ccm0$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm0,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
	ccm0$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=ccm0,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
	ccm0$pred_d_pa<-ccm0$pred_d*ccm0$pred_pa
	ModelYear0S_FR[,i]<-ccm0$pred_d_pa[ccm0$emu_coun_abrev=='FR']/100*ccm0$riverarea[ccm0$emu_coun_abrev=='FR']
}
colnames(ModelYearS_FR)<-years
#...........................................................;
Bbest_FR<-colSums(ModelYear0S_FR,na.rm=T)*0.05*wsilver+
		yglass*(wsilver/wyellow)*exp(-M*Lifespan)+
		yyellow_FR*(wsilver/wyellow)*exp(-M*(Lifespan-Lyellow))
print(Bbest_FR[length(Bbest_FR)]) ## Bbest 2013
############# B pristine ##########################
B0_FR<-mean(Bbest_FR[1:10])
print(B0_FR)
############ Représentation graphiques des 3Bs ##############
#Bcurrent, Bbest, Bo on the same graph # Idem toogle comment mais faudra changer les couleurs toutes pourrries
x11;
par(mar=c(2.5,4.5,1,1))
plot(Bcurrent_FR,col="red",type="l",ylab="Bcurrent, Bbest, Bpristine (B0) in kg",xaxt="n",ylim=c(0,3700),yaxs="i",lwd=2)
points(Bcurrent_FR,type="p",las=1,cex=0.8,pch="+",col="red")
points(Bbest_FR,type="l",las=1,cex=0.8,col="blue",lwd=2)
points(Bbest_FR,type="p",las=1,cex=0.8,pch="+",col="blue")
points(B0_FR,type="l",las=1,cex=0.8,col="black",lwd=2)
points(B0_FR,type="p",las=1,cex=0.8,pch="+",col="black")
text(2,500,"Bcurrent",col="red")
text(2,2400,"Bbest",col="blue")
text(2,3100,"B0",col="black")
abline(h=2907.282)
axis(1, at=1:length(1980:max(ers$annee)),labels = as.character(1980:max(ers$annee)),cex.lab=0.65)
# text(18,1500,"Do not trust this, \n missing data for catch!\n for illustration purpose only!", cex=2.5)
dev.print(png, file=str_c(imgwd,"3BsFR.png"),width=600,height=400)
dev.off()

Indicators<-c('Bpot','Bcurrent','Bbest','B0')
Values<-c(print(Bpot_FR[length(Bpot_FR)]),print(Bcurrent_FR[length(Bcurrent_FR)]),print(Bbest_FR[length(Bbest_FR)]),print(B0_FR))
Values<-round(Values)
BsFR<-data.frame(Indicators,Values)
xBsFR <- xtable(x = BsFR, 
		digits=c(0,0,0),
		label = "TaBsFR",
		caption = str_c("Indicators of escapement for France in 2013. The values are depending upon parameter choice. Do not trust this table!"))
align(xBsFR)<- c("l","l","r")
digit=c(0,0,0)
o<-print(xBsFR, file = str_c(ddatawd,"/3B_FR_2013.tex"), 
		table.placement = "htbp",
		caption.placement = "bottom",
		NA.string = "",
		include.rownames=FALSE)	


###################################################
### code chunk number 19: table_bpot (eval = FALSE)
###################################################
## 
## tabBpot<-data.frame(years,Bpot_BE,Bpot_FR)
## colnames(tabBpot)<-c("Year","Belgium","France")
## xtabBpot <- xtable(x = tabBpot, 
## 		label = "tabBpot",
## 		caption = str_c("Potential biomass \\gls{Bpotential} of silver eel (in kg per year) before downstream migration in Belgium and France"))
## align(xtabBpot)<- c("l","l","r","r")
## digit=c(0,0,0)
## o<-print(xtabBpot, file = str_c(ddatawd,"/tabBpot.tex"), 
## 		table.placement = "htbp",
## 		caption.placement = "bottom",
## 		NA.string = "",
## 		include.rownames=FALSE)	
## 


###################################################
### code chunk number 20: precodiagram_escapement_FR_BE (eval = FALSE)
###################################################
## ##############################################
## NA
## ##############################################
## # data for the precautionary diagram
## background<-function(Aminimum=0,Amaximum=6.5,Bminimum=1e-2){
## # the left of the graph is filled with polygons
## 	Bminimum<<-Bminimum
## 	Amaximum<<-Amaximum
## 	Aminimum<<-Aminimum
## 	B<-seq(Bminimum,0.4, length.out=30)
## 	Alim<-0.92
## 	Btrigger=0.4
## 	SumA<-Alim*(B/Btrigger) # linear decrease in proportion to B/Btrigger
## 	X<-c(B,rev(B))
## 	Ylowersquare<-c(SumA,rep(Aminimum,length(B)))
## 	df<-data.frame("B"=X,"SumA"=Ylowersquare,"color"="orange")
## 	Yuppersquare<-c(SumA,rep(Amaximum,length(B)))
## 	df<-rbind(df,	data.frame("B"=X,"SumA"=Yuppersquare,"color"="red"))
## 	df<-rbind(df,data.frame("B"=c(0.4,0.4,1,1),"SumA"=c(Aminimum,0.94,0.94,Aminimum),"color"="green")) # drawn clockwise from low left corner
## 	df<-rbind(df,data.frame("B"=c(0.4,0.4,1,1),"SumA"=c(0.94,Amaximum,Amaximum,0.94),"color"="orange1")) # drawn clockwise from low left corner
## 	return(df)
## }
## ######################"
## # Data for buble plot (must be in the same format)
## ############################
## ## here change the path to load .csv file
## #which(dat$annee==1995)
## emu<-"BE_Meus"
## emuname<-"Meuse"
## limits=c(0,1000)
## yyellowgraph<-yyellow+yyellow*rnorm(length(years))/3
## Bbestgraph<-colSums(ModelYear0S,na.rm=T)*0.05*wsilver+
## 			yglass*(wsilver/wyellow)*exp(-M*Lifespan)+
## 			yyellowgraph*(wsilver/wyellow)*exp(-M*(Lifespan-Lyellow))
## 	Bbestgraph	
## precodata<-data.frame(country="Belgium",
## 			emu_code="BE_Meus",
## 			year=years,
## 			bcurrent=Bcurrent/1000,
## 			bbest=Bbestgraph/1000,
## 			b0=B0/1000,
## 			stocked=NA,
## 			sumf=-log(Bpot/Bbestgraph),
## 			sumh=-log(tausilver),
## 			suma=-log(Bcurrent/Bbestgraph))
## 	precodata$pSpR=exp(-precodata$suma)
## 	precodata$pbiom=precodata$bcurrent/precodata$b0
## 	if (max(precodata$bbest,na.rm=TRUE)>limits[2]) limits[2]<-max(precodata$bbest,na.rm=TRUE)
## 	if (all(is.na(precodata$pbiom))|all(is.na(precodata$pSpR))) errortext<-"Missing data" else errortext<-""
## 	df<-background(Aminimum=0,Amaximum=6,Bminimum=5e-3)
## # Building the graph
## # http://had.co.nz/ggplot2/
## #symbol() =>adobe family  http://www.stat.auckland.ac.nz/~paul/R/CM/AdobeSym.html
## #italic() => en italique
## #tapper demo(plotmath) for list of possible formats
## 	graphics.off()
## 	x11(600,400)	
## 	g<-		ggplot(df)+
## 			theme_bw()+
## 			theme(legend.key = element_rect(colour = "white"))+
## 			geom_polygon(aes(x=B,y=SumA,fill=color),alpha=0.7)+
## 			scale_fill_identity(labels=NULL)+
## 			scale_x_continuous(name=expression(paste(bold("Spawner escapement")~ ~over(B,B0))),
## 					limits=c(Bminimum, 1),trans="log10",
## 					breaks=c(0.005,0.01,0.05,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1),
## 					labels=c("","1%","5%","10%","","","40%","","","","","","100%"))+ 
## 			scale_y_continuous(name=expression(paste(bold("Lifetime mortality")~ ~symbol("\123"),"A")),
## 					limits=c(Aminimum, Amaximum)) +		
## 			geom_point(data=precodata,aes(x=pbiom,y=suma,size=bbest,color=factor(year)),alpha=0.7)+	
## 			#scale_colour_manual(name="year",values=c("2008" = "lavender","2009" = "skyblue","2010" = "royalblue", "2011" = "darkblue"))+
## 			#scale_colour_discrete(name="year")+	
## 			scale_color_discrete(guide = 'none')+
## 			annotate("text",x=precodata$pbiom[c(1,11,21,31,length(years))],y=precodata$suma[c(1,11,21,31,length(years))],
## 					label=precodata$year[c(1,11,21,31,length(years))])+
## 			geom_path(data=precodata,aes(x=pbiom,y=suma))+	
## 			scale_size(name="B best (tons)",range = c(1, 25),limits=c(0,30))+
## 			#geom_text(aes(x=pbiom,y=suma,label=year,col=factor(year)),data=precodata,size=3,hjust=-0.3)+		
## 			annotate("text",x =  1, y = 0.92, label = "0.92",  parse = F, hjust=1,vjust=-1.1, size=3)+
## 			annotate("text",x =  1, y = 0.92, label = "Alim",  parse = F, hjust=1,vjust=1.1, size=3)+
## 			annotate("text",x =  0.4, y = 0, label = "Blim",  parse = F, hjust=0,vjust=-0.7, size=3,angle=90)+
## 			annotate("text",x =  0.4, y = 0, label = "Btrigger",  parse = F, hjust=0,vjust=1.1, size=3,angle=90)+
## 			annotate("text",x =  0.1, y = 2, label = errortext,  parse = F, hjust=1,vjust=1, size=5,col="white")+
## 			annotate("text",x =  Bminimum, y = 0, label = "100%",  parse = F, hjust=1, size=3)+
## 			annotate("text",x =  Bminimum, y = 1.2, label = "30%",  parse = F, hjust=1, size=3)+
## 			annotate("text",x =  Bminimum, y = 1.6, label = "20%",  parse = F, hjust=1, size=3)+
## 			annotate("text",x =  Bminimum, y = 2.3, label = "10%",  parse = F, hjust=1, size=3)+
## 			annotate("text",x =  Bminimum, y = 2.99, label = "5%",  parse = F, hjust=1, size=3)+
## 			annotate("text",x =  Bminimum, y = 4.6, label = "1%",  parse = F, hjust=1, size=3)+
## 			annotate("text",x =  Bminimum, y = 5.5, label = "%SPR",  parse = F, hjust=1,vjust=-1,size=3,angle=90)+
## 			annotate("text",x=0.05,y=3,label="Do not trust this, \n missing data for catch!\n for illustration purpose only!",alpha=0.5,size=12,angle=45)+			
## 			ggtitle(str_c("Precautionary diagram per EMU for emu ",emuname))
## 	print(g)
## 	dev.print(png, file=str_c(imgwd,"/pc",emu,".png"),width=600,height=400)
## 
## 


###################################################
### code chunk number 21: precodiagram_escapement_Belgique (eval = FALSE)
###################################################
## # data for the precautionary diagram
## background<-function(Aminimum=0,Amaximum=6.5,Bminimum=1e-2){
## # the left of the graph is filled with polygons
## 	Bminimum<<-Bminimum
## 	Amaximum<<-Amaximum
## 	Aminimum<<-Aminimum
## 	B<-seq(Bminimum,0.4, length.out=30)
## 	Alim<-0.92
## 	Btrigger=0.4
## 	SumA<-Alim*(B/Btrigger) # linear decrease in proportion to B/Btrigger
## 	X<-c(B,rev(B))
## 	Ylowersquare<-c(SumA,rep(Aminimum,length(B)))
## 	df<-data.frame("B"=X,"SumA"=Ylowersquare,"color"="orange")
## 	Yuppersquare<-c(SumA,rep(Amaximum,length(B)))
## 	df<-rbind(df,	data.frame("B"=X,"SumA"=Yuppersquare,"color"="red"))
## 	df<-rbind(df,data.frame("B"=c(0.4,0.4,1,1),"SumA"=c(Aminimum,0.94,0.94,Aminimum),"color"="green")) # drawn clockwise from low left corner
## 	df<-rbind(df,data.frame("B"=c(0.4,0.4,1,1),"SumA"=c(0.94,Amaximum,Amaximum,0.94),"color"="orange1")) # drawn clockwise from low left corner
## 	return(df)
## }
## ######################"
## # Data for buble plot (must be in the same format)
## ############################
## ## here change the path to load .csv file
## #which(dat$annee==1995)
## emu<-"BE_Meus"
## emuname<-"Meuse"
## limits=c(0,1000)
## yyellowgraph_BE<-yyellow_BE+yyellow_BE*rnorm(length(years))/3
## Bbestgraph_BE<-colSums(ModelYear0S_BE,na.rm=T)*0.05*wsilver+
## 		yglass*(wsilver/wyellow)*exp(-M*Lifespan)+
## 		yyellowgraph_BE*(wsilver/wyellow)*exp(-M*(Lifespan-Lyellow))
## Bbestgraph_BE	
## precodata<-data.frame(country="Belgium",
## 		emu_code="BE_Meus",
## 		year=years,
## 		bcurrent_BE=Bcurrent_BE/1000,
## 		bbest_BE=Bbestgraph_BE/1000,
## 		b0_BE=B0_BE/1000,
## 		stocked=NA,
## 		sumf=-log(Bpot_BE/Bbestgraph_BE),
## 		sumh=-log(tausilver_BE),
## 		suma=-log(Bcurrent_BE/Bbestgraph_BE))
## precodata$pSpR=exp(-precodata$suma)
## precodata$pbiom=precodata$bcurrent_BE/precodata$b0
## if (max(precodata$bbest_BE,na.rm=TRUE)>limits[2]) limits[2]<-max(precodata$bbest_BE,na.rm=TRUE)
## if (all(is.na(precodata$pbiom))|all(is.na(precodata$pSpR))) errortext<-"Missing data" else errortext<-""
## df<-background(Aminimum=0,Amaximum=6,Bminimum=5e-3)
## # Building the graph
## # http://had.co.nz/ggplot2/
## #symbol() =>adobe family  http://www.stat.auckland.ac.nz/~paul/R/CM/AdobeSym.html
## #italic() => en italique
## #tapper demo(plotmath) for list of possible formats
## graphics.off()
## x11(600,400)	
## g<-		ggplot(df)+
## 		theme_bw()+
## 		theme(legend.key = element_rect(colour = "white"))+
## 		geom_polygon(aes(x=B,y=SumA,fill=color),alpha=0.7)+
## 		scale_fill_identity(labels=NULL)+
## 		scale_x_continuous(name=expression(paste(bold("Spawner escapement")~ ~over(B,B0))),
## 				limits=c(Bminimum, 1),trans="log10",
## 				breaks=c(0.005,0.01,0.05,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1),
## 				labels=c("","1%","5%","10%","","","40%","","","","","","100%"))+ 
## 		scale_y_continuous(name=expression(paste(bold("Lifetime mortality")~ ~symbol("\123"),"A")),
## 				limits=c(Aminimum, Amaximum)) +		
## 		geom_point(data=precodata,aes(x=pbiom,y=suma,size=bbest_BE,color=factor(year)),alpha=0.7)+	
## 		#scale_colour_manual(name="year",values=c("2008" = "lavender","2009" = "skyblue","2010" = "royalblue", "2011" = "darkblue"))+
## 		#scale_colour_discrete(name="year")+	
## 		scale_color_discrete(guide = 'none')+
## 		annotate("text",x=precodata$pbiom[c(1,11,21,31,length(years))],y=precodata$suma[c(1,11,21,31,length(years))],
## 				label=precodata$year[c(1,11,21,31,length(years))])+
## 		geom_path(data=precodata,aes(x=pbiom,y=suma))+	
## 		scale_size(name="B best (tons)",range = c(1, 25),limits=c(0,30))+
## 		#geom_text(aes(x=pbiom,y=suma,label=year,col=factor(year)),data=precodata,size=3,hjust=-0.3)+		
## 		annotate("text",x =  1, y = 0.92, label = "0.92",  parse = F, hjust=1,vjust=-1.1, size=3)+
## 		annotate("text",x =  1, y = 0.92, label = "Alim",  parse = F, hjust=1,vjust=1.1, size=3)+
## 		annotate("text",x =  0.4, y = 0, label = "Blim",  parse = F, hjust=0,vjust=-0.7, size=3,angle=90)+
## 		annotate("text",x =  0.4, y = 0, label = "Btrigger",  parse = F, hjust=0,vjust=1.1, size=3,angle=90)+
## 		annotate("text",x =  0.1, y = 2, label = errortext,  parse = F, hjust=1,vjust=1, size=5,col="white")+
## 		annotate("text",x =  Bminimum, y = 0, label = "100%",  parse = F, hjust=1, size=3)+
## 		annotate("text",x =  Bminimum, y = 1.2, label = "30%",  parse = F, hjust=1, size=3)+
## 		annotate("text",x =  Bminimum, y = 1.6, label = "20%",  parse = F, hjust=1, size=3)+
## 		annotate("text",x =  Bminimum, y = 2.3, label = "10%",  parse = F, hjust=1, size=3)+
## 		annotate("text",x =  Bminimum, y = 2.99, label = "5%",  parse = F, hjust=1, size=3)+
## 		annotate("text",x =  Bminimum, y = 4.6, label = "1%",  parse = F, hjust=1, size=3)+
## 		annotate("text",x =  Bminimum, y = 5.5, label = "%SPR",  parse = F, hjust=1,vjust=-1,size=3,angle=90)+
## 		# annotate("text",x=0.05,y=3,label="Do not trust this, \n missing data for catch!\n for illustration purpose only!",alpha=0.5,size=12,angle=45)+			
## 		ggtitle(str_c("Precautionary diagram for emu Meuse in Belgium"))
## print(g)
## dev.print(pdf, file=str_c(imgwd,"pcbelgium.pdf"),width=7,height=7)	
## graphics.off()
## 


###################################################
### code chunk number 22: precodiagram_escapement_France (eval = FALSE)
###################################################
## ##############################################
## NA
## ##############################################
## # data for the precautionary diagram
## background<-function(Aminimum=0,Amaximum=6.5,Bminimum=1e-2){
## # the left of the graph is filled with polygons
## 	Bminimum<<-Bminimum
## 	Amaximum<<-Amaximum
## 	Aminimum<<-Aminimum
## 	B<-seq(Bminimum,0.4, length.out=30)
## 	Alim<-0.92
## 	Btrigger=0.4
## 	SumA<-Alim*(B/Btrigger) # linear decrease in proportion to B/Btrigger
## 	X<-c(B,rev(B))
## 	Ylowersquare<-c(SumA,rep(Aminimum,length(B)))
## 	df<-data.frame("B"=X,"SumA"=Ylowersquare,"color"="orange")
## 	Yuppersquare<-c(SumA,rep(Amaximum,length(B)))
## 	df<-rbind(df,	data.frame("B"=X,"SumA"=Yuppersquare,"color"="red"))
## 	df<-rbind(df,data.frame("B"=c(0.4,0.4,1,1),"SumA"=c(Aminimum,0.94,0.94,Aminimum),"color"="green")) # drawn clockwise from low left corner
## 	df<-rbind(df,data.frame("B"=c(0.4,0.4,1,1),"SumA"=c(0.94,Amaximum,Amaximum,0.94),"color"="orange1")) # drawn clockwise from low left corner
## 	return(df)
## }
## ######################"
## # Data for buble plot (must be in the same format)
## ############################
## ## here change the path to load .csv file
## #which(dat$annee==1995)
## emu<-"FR_Meus"
## emuname<-"Meuse"
## limits=c(0,1000)
## yyellowgraph_FR<-yyellow_FR+yyellow_FR*rnorm(length(years))/3
## Bbestgraph_FR<-colSums(ModelYear0S_FR,na.rm=T)*0.05*wsilver+
## 		yglass*(wsilver/wyellow)*exp(-M*Lifespan)+
## 		yyellowgraph_FR*(wsilver/wyellow)*exp(-M*(Lifespan-Lyellow))
## Bbestgraph_FR	
## precodata<-data.frame(country="France",
## 		emu_code="FR_Meuse",
## 		year=years,
## 		bcurrent_FR=Bcurrent_FR/1000,
## 		bbest_FR=Bbestgraph_FR/1000,
## 		b0_FR=B0_FR/1000,
## 		stocked=NA,
## 		sumf=-log(Bpot_FR/Bbestgraph_FR),
## 		sumh=-log(tausilver_FR),
## 		suma=-log(Bcurrent_FR/Bbestgraph_FR))
## precodata$pSpR=exp(-precodata$suma)
## precodata$pbiom=precodata$bcurrent_FR/precodata$b0_FR
## if (max(precodata$bbest_FR,na.rm=TRUE)>limits[2]) limits[2]<-max(precodata$bbest_FR,na.rm=TRUE)
## if (all(is.na(precodata$pbiom))|all(is.na(precodata$pSpR))) errortext<-"Missing data" else errortext<-""
## df<-background(Aminimum=0,Amaximum=6,Bminimum=5e-3)
## # Building the graph
## # http://had.co.nz/ggplot2/
## #symbol() =>adobe family  http://www.stat.auckland.ac.nz/~paul/R/CM/AdobeSym.html
## #italic() => en italique
## #tapper demo(plotmath) for list of possible formats
## graphics.off()
## x11(600,400)	
## g<-		ggplot(df)+
## 		theme_bw()+
## 		theme(legend.key = element_rect(colour = "white"))+
## 		geom_polygon(aes(x=B,y=SumA,fill=color),alpha=0.7)+
## 		scale_fill_identity(labels=NULL)+
## 		scale_x_continuous(name=expression(paste(bold("Spawner escapement")~ ~over(B,B0))),
## 				limits=c(Bminimum, 1),trans="log10",
## 				breaks=c(0.005,0.01,0.05,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1),
## 				labels=c("","1%","5%","10%","","","40%","","","","","","100%"))+ 
## 		scale_y_continuous(name=expression(paste(bold("Lifetime mortality")~ ~symbol("\123"),"A")),
## 				limits=c(Aminimum, Amaximum)) +		
## 		geom_point(data=precodata,aes(x=pbiom,y=suma,size=bbest_FR,color=factor(year)),alpha=0.7)+	
## 		#scale_colour_manual(name="year",values=c("2008" = "lavender","2009" = "skyblue","2010" = "royalblue", "2011" = "darkblue"))+
## 		#scale_colour_discrete(name="year")+	
## 		scale_color_discrete(guide = 'none')+
## 		annotate("text",x=precodata$pbiom[c(1,11,21,31,length(years))],y=precodata$suma[c(1,11,21,31,length(years))],
## 				label=precodata$year[c(1,11,21,31,length(years))])+
## 		geom_path(data=precodata,aes(x=pbiom,y=suma))+	
## 		scale_size(name="B best (tons)",range = c(1, 25),limits=c(0,30))+
## 		#geom_text(aes(x=pbiom,y=suma,label=year,col=factor(year)),data=precodata,size=3,hjust=-0.3)+		
## 		annotate("text",x =  1, y = 0.92, label = "0.92",  parse = F, hjust=1,vjust=-1.1, size=3)+
## 		annotate("text",x =  1, y = 0.92, label = "Alim",  parse = F, hjust=1,vjust=1.1, size=3)+
## 		annotate("text",x =  0.4, y = 0, label = "Blim",  parse = F, hjust=0,vjust=-0.7, size=3,angle=90)+
## 		annotate("text",x =  0.4, y = 0, label = "Btrigger",  parse = F, hjust=0,vjust=1.1, size=3,angle=90)+
## 		annotate("text",x =  0.1, y = 2, label = errortext,  parse = F, hjust=1,vjust=1, size=5,col="white")+
## 		annotate("text",x =  Bminimum, y = 0, label = "100%",  parse = F, hjust=1, size=3)+
## 		annotate("text",x =  Bminimum, y = 1.2, label = "30%",  parse = F, hjust=1, size=3)+
## 		annotate("text",x =  Bminimum, y = 1.6, label = "20%",  parse = F, hjust=1, size=3)+
## 		annotate("text",x =  Bminimum, y = 2.3, label = "10%",  parse = F, hjust=1, size=3)+
## 		annotate("text",x =  Bminimum, y = 2.99, label = "5%",  parse = F, hjust=1, size=3)+
## 		annotate("text",x =  Bminimum, y = 4.6, label = "1%",  parse = F, hjust=1, size=3)+
## 		annotate("text",x =  Bminimum, y = 5.5, label = "%SPR",  parse = F, hjust=1,vjust=-1,size=3,angle=90)+
## 		# annotate("text",x=0.05,y=3,label="Do not trust this, \n missing data for catch!\n for illustration purpose only!",alpha=0.5,size=12,angle=45)+			
## 		ggtitle(str_c("Precautionary diagram for emu Meuse in France"))
## print(g)
## dev.print(pdf, file=str_c(imgwd,"pcfrance.pdf"),width=7,height=7)
## graphics.off()
## 


###################################################
### code chunk number 23: carto_residus (eval = FALSE)
###################################################
## # uga2010
## # C:\"Program Files"\PostgreSQL\8.4\bin\pgsql2shp -f "C:\eda\exports_shape\uga2010" -p 5433 -u postgres -P postgres -g the_geom -r -k eda2.0 uga2010.uga
## # stationsp2
## #C:\"Program Files"\PostgreSQL\8.4\bin\pgsql2shp -f "C:\eda\exports_shape\stationsp2" -p 5433 -u postgres -P postgres -g the_geom -r -k eda2.0 "select st_x(the_geom) as X, st_y(the_geom) as Y, st_id,st_codecsp, the_geom from bd_map.stationsp2;"
## 
## #source("EDACCM/init.r")
## #cutn dans fonctions_graphiques
## #si on prend pas cutn à -0.1 on a pas les valeurs 0 affichées visiblement car cutn : ]0,..[
## #pgsql2shp -f "C:/Users/user/workspace/EDAdata/dataEDAccm/shape/mapstationmeuse" -h 1.100.1.6 -p 5432 -u postgres -g the_geom -r -k eda2 "select id,st_transform(the_geom,4326) as the_geom,op_id from dbeel.observation_places_ccm_500 where  op_gis_layername='BDMAP' or op_gis_layername='STATIONS';"
## #pgsql2shp -f "C:/Users/user/workspace/EDAdata/dataEDAccm/shape/mapobstaclemeuse" -h 1.100.1.6 -p 5432 -u postgres -g the_geom -r -k eda2 "select id,st_transform(the_geom,4326) as the_geom,op_id from dbeel.observation_places_ccm_500 where  op_gis_layername='OBSTACLES' or op_gis_layername='roe';"
## #pgsql2shp -f "C:/Users/user/workspace/EDAdata/dataEDAccm/shape/mapemumeuse" -h 1.100.1.6 -p 5432 -u postgres -g geom -r -k wgeel "select gid,geom,emu_coun_abrev,emu_name,emu_name_short from carto.t_emuagreg_ema where emu_coun_abrev='BE' or emu_coun_abrev='LU' or emu_coun_abrev='NL' or emu_name='Meuse'  or emu_name='Maas' or emu_name_short='FR_Arto' ;"
## #pgsql2shp -f "C:/Users/cedric.briand/Documents/workspace/EDAdata/dataEDAccm/shape/Meu" -h 1.100.1.6 -p 5432 -u postgres -g the_geom -r -k eda2 "select wso1_id,ST_transform(ST_LineMerge(the_geom),4326) as the_geom from ccm21.riversegments where wso1_id in (select wso1_id from europe.wso1 where area='Meuse');"
## 
## shpwd<-str_c(datawd,"/dataEDAccm/shape/")
## model_mod<-new("BaseEdamodel",
## 		baseODBC="baseODBCccm",
## 		schema="ccm21",
## 		table="model_mod",
## 		prkey="mod_id",
## 		prkeystation="op_id",
## 		zonegeo="Meuse",
## 		namemd=str_c(secteur,"md"),
## 		namempa=str_c(secteur,"mpa"),
## 		annee=2013,
## 		mapfond="mapemumeuse",
## 		mapstation="mapstationmeuse",
## 		mapriver=substr(secteur,1,3))
## 
## 
## #			g1<-ggplot(data=pate_layer_fort,aes(x=num2,y=nb_mort_potentiel))+ geom_bar(stat="identity")+
## #					scale_color_brewer()+ theme_bw()+xlab("")+ylab("")
## ###############################################################
## # GRAPHIQUE DES RESIDUS et DENSITE ALL MODEL
## ###############################################################
## 
## ############# DENSITE modèle entier ##########################
## model_mod<-map(model_mod,
## 		type="residus",    #residus, predites ou le nom d'une variable
## 		group="size" # "size",les points changent de taille "cte" les points sont de taille constante mais les moyennes sont quand même calculées, "decale" 
## 		)
## bb<-bbox(model_mod@datasp)
## bb<-elargit(bb,0.5,0.02) # fonction dans fonctions graphiques
## rect<-geom_rect(aes(xmin=bb[1,1],xmax=bb[1,2],ymin=bb[2,1],ymax=bb[2,2]),fill="black",alpha=0.1) #darken=c(0.5,"b")
## xscal<- scale_x_continuous("", breaks=NULL,limits=bb[1,])
## yscal<-scale_y_continuous("", breaks=NULL,limits=bb[2,])
## scal<-list(xscal, yscal)
## rangex<-bb[1,2]-bb[1,1]
## rangey<-bb[2,2]-bb[2,1]
## colnames(model_mod@dataspfort)[5]<-"residuals"
## # Ci dessous j'utilise pas les points mais les predictions par segment
## # JE suis allé les chercher dans la fonction map
## # object@datariver@data<-merge(object@datariver@data,object@datamodelyearccms[,c("wso1_id",object@annee,"pred_d","pred_mpa","mdxmpa","riverarea","cum_len_sea")],by="wso1_id",all.x=TRUE,all.y=FALSE)
## 		
## pdf(file=str_c(imgwd,"/map_density.pdf"),width=7,height=7)	
## g1<-g+	scal+rect+
## 		geom_path( aes(long,lat,group=group),col="grey60",data=model_mod@bvlayerfort,lwd=0.1,alpha=1)+
## 		geom_path( aes(long,lat,group=group,col=mdxmpa),data=model_mod@bvlayerfort,lwd=0.2)+						
## 		scale_colour_gradientn(name=expression(widehat(d)),colours = rev(rainbow(7)[1:5]))+
## 		#geom_point(aes(x=long,y=lat,size=residuals),data=model_mod@dataspfort,col="orange")+
## 		annotate("text",x=bb[1,1]+0.8*rangex,y=bb[2,1]+0.1*rangey,label="2013",colour="white",parse=TRUE)+
## 		#scale_size_continuous(name=expression(abs(widehat(epsilon)[i])))+
## 		theme(legend.key = element_rect(colour = NA, fill = 'grey20'),
## 				legend.position=c(0.8,0.3),
## 				legend.text = element_text(size = 10, colour = 'white'), 
## 				legend.title = element_text(size = 12, face = "bold", hjust = 0, colour = 'white'),
## 				legend.box='horizontal',
## 				legend.background = element_rect(colour = NA, fill = NA))	
## print(g1)
## dev.off()
## 
## ############# Résidus modèle entier ##########################
## pdf(file=str_c(imgwd,"/map_residuals.pdf"),width=7,height=7)	
## g1<-g+	scal+rect+
## 		geom_path( aes(long,lat,group=group),col="#80D472",data=model_mod@bvlayerfort,lwd=0.1,alpha=1)+	
## 		geom_point(aes(x=long,y=lat,size=residuals,colour=residuals),data=model_mod@dataspfort)+
## 		scale_colour_gradientn(name=expression(abs(widehat(epsilon)[i](Delta~Gamma))),colours=c("blue",rep("yellow",3),rep("orange",3),rep("red",2),"#FF3D00"))+
## 		scale_size_continuous(guide=FALSE)+
## 		theme(legend.key = element_rect(colour = NA, fill = 'grey20'),
## 				legend.position=c(0.8,0.3),
## 				legend.text = element_text(size = 10, colour = 'white'), 
## 				legend.title = element_text(size = 10, face = "bold", hjust = 0, colour = 'white'),
## 				legend.box='horizontal',
## 				legend.background = element_rect(colour = NA, fill = NA))	
## print(g1)
## dev.off()
## ###############################################################
## # GRAPHIQUE DES NOMBRES DE PËCHES ELECTRIQUES ET ABONDANCE
## ###############################################################
## pdf(file=str_c(imgwd,"/map_nb.pdf"),width=7,height=7)	
## model_mod@bvlayerfort$abundance[model_mod@bvlayerfort$abundance>100]<-100
## g1<-g+	scal+rect+
## 		geom_path( aes(long,lat,group=group),col="grey60",data=model_mod@bvlayerfort,lwd=0.1,alpha=1)+
## 		geom_path( aes(long,lat,group=group,col=abundance),data=model_mod@bvlayerfort,lwd=0.2)+						
## 		scale_colour_gradientn(colours = rev(rainbow(7)[1:5]),labels=c("0","25","50","75",">100"))+
## 		geom_point(aes(long,lat,size=nb),data=model_mod@dataspfort,col="white",alpha=0.4)+
## 		theme(legend.key = element_rect(colour = NA, fill = 'grey20'),
## 				legend.position=c(0.8,0.3),
## 				legend.text = element_text(size = 10, colour = 'white'), 
## 				legend.title = element_text(size = 10, face = "bold", hjust = 0, colour = 'white'),
## 				legend.box='horizontal',
## 				legend.background = element_rect(colour = NA, fill = NA))	
## print(g1)
## dev.off() # x11()
## ###############################################################
## # GRAPHIQUE DU MODELE DE PRESENCE absence
## ###############################################################
## model_mod<-new("BaseEdamodel",
## 		baseODBC="baseODBCccm",
## 		schema="ccm21",
## 		table="model_mod",
## 		prkey="mod_id",
## 		prkeystation="op_id",
## 		zonegeo="Meuse",
## 		namemd=character(), # on ne veut pas de md
## 		namempa=str_c(secteur,"mpa"),
## 		annee=2013,
## 		mapfond="mapemumeuse",
## 		mapstation="mapstationmeuse",
## 		mapriver=substr(secteur,1,3))
## model_mod<-map(model_mod,
## 		type="residus",    #residus, predites ou le nom d'une variable
## 		group="size")
## bb<-bbox(model_mod@datasp)
## bb<-elargit(bb,0.2,0.02) # fonction dans BaseEdamodel.R
## rect<-geom_rect(aes(xmin=bb[1,1],xmax=bb[1,2],ymin=bb[2,1],ymax=bb[2,2]),fill="black",alpha=0.1) #darken=c(0.5,"b")
## xscal<- scale_x_continuous("", breaks=NULL,limits=bb[1,])
## yscal<-scale_y_continuous("", breaks=NULL,limits=bb[2,])
## scal<-list(xscal, yscal)
## rangex<-bb[1,2]-bb[1,1]
## rangey<-bb[2,2]-bb[2,1]
## colnames(model_mod@dataspfort)[5]<-"residualsmpa"
## model_mod@dataspfort$absresidualsmpa<-abs(model_mod@dataspfort$residualsmpa)
## pdf(file=str_c(imgwd,"/map_mpa.pdf"),width=7,height=7)	
## g1<-g+	scal+rect+
## 		geom_path(aes(long,lat,group=group,col=pred_mpa),data=model_mod@bvlayerfort,lwd=0.1,alpha=1)+					
## 		scale_colour_gradientn(name=expression(widehat(p)[i]),colours = c("#000057","#0000FF","#E0E500","#FF3D00"))+
## 		annotate("text",x=bb[1,1]+0.8*rangex,y=bb[2,1]+0.1*rangey,label="2013",colour="white",parse=TRUE)+
## 		theme(legend.key = element_rect(colour = NA, fill = 'grey20'),
## 				legend.position=c(0.3,0.2),
## 				legend.text = element_text(size = 10, colour = 'white'), 
## 				legend.title = element_text(size = 15, face = "bold", hjust = 0, colour = 'white'),
## 				legend.box='horizontal',
## 				legend.background = element_rect(colour = NA, fill = NA))	
## print(g1)
## dev.off() # x11()
## 
## pdf(file=str_c(imgwd,"/map_mpa_resid.pdf"),width=7,height=7)	
## g1<-g+	scal+rect+
## 		geom_path(aes(long,lat,group=group),col="deepskyblue",data=model_mod@bvlayerfort,lwd=0.1,alpha=1)+					
## 		geom_point(aes(long,lat,colour=residualsmpa,size=absresidualsmpa),data=model_mod@dataspfort,alpha=0.9)+
## 		scale_colour_gradientn(name=expression(widehat(epsilon)[i]),colours = c("#000057","#0000FF","#E0E500","#FF3D00"))+
## 		#annotate("text",x=bb[1,1]+0.8*rangex,y=bb[2,1]+0.1*rangey,label="2013",colour="white",parse=TRUE)+
## 		scale_size_continuous(name=expression(abs(widehat(epsilon)[i])))+
## 		theme(legend.key = element_rect(colour = NA, fill = 'grey20'),
## 				legend.position=c(0.3,0.2),
## 				legend.text = element_text(size = 10, colour = 'white'), 
## 				legend.title = element_text(size = 15, face = "bold", hjust = 0, colour = 'white'),
## 				legend.box='horizontal',
## 				legend.background = element_rect(colour = NA, fill = NA))	
## print(g1)
## dev.off() # x11()
## ###############################################################
## # GRAPHIQUE DU MODELE DE DENSITE
## ###############################################################
## model_mod<-new("BaseEdamodel",
## 		baseODBC="baseODBCccm",
## 		schema="ccm21",
## 		table="model_mod",
## 		prkey="mod_id",
## 		prkeystation="op_id",
## 		zonegeo="Meuse",
## 		namemd=str_c(secteur,"md"),
## 		namempa=character(),
## 		annee=2013,
## 		mapfond="mapemumeuse",
## 		mapstation="mapstationmeuse",
## 		mapriver=substr(secteur,1,3))
## model_mod<-map(model_mod,
## 		type="residus",    #residus, predites ou le nom d'une variable
## 		group="size")
## bb<-bbox(model_mod@datasp)
## bb<-elargit(bb,0.2,0.02) # fonction dans BaseEdamodel.R
## rect<-geom_rect(aes(xmin=bb[1,1],xmax=bb[1,2],ymin=bb[2,1],ymax=bb[2,2]),fill="black",alpha=0.1) #darken=c(0.5,"b")
## xscal<- scale_x_continuous("", breaks=NULL,limits=bb[1,])
## yscal<-scale_y_continuous("", breaks=NULL,limits=bb[2,])
## scal<-list(xscal, yscal)
## rangex<-bb[1,2]-bb[1,1]
## rangey<-bb[2,2]-bb[2,1]
## colnames(model_mod@dataspfort)[5]<-"residualsd"
## model_mod@dataspfort$absresidualsd<-abs(model_mod@dataspfort$residualsd)
## 
## #bigreswso1_id<-ers[ers$resmd>2& !is.na(ers$resmd),]
## pdf(file=str_c(imgwd,"/map_md_resid.pdf"),width=7,height=7)	
## g1<-g+	scal+rect+
## 		geom_path(aes(long,lat,group=group),col="#80D472",data=model_mod@bvlayerfort,lwd=0.1,alpha=1)+					
## 		geom_point(aes(long,lat,colour=residualsd,size=absresidualsd),data=model_mod@dataspfort,alpha=0.9)+
## 		# geom_point(aes(x=long,y=lat),data=model_mod@dataspfort[model_mod@dataspfort$residualsd>2,],shape=11)+
## 		scale_colour_gradientn(name=expression(widehat(epsilon)[i]),colours =
## 						c("#000057","#0000FF","deepskyblue","#E0E500","#FF3D00","#39140B"))+ 
## 		#annotate("text",x=bb[1,1]+0.8*rangex,y=bb[2,1]+0.1*rangey,colour="white",parse=TRUE)+
## 		scale_size_continuous(name=expression(abs(hat(epsilon)[i])))+
## 		theme(legend.key = element_rect(colour = NA, fill = 'grey20'),
## 				legend.position=c(0.3,0.2),
## 				legend.text = element_text(size = 10, colour = 'white'), 
## 				legend.title = element_text(size = 15, face = "bold", hjust = 0, colour = 'white'),
## 				legend.box='horizontal',
## 				legend.background = element_rect(colour = NA, fill = NA))	
## print(g1)
## dev.off() # x11()
## 
## 
## pdf(file=str_c(imgwd,"/map_md.pdf"),width=7,height=7)	
## g1<-g+	scal+rect+
## 		geom_path(aes(long,lat,group=group,col=pred_d),data=model_mod@bvlayerfort,lwd=0.1,alpha=1)+					
## 		# geom_point(aes(x=long,y=lat),data=model_mod@dataspfort[model_mod@dataspfort$residualsd>2,],shape=11)+
## 		scale_colour_gradientn(name=expression(widehat(d[d>0])[i]),colours =
## 						c("#000057","#0000FF","deepskyblue","#E0E500","#FF3D00","#39140B"))+ 
## 		annotate("text",x=bb[1,1]+0.8*rangex,y=bb[2,1]+0.1*rangey,label="2013",colour="white",parse=TRUE)+
## 		scale_size_continuous(name=expression(abs(hat(epsilon)[i])))+
## 		theme(legend.key = element_rect(colour = NA, fill = 'grey20'),
## 				legend.position=c(0.3,0.2),
## 				legend.text = element_text(size = 10, colour = 'white'), 
## 				legend.title = element_text(size = 15, face = "bold", hjust = 0, colour = 'white'),
## 				legend.box='horizontal',
## 				legend.background = element_rect(colour = NA, fill = NA))	
## print(g1)
## dev.off() # x11()


###################################################
### code chunk number 24: analyse16_com_ERS_CCM (eval = FALSE)
###################################################
## #List of variables (ListVar) used in each EMU
## ListVar<-c("distance_sea","distance_source","relative_distance",
## 		"elev_mean","slope_mean","temp_mean","rain_mean",
## 		"riverarea","up_catchment_area","alt_gradie","strahler","shree","scheid",
## 		"p_unimpact","p_agricultural","p_up_agricultural","p_up_no_impact","p_urban","p_up_urban",
## 		"cs_nbdams")
## # Function to classify the variables
## codage<-function(data,nclass,rdd)
## #Function to cut the variable into 4 class with an equal size
## {
## 	N<-nclass #Nb of class wanted
## #Calculating the uper/lower bound
## 	bornes<-unique(quantile(data, probs = seq(0,1,1/N),include.lowest=T,na.rm = TRUE,names = TRUE))
## #Describing the upper/lower bound and numbers corresponding
## 	Amax<-aggregate(data,list(Nom=cut(data,bornes,include.lowest=T,label=F,right=T)),max)
## 	Amin<-aggregate(data,list(Nom=cut(data,bornes,include.lowest=T,label=F,right=T)),min)
## 	Afreq<-as.matrix(summary(as.factor(cut(na.omit(data),bornes, include.lowest=T,label=F,right=T))))
## 	Bound<-as.matrix(paste("]",paste(round(Amin[,2],rdd),round(Amax[,2],rdd),sep="-"),"]",sep=""))
## 	limites<-as.data.frame(cbind(Amin[,1],Amin[,2],Amax[,2],Afreq,Bound))
## 	names(limites)<-c("Class","Mini","Maxi","Effectif","Bound")
## #Calculating the number of non available value 
## 	manques<-length(data)-length(na.omit(data))
## #Printing of the bound
## 	cat(paste("Cutting the variable ",deparse(substitute(data))," - Nb of value non available
## 							: ", manques, "\n"))
## 	print(limites)
## #Cuting the variable
## 	varfac<-cut(data,bornes,include.lowest=T,label=F)
## #Transformation into factor
## 	varfac1<-as.factor(varfac)
## 	varfac<-limites[varfac,5]
## }
## 
## #Creating the class
## ClassVar<-function(data,nclass,rdd){
## 	ListVar<-ListVar[ListVar%in%colnames(data)]
## 	#New List of variables (ListClVar) created
## 	ListClVar<<-paste("cl_",ListVar,sep="")	
## 	for(i in 1:length(ListVar)){
## 		print(i)
## 		print(ListVar[i])
## 		eval(data[,ListClVar[i]]<-codage(data[,ListVar[i]],nclass=nclass,rdd=rdd))	
## 	}
## 	return(data)
## }
## ers<-ClassVar(ers,nclass=6,rdd=1) 
## ccm<-ClassVar(data=ccm,nclass=6,rdd=1)
## #Chi² Test 
## #Suivant la surface en eau
## for(i in c(ListClVar)){
## 
## 	png(filename = str_c(imgwd,"figure_comp_",i,".png"))
## 	layout(matrix(c(1,1,2,2), 2, 2, byrow=TRUE))
## 	all<-c(tapply(ccm$riverareakm,ccm[,i],sum)/sum(ccm$riverareakm)*100,
## 			(tapply(ccm$riverareakm,list(ccm$ersdata,ccm[,i]),sum)[2,]/sum(ccm$riverareakm[ccm$ersdata==2])*100))
## 	all<-all[!is.na(all)]
## 	par(mar=c(4.6,2.5,3.1,0.5))
## 	barplot(tapply(ccm$riverareakm,ccm[,i],sum)/sum(ccm$riverareakm)*100,ylim=c(0,max(all)),las=2,col="grey",main=i,cex.names=1)
## 	legend("topleft",c("ccm","ers"),col=c("grey","red"),bty="n",box.lty=1,fill=c("grey","red"))
## 	par(mar=c(6.2,2.5,1.5,0.5))
## 	ERS1<-tapply(ccm$riverareakm,list(ccm$ersdata,ccm[,i]),sum)[2,]/sum(ccm$riverareakm[ccm$ersdata==2])*100
## 	barplot(ERS1,ylim=c(0,max(all)),las=2,col="red",cex.names=1)
## 	dev.off()
## }
## #Chi² test 
## listvarprint<-ListClVar
## n.rgroup<-vector()
## if (exists("T2")) rm(T2)
## listvarprint<-gsub("\\_","\\\\_",ListClVar,perl=TRUE)
## for(i in 1:length(ListClVar)){
## 	CCM1<-tapply(ccm$riverareakm,ccm[,ListClVar[i]],sum)/sum(ccm$riverareakm)*100
## 	ERS1<-tapply(ccm$riverareakm,list(ccm$ersdata,ccm[,ListClVar[i]]),sum)[2,]/sum(ccm$riverareakm[ccm$ersdata==2])*100
## 	T1<-as.data.frame(list(CCM1,ERS1))
## 	colnames(T1)<-c("CCM","ERS")
## 	T1$class<-rownames(T1)
## 	if (!exists("T2")) T2<-T1 else T2<-rbind(T2,T1)
## 	n.rgroup[i]<-nrow(T1) # comptage du nombre de lignes
## 	if (chisq.test(T1[,c(1,2)],correct=T)$p.value<0.01){
## 		listvarprint[i]<-str_c(listvarprint[i]," \\textcolor{red}{p= ",signif(chisq.test(T1[,c(1,2)],correct=T)$p.value,3),"}")
## 	} else {
## 		listvarprint[i]<-str_c(listvarprint[i]," p= ",signif(chisq.test(T1[,c(1,2)],correct=T)$p.value,3))
## 	}}
## 
## T2<-T2[,c(3,1,2)]
## T2[,c(2,3)]<-round(T2[,c(2,3)],1)
## colnames(T2)<-c(
## 		"Class(j)",
## 		"CCM $\\sum(S_j)/\\sum(S)$",
## 		"ERS$\\sum(S_j)/\\sum(S)$"
## )
## o<-latex(T2,title=str_c("table_chi_square"),
## 		rowname="",
## 		rowlabel="",
## 		where="ht",
## 		label="table_chi_square_ccm_ers",
## 		col.just=strsplit("llll", "")[[1]],
## 		collabel.just=strsplit("llll", "")[[1]],
## 		rgroup=listvarprint,
## 		n.rgroup=n.rgroup,
## 		# cellTexCmds=form.mat,
## 		longtable=TRUE,
## 		caption="Comparison of the percentage of wetted area per discrete class created for the tested variable, for two datasets : the ers and the ccm",
## 		caption.lot=str_c("Homogeneity variables for extrapolation"),
## 		file=str_c(ddatawd,"/table_chi_square_ccm_ers.tex")
## )


###################################################
### code chunk number 25: silver_curve (eval = FALSE)
###################################################
## 	
## png(file=str_c(imgwd,"silver_distance_sea.png"),width=500, height=500, units = "px",type = "cairo")
## graph_silver_eel("distance_sea", "Distance sea (km)",  factor_yellow=1000, factor_silver=1)
## dev.off()
## 
## png(file=str_c(imgwd,"silver_relative_distance_Meuse.png"),width=500, height=500, units = "px",type = "cairo")
## graph_silver_eel("relative_distance", "Relative distance (km)",  factor_yellow=1000, factor_silver=1)
## dev.off()
## 
## png(file=str_c(imgwd,"silver_elev_mean_Meuse.png"),width=500, height=500, units = "px",type = "cairo")
## graph_silver_eel("elev_mean", "Elevation (m)",  factor_yellow=1000, factor_silver=1)
## dev.off()
## 
## png(file=str_c(imgwd,"silver_rain_mean_Meuse.png"),width=500, height=500, units = "px",type = "cairo")
## graph_silver_eel("rain_mean", "Rain mean (mm)", factor_yellow=1000, factor_silver=1, graph_side="left")
## dev.off()
## 
## png(file=str_c(imgwd,"silver_cs_height_Meuse.png"),width=500, height=500, units = "px",type = "cairo")
## graph_silver_eel("cs_height", "Cumulate height", factor_yellow=1000, factor_silver=1)
## dev.off()


###################################################
### code chunk number 26: Nbelectrofish (eval = FALSE)
###################################################
## # source(analyse_3_data_distribution.R)
## #load(file=paste(datawd,"/dataEDAccm/ccm",secteur,".RData",sep=""))
## #load(file=paste(datawd,"/dataEDAccm/ers",secteur,".RData",sep=""))
## #load(file=paste(datawd,"/dataEDAccm/ers_full",secteur,".RData",sep=""))
## ugaList<-levels(as.factor(ers$uga))
## ugaList<-"Meuse"
## 
## png(file=str_c(imgwd,"/NbElectrofishing_Meuse.png"),width=500, height=500)
## plot(dimnames(table(ers$annee,ers$op_gis_layername))[[1]],table(ers$annee,ers$op_gis_layername)[,1],xlab="Year",ylab="Nb of electrofishing sampling",type="b")
## points(dimnames(table(ers$annee,ers$op_gis_layername))[[1]],table(ers$annee,ers$op_gis_layername)[,2],type="b",col="red")
## legend("topleft",legend=c("France","Belgium"),col=c("black","red"),pch=1,lty=1)
## dev.off()
## 
## png(filename=paste(imgwd,"Elevation_Dsource_Meuse.png",sep=""), width = 480, height = 480)
## plot(ccm$elev_mean~ccm$distance_source,
## 		main="Meuse",xlab="Distance source (km)",ylab="Elevation (m)",col=1,pch=21,bg=1)
## points(ccm$elev_mean[ccm$ersdata==2]~ccm$distance_source[ccm$ersdata==2],
## 		col="red",pch=21,bg="red")
## legend("topright","ers",col="red",bty="n",pch=20,text.col="red")
## dev.off()
## 
## png(filename=paste(imgwd,"Elevation_Dsea_Meuse.png",sep=""), width = 480, height = 480)
## plot(ccm$elev_mean~ccm$distance_sea,
## 		main="Meuse",xlab="cum_len_sea (km)",ylab="Elevation (m)",col=1,pch=21,bg=1)
## points(ccm$elev_mean[ccm$ersdata==2]~ccm$distance_sea[ccm$ersdata==2],
## 		col="red",pch=21,bg="red") 
## legend("topleft","ers",col="red",bty="n",pch=20,text.col="red")
## dev.off()
## 


###################################################
### code chunk number 27: exploration_data_electrof
###################################################

#################################################################################
#### Analyse des electrofishing ######
#################################################################################
# paste(ers$wso1_id[ers$ef_wetted_area>3000],collapse="','")
# paste(ers_full$wso1_id[ers_full$totalnumber>31],collapse="','")
# paste(ers_full$wso1_id[ers_full$ef_wetted_area<30],collapse="','")

#################################### résultats de surfaces ##############################
sum(ers$ef_wetted_area[!duplicated(ers$op_id)]) #829053.8
sum(ccm$riverareakm) # 41.57538
sum(ers$ef_wetted_area[!duplicated(ers$op_id)]/10^6) # 0.8290538
sum(ers$ef_wetted_area[!duplicated(ers$op_id)]/10^6)*100/sum(ccm$riverareakm) # 1.994098
pourcsurfpe<-round(sum(ers$ef_wetted_area[!duplicated(ers$op_id)]/10^6)*100/sum(ccm$riverareakm)) # 2 ## donc 2% représenté par les pêches

#Si on prend la somme surfaces des pêches sans distinguer par années
round(sum(ers$ef_wetted_area/10^6)*100/sum(ccm$riverareakm)) # 6 ## donc 6%
##################################### Analyses des données de pêches ########################
#Donc pour l'ensemble du jeu de données
nrow(ers) # 2470
nrow(ers[ers$d>0,]) # 550
pourcpotot<-round(550*100/2470) # 22 #### 22% des pêches avec une densitée positive
## Belgique
BE<-(ers[ers$emu_coun_abrev=='BE',])
nrow(BE) # 736
nrow(BE[BE$d>0,]) #226
pourcpobe<-round(226*100/736) #31 ### soit 31´% des données sont positives en belgique
		
### France
FR<-(ers[ers$emu_coun_abrev=='FR',])
nrow(FR) # 1734
nrow(FR[FR$d>0,]) #324
pourcpofr<-round(324*100/1734) # 19 ### soit 19´% des données sont positives en belgique
		
################# histogrammes des densités et des nombres d'anguilles  ######################
# bon ils sont bien pourris car comme 70% des densités et nombres d'anguilles sont égales a zero je me suis dit que c'ets mieux de prendre que les positive pour l'histo
# densités :
erspos<-ers[ers$d>0,]
par(mfrow=c(3,1))
hist(erspos$d)
hist(erspos$d[erspos$d<2])
hist(erspos$d[erspos$d<0.5])

# Nombre d'anguilles par stations
par(mfrow=c(3,1))
hist(erspos$totalnumber)
hist(erspos$totalnumber[erspos$totalnumber<10])
hist(erspos$totalnumber[erspos$totalnumber<2])

# Nombre d'anguilles premier passage
par(mfrow=c(3,1))
hist(erspos$nbp1)
hist(erspos$nbp1[erspos$nbp1<10])
hist(erspos$nbp1[erspos$nbp1<2])




###################################################
### code chunk number 28: lixhe (eval = FALSE)
###################################################
## graphics.off()
## lix<-sqldf(
## "SELECT dat_value,dat_year  FROM ts.t_data_dat    
## 		LEFT JOIN ts.t_location_loc ON t_data_dat.dat_loc_id = t_location_loc.loc_id
## 		INNER JOIN ts.t_recruitment_rec on t_recruitment_rec.rec_loc_id=t_location_loc.loc_id 
## 		WHERE  dat_class_id =1 and dat_value is not null and
## 		rec_nameshort='Meus'",dbname="wgeel")
## lix<-lix[order(lix$dat_year),]	
## plot(lix$dat_year,lix$dat_value,type="h")
## Bpot<-(colSums(ModelYearS,na.rm=TRUE)*0.05*wsilver)
## Bpotlix<-data.frame("year"=as.numeric(names(Bpot)),"Bpot"=Bpot)
## colnames(lix)<-c("N_lixhe","year")
## lix<-merge(lix,Bpotlix,by="year",all.x=FALSE,all.y=TRUE)
## lo<-loess(N_lixhe~year,lix,span=0.2)
## lix$N_lixgelo<-predict(lo, newdata=lix$year)
## #matplot(lix$year,lix[,c(2,4)])
## matplot(lix$year,lix[,c(2,3)])
## ccf(lix$Bpot[!is.na(lix$N_lixgelo)],lix$N_lixgelo[!is.na(lix$N_lixgelo)],main="")
## # indiquer dans la légende que les valeurs manquantes ont été interpolées.
## dev.print(pdf, file=str_c(imgwd,"/lixhe.pdf"),width=7,height=7)
## dev.off
## graphics.off()
## 


###################################################
### code chunk number 29: lesse (eval = FALSE)
###################################################
## 
## YEAR=2013
## ccmA<-ccm
## ccm<-ccmA
## nrow(ccm)
## 
## ssbassinslesse<-sqldf("select * from belge.riversegment_lesse")
## colnames(ssbassinslesse)
## ssbassins<-ssbassinslesse[!is.na(ssbassinslesse[,74])==TRUE,]
## ccm<-merge(ccm,ssbassins,by="wso1_id") 
## listresult<-list()
## require('dplyr')
## ccm$emu_coun_abrev<-as.factor(ccm$emu_coun_abrev)
## 
## listresult[["nbyellowtotal"]]<-sum(ccm$nb_eel_per_segment,na.rm=T) # 96114.96 /14761.39 /131853.5
## listresult[["nbyellowemu"]]<-as.data.frame(select(ccm,nb_eel_per_segment,emu_name_short)%.% group_by(emu_name_short)%.%summarize(Nb_yellow_eel=sum(nb_eel_per_segment,na.rm=T)))
## listresult[["nbyellowssb"]]<-as.data.frame(select(ccm,nb_eel_per_segment,ss_bassins)%.% group_by(ss_bassins)%.%summarize(Nb_yellow_eel=sum(nb_eel_per_segment,na.rm=T)))			  						  
## listresult[["riverareakmemu"]]<-as.data.frame(select(ccm,riverareakm,emu_name_short)%.% group_by(emu_name_short)%.%summarize(riverareakm=sum(riverareakm,na.rm=T)))
## listresult[["riverareakmssb"]]<-as.data.frame(select(ccm,riverareakm,ss_bassins)%.% group_by(ss_bassins)%.%summarize(riverareakm=sum(riverareakm,na.rm=T)))
## listresult[["nbsilvertotal"]]<-sum(ccm$nb_eel_per_segment,na.rm=T)*0.05 # 738.0693
## listresult[["densityper100m2"]]<-mean(ccm$mdxmpa,na.rm=T) # 0.17276 anguille jaune / 100 m² densite moyenne predite
## listresult[["densityper100m2emu"]]<-as.data.frame(select(ccm,mdxmpa,emu_name_short,na.rm=T)%.% group_by(emu_name_short)%.%summarize(densityper100m2=mean(mdxmpa,na.rm=T)))
## listresult[["densityper100m2ssb"]]<-as.data.frame(select(ccm,mdxmpa,ss_bassins,na.rm=T)%.% group_by(ss_bassins)%.%summarize(densityper100m2=mean(mdxmpa,na.rm=T)))
## print(select(ccm,riverarea,emu_coun_abrev)%.% group_by(emu_coun_abrev)%.%summarize(surface=sum(ccm$riverarea)))
## print(select(ccm,riverarea,ss_bassins)%.% group_by(ss_bassins)%.%summarize(surface=sum(ccm$riverarea)))
## listresult[["riverareakmtotal"]]<-sum(ccm$riverareakm,na.rm=T)
## ###############################################################################################
## 
## #TABLE PAR SS-BASSINS BE:
## table_summary<-merge(listresult[["riverareakmssb"]],listresult[["nbyellowssb"]],by="ss_bassins")
## table_summary$Nb_silver_eel=table_summary$Nb_yellow_eel*0.05
## table_summary[nrow(table_summary)+1,]<-NA
## table_summary[nrow(table_summary),c(2,3,4)]<-colSums(table_summary[,c(2,3,4)],na.rm=TRUE)
## table_summary[nrow(table_summary),1]<-"All"
## table_summary[,c(3,4)]<-round(table_summary[,c(3,4)])
## table_summary[,2]<-round(table_summary[,2],3)
## table_summary<-merge(table_summary,listresult[["densityper100m2ssb"]],all.x=TRUE)[c(2:4,1),]
## table_summary[nrow(table_summary),5]<-listresult[["densityper100m2"]] # la moyenne des lignes du tableau n'est pas la moyenne totale
## table_summary[,5]<-round(table_summary[,5],3)
## table_summary[order(table_summary[,3],decreasing=FALSE),] 
## colnames(table_summary)<-c("Sub-basin","River area (km2)","Yellow eel","Silver eel","Density (eel.100m-2)")
## xtable_summary <- xtable(x = table_summary, 
## 		digits=c(0,0,2,0,0,3),
## 		label = "table_summary_lesse_2013",
## 		caption = str_c("Water surface and eel abundance in the Lesse sub-basin, predictions for ",YEAR))
## align(xtable_summary)<- c("l","l","r","r","r","r")
## o<-print(xtable_summary, file = str_c(ddatawd,"/table_summary_lesse_",YEAR,".tex"), 
## 		table.placement = "htbp",
## 		caption.placement = "bottom",
## 		NA.string = "",
## 		include.rownames=FALSE)	
## 
## ccm<-ccmA
## 
## # J'ai sauvegardé en FALSE une fois les Tex déjà fait.
## # Il y a le script pour une table belgique et une table France  
## # IL faut lancer le script suivant le ccmP soit BE soit FR
## 
## ccmP<-ccm
## 
## YEAR=1980
## ccmP$cs_height<-0
## #############
## ###################
## form_md
## data_for_pred<-fn_pred.set(mod=md,data=ccmP,annee=YEAR,month=6,anneeasfactor=TRUE)$pred.set
## data_for_pred$annee<-as.numeric(as.character(data_for_pred$annee))
## ccmP$pred_d<-predict(md,data_for_pred,type='response')
## data_for_pred<-fn_pred.set(mod=mpa,data=ccmP,annee=YEAR,month=6,anneeasfactor=TRUE)$pred.set
## data_for_pred$annee<-as.numeric(as.character(data_for_pred$annee))
## ccmP$pred_mpa<-predict(mpa,data_for_pred,type='response')
## ccmP$mdxmpa<-ccmP$pred_d*ccmP$pred_mpa
## 
## ers$pred_d<-predict(md,fn_pred.set(mod=md,data=ers,annee=YEAR,month=6)$pred.set,type='response')
## ers$pred_mpa<-predict(mpa,fn_pred.set(mpa,ers,YEAR,6)$pred.set,type='response')
## ers$mdxmpa<-ers$pred_d*ers$pred_mpa
## 
## # Calcul des largeurs
## load(file=str_c(datawd,"/dataEDAccm/predictions/riverwidthmodel",".Rdata"))
## # loads lm_rw linear model for river width and ers_station
## ccmP$uga<-"Meuse"
## ccmP$uga<-as.factor(ccmP$uga)
## levels(ccmP$uga)<-levels(ers_station$uga)[7]
## ccmP$riverwidth<-exp(predict(lm_rw,ccmP,type="response"))  
## ccmP$riverarea<-(ccmP$riverwidth*ccmP$shape_leng)
## # riverwidth (m)
## ccmP$riverareakm<-(ccmP$riverwidth*ccmP$shape_leng)/10^6   #(riverwidth (m) * shape_leng (m))/10^6 -->km²
## ccmP$nb_eel_per_segment<-ccmP$pred_d*ccmP$pred_mpa*ccmP$riverarea/100  #Nb of eel per segment densities are calculated per 100 m2 
## 
## ccm<-ccmP
## 
## nrow(ccm)
## ssbassinslesse<-sqldf("select * from belge.riversegment_lesse")
## colnames(ssbassinslesse)
## ssbassins<-ssbassinslesse[!is.na(ssbassinslesse[,74])==TRUE,]
## ccm<-merge(ccm,ssbassins,by="wso1_id") 
## listresult<-list()
## require('dplyr')
## ccm$emu_coun_abrev<-as.factor(ccm$emu_coun_abrev)
## nrow(ccm) -- 183
## 
## ########################################################
## listresult[["nbyellowemu"]]<-as.data.frame(select(ccm,nb_eel_per_segment,emu_name_short)%.% group_by(emu_name_short)%.%summarize(Nb_yellow_eel=sum(nb_eel_per_segment,na.rm=T)))
## listresult[["nbyellowssb"]]<-as.data.frame(select(ccm,nb_eel_per_segment,ss_bassins)%.% group_by(ss_bassins)%.%summarize(Nb_yellow_eel=sum(nb_eel_per_segment,na.rm=T)))			  						  
## listresult[["riverareakmemu"]]<-as.data.frame(select(ccm,riverareakm,emu_name_short)%.% group_by(emu_name_short)%.%summarize(riverareakm=sum(riverareakm,na.rm=T)))
## listresult[["riverareakmssb"]]<-as.data.frame(select(ccm,riverareakm,ss_bassins)%.% group_by(ss_bassins)%.%summarize(riverareakm=sum(riverareakm,na.rm=T)))
## listresult[["nbsilvertotal"]]<-sum(ccm$nb_eel_per_segment,na.rm=T)*0.05 # 738.0693
## listresult[["densityper100m2"]]<-mean(ccm$mdxmpa,na.rm=T) # 0.17276 anguille jaune / 100 m² densite moyenne predite
## listresult[["densityper100m2emu"]]<-as.data.frame(select(ccm,mdxmpa,emu_name_short,na.rm=T)%.% group_by(emu_name_short)%.%summarize(densityper100m2=mean(mdxmpa,na.rm=T)))
## listresult[["densityper100m2ssb"]]<-as.data.frame(select(ccm,mdxmpa,ss_bassins,na.rm=T)%.% group_by(ss_bassins)%.%summarize(densityper100m2=mean(mdxmpa,na.rm=T)))
## print(select(ccm,riverarea,emu_coun_abrev)%.% group_by(emu_coun_abrev)%.%summarize(surface=sum(ccm$riverarea)))
## print(select(ccm,riverarea,ss_bassins)%.% group_by(ss_bassins)%.%summarize(surface=sum(ccm$riverarea)))
## listresult[["riverareakmtotal"]]<-sum(ccm$riverareakm,na.rm=T)
## ###############################################################################################
## 
## ## Silver eel (*0.05) by surface: 
## #print(sum(ccmP$riverarea)/10^6) # water surface area in km2
## #print(sum(ccmP$riverareakm,na.rm=T)) #déjà en 55.63351 km²
## #print("number of siver eel per 100 m²")
## #print(100*sum(ccmP$nb_eel_per_segment,na.rm=T)*0.05/sum(ccmP$riverarea,na.rm=T)) # 0.008638225 anguille argentée pour 100 m²
## #print(select(ccmP,nb_eel_per_segment,emu_coun_abrev,na.rm=T)%.% group_by(emu_coun_abrev)%.%summarize(Nb_yellow_eel=100*sum(nb_eel_per_segment,na.rm=T)*0.05/sum(ccmP$riverarea)))
## 
## listresult[["riverareakmtotal"]]<-sum(ccmP$riverareakm,na.rm=T)
## 
## ### Lesse
## table_summary<-merge(listresult[["riverareakmssb"]],listresult[["nbyellowssb"]],by="ss_bassins")
## table_summary$Nb_silver_eel=table_summary$Nb_yellow_eel*0.05
## table_summary[nrow(table_summary)+1,]<-NA
## table_summary[nrow(table_summary),c(2,3,4)]<-colSums(table_summary[,c(2,3,4)],na.rm=TRUE)
## table_summary[nrow(table_summary),1]<-"All"
## table_summary[,c(3,4)]<-round(table_summary[,c(3,4)])
## table_summary[,2]<-round(table_summary[,2],3)
## table_summary<-merge(table_summary,listresult[["densityper100m2ssb"]],all.x=TRUE)[c(2:4,1),]
## table_summary[nrow(table_summary),5]<-listresult[["densityper100m2"]] # la moyenne des lignes du tableau n'est pas la moyenne totale
## table_summary[,5]<-round(table_summary[,5],3)
## table_summary[order(table_summary[,3],decreasing=FALSE),] 
## colnames(table_summary)<-c("Sub-basin","River area (km2)","Yellow eel","Silver eel","Density (eel.100m-2)")
## xtable_summary <- xtable(x = table_summary, 
## 		digits=c(0,0,2,0,0,3),
## 		label = "table_summary_lesse_2012",
## 		caption = str_c("Water surface and eel abundance in the Lesse sub-basin, predictions for ",YEAR),
## align(xtable_summary)<- c("l","l","r","r","r","r"))
## o<-print(xtable_summary, file = str_c(ddatawd,"/table_summary_lesse_",YEAR,".tex"), 
## 		table.placement = "htbp",
## 		caption.placement = "bottom",
## 		NA.string = "",
## 		include.rownames=FALSE)
## 
## 
## ccm<-ccmA
## ##########################################################################################
## ###########################################################################################
## #########################################################################################
## 
## ccmA<-ccm
## ccm<-ccmA
## 
## dim(ccm) # 2512 123
## dim(ssbassinslesse)
## #paste(ccmlesse$wso1_id,collapse=",")
## colnames(ssbassinslesse)
## ccm<-merge(ccm,ssbassinslesse,by="wso1_id",suffixes=c( "", ".B")) 
## ccm<-ccm[,1:123]
## dim(ccm) # 183 116
## colnames(ccm)
## 
## if (is.factor(ers$annee)){
## 	years<-unique(ers$annee)[order(unique(ers$annee))]
## 	anneeasfactor<-TRUE
## } else {
## 	anneeasfactor<-FALSE
## }
## if(min(ers$annee)<=1980){
## 	years<-1980:max(ers$annee)
## }else if(min(ers$annee>1980)){
## 	years<-min(ers$annee):max(ers$annee)
## }
## NbYear<-length(years)
## ModelYear<-array(0,c(dim(ccm)[1],NbYear)) 
## ModelYearS<-array(0,c(dim(ccm)[1],NbYear)) 
## # ---------------------------------------
## 
## for (i in 1:NbYear){
## 	year<-years[i]
## 	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
## 	ccm$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=ccm,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
## 	ccm$pred_d_pa<-ccm$pred_d*ccm$pred_pa
## 	ModelYear[,i]<-ccm$pred_d_pa	
## 	ModelYearS[,i]<-ccm$pred_d_pa/100*ccm$riverarea  # per 100m2
## 	ModelYearS<-as.data.frame(ModelYearS)
## 	colnames(ModelYearS)<-years  # dim 2512 34	
## }
## 
## # resultats pour le texte:
## round(sum(ModelYearS$'1980')) # 2900
## round(sum(ModelYearS$'1980')*0.05) # 145
## ##
## round(sum(ModelYearS$'2013')) # 351
## round(sum(ModelYearS$'2013')*0.05) # 18
## #
## round(sum(ModelYearS$'2013')*100/sum(ModelYearS$'1980')) # 12
## 
## 
## 
## ModelYearCCM<-cbind(ccm,ModelYear) # to know to which wso correspond the above calculated data
## #save(ModelYearCCM,file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCM",secteur,".RData",sep=""))
## ModelYearCCMS<-cbind(ccm,ModelYearS)
## #save(ModelYearCCMS,file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCMS",secteur,".RData",sep=""))
## # load(file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCM",secteur,".RData",sep=""))
## # load(file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCMS",secteur,".RData",sep=""))
## 
## #######################################################################################
## #######################################################################################
## 
## Bpot<-(colSums(ModelYearS,na.rm=TRUE)*0.05*wsilver)
## Bcurrent<-Bpot_BE*(1-tausilver)-ysilver # Bcurrent 2013
## ##########  Bbest ############################
## #Sans l'effet barrage et l'effet champs mai du coup dans notre cas que l'effet barrage 
## years<-1980:max(ers$annee)
## NbYear<-length(years)
## ccm0<-ccm
## model_var_md<-fn_pred.set(mod=md,data=ccm0)$the_terms
## model_var_mpa<-fn_pred.set(mod=mpa,data=ccm0)$the_terms
## model_var<-unique(c(model_var_md,model_var_mpa))
## fnsetdefault<-function(var,default,dmv){
## 	if (var%in%colnames(dmv)) dmv[,var]<-default 
## 	dmv}
## ccm0<-fnsetdefault("cs_height",0,ccm0)
## ModelYear0S<-array(0,c(dim(ccm)[1],NbYear)) 
## for(i in 1:length(years)){
## 	year<-years[i]
## 	ccm0$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm0,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
## 	ccm0$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=ccm0,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
## 	ccm0$pred_d_pa<-ccm0$pred_d*ccm0$pred_pa
## 	ModelYear0S[,i]<-ccm0$pred_d_pa/100*ccm0$riverarea
## }
## colnames(ModelYearS)<-years
## #...........................................................;
## Bbest<-colSums(ModelYear0S,na.rm=T)*0.05*wsilver+
## 		yglass*(wsilver/wyellow)*exp(-M*Lifespan)+
## 		yyellow_BE*(wsilver/wyellow)*exp(-M*(Lifespan-Lyellow))
## print(Bbest[length(Bbest)]) ## Bbest 2013
## ############# B pristine ##########################
## B0<-mean(Bbest[1:10])
## print(B0)
## ############ Représentation graphiques des 3Bs ##############
## #Bcurrent, Bbest, Bo on the same graph # egalement en toogle to comment car il est vilain si je le lance pas ligne par ligne
## 
## Indicators<-c('Bpot','Bcurrent','Bbest','B0')
## Values<-c(print(Bpot[length(Bpot)]),print(Bcurrent[length(Bcurrent)]),print(Bbest[length(Bbest)]),print(B0))
## Values<-round(Values)
## Bs<-data.frame(Indicators,Values)
## xBs <- xtable(x = Bs, 
## 		digits=c(0,0,0),
## 		label = "TaBs",
## 		caption = str_c("Indicators of escapement for the Lesse basin in 2013. The values are depending upon parameter choice. Do not trust this table!"))
## align(xBs)<- c("l","l","r")
## digit=c(0,0,0)
## o<-print(xBs, file = str_c(ddatawd,"/3B_lesse_2013.tex"), 
## 		table.placement = "htbp",
## 		caption.placement = "bottom",
## 		NA.string = "",
## 		include.rownames=FALSE)	
## 
## # table_summary_Lesse_2013.tex
## # table_summary_Lesse_1980.tex
## # 3B_lesse_2013.tex 
## 
## ################ comparaisons de densités ##################################
## 
## densK<-read.table(str_c(ddatawd,"/densites_lesse.csv"), h=T, dec=",", sep=";")
## densK$d<-densK$d/100 # pour avoir en 100m²
## compdens<-merge(ccm,densK,by="wso1_id")
## colnames(compdens) # compdens$d et compdens$pred_d_pa --> ici pour 2013
## compdens<-data.frame(compdens$wso1_id,compdens$d,compdens$pred_d_pa)
## colnames(compdens)<-c("wso1_id","dk","dp")
## x11()
## plot(compdens$dk,compdens$dp) # le modèle prédit deux fois moins que les données de pêches mais la distribution est la même
## cor.test(compdens$dk,compdens$dp) # 0.7106543
## 
## #### largeurs
## compdens<-merge(ccm,densK,by="wso1_id")
## compdens<-data.frame(compdens$wso1_id,compdens$l,compdens$riverwidth)
## colnames(compdens)<-c("wso1_id","lk","lccm")
## plot(compdens$lk,compdens$lccm) 
## cor.test(compdens$lk,compdens$lccm) # 0.5049405 pas bon ca...
## largK<-read.table("C:/Users/user/workspace/trunk/sweave/data/largeurs_benoit.csv", h=T, dec=",", sep=";")
## compdens<-merge(ccm,largK,by="wso1_id")
## compdens<-data.frame(compdens$wso1_id,compdens$E_wettedwidth,compdens$riverwidth)
## colnames(compdens)<-c("wso1_id","lk","lccm")
## plot(compdens$lk,compdens$lccm) 
## cor.test(compdens$lk,compdens$lccm) # 36%
## ##
## 



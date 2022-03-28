# This is a trial to get the maps into R
# note : rgdal fails to load the postgis files so we have to pass by exporting shapes
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################
#**********************************************************#
#     Downloading init (library & codes necessary)         #
#**********************************************************#
source("EDACCM/init.r")
#-----------------------------------#
# Chargement des couches SIG
#-----------------------------------#
necessary = c('sp', 'maptools','rgdal')
if(!all(necessary %in% installed.packages()[, 'Package']))
	install.packages(c('sp', 'maptools','rgdal'), dep = T)
library(sp)
library(maptools)
library(rgdal)
#library(rgdal)
#CE=readShapePoly("EDAcommun/data/bdcarthage/noeuds.shp")
#CE_simp=readShapeLines("EDAcommun/data/bdcarthage/COURS_EAU.SHP")
source("EDAcommun/prg/init/fonctions_graphiques.r")
library(lattice)
trellis.par.set(set = FALSE, regions = list(col = bpy.colors(n =100,
						cutoff.tails=0.1,
						alpha=1)))
#-----------------------------------#
# Lecture de shapefiles
#-----------------------------------#

# TRIAL USING OGR DRIVERS
#ogrInfo(dsn, layer, input_field_name_encoding=NULL)
dsn=paste(shpwd,"riversegments_bretagne.shp",sep="")
ogrInfo(dsn,"riversegments_bretagne")
#readOGR(dsn, layer, verbose = TRUE, p4s=NULL, 
#		stringsAsFactors=default.stringsAsFactors(), drop_unsupported_fields=FALSE,
#		input_field_name_encoding=NULL, pointDropZ=FALSE, dropNULLGeometries=TRUE,
#		useC=TRUE)
# Apparently two methods to get to the same results.
rb<-readOGR(dsn,"riversegments_bretagne")
bbox(rb)
summary(rb)
#rb<-readShapeLines(paste(shpwd,"riversegments_bretagne.shp",sep=""))
cb=readShapePoly(paste(shpwd,"catchments_bretagne.shp",sep=""))
summary(cb)
gpclibPermit() #You need to execute gpclibPermit()  to enable gpclib.
cb1<-fortify(cb,region="wso1_id")


cb2=cbind(coordinates(cb),as.data.frame(cb))
colnames(cb2)<-c("X","Y",colnames(cb2)[3:ncol(cb2)])

library(ggplot2)
ggplot(cb1,aes(x =long, y = lat))+geom_polygon(aes(group = group))

ggplot(cb,aes(x =long, y = lat,colour=temp_mean))+geom_polygon(aes(group = group))
str(cb2)
ggplot(cb2,aes(x =X, y = Y))+geom_polygon()
#head(riversegments_bretagne)
plot(cb)
plot(rb,add=T,col="blue")
dfcb=as.data.frame(cb)
library(ggplot2)


#----------------------------------------------------------
# graphique des pourcentages de surf artificielles par bassins (essai ggplot2)
#---------------------------------------------------------------
cb=readShapePoly(paste(shpwd,"catchments_bretagne.shp",sep=""))
req=new("RequeteODBC")
req@baseODBC<-baseODBCccm
req@sql<-"select wso1_id,artificial_surfaces_11_13/catchment_area as p_art from clc.surf_area1_bretagne"
req<-connect(req)
surf<-req@query
gpclibPermit() #You need to execute gpclibPermit()  to enable gpclib.
cb1<-fortify(cb,region="wso1_id") # transforme en data.frame avec long et lat mais perd les autres variables
#str(cb1)
cb2<-merge(cb1,surf,by.x="id",by.y="wso1_id") # il faut donc faire le merge après cette étape

# Je n'y arrive pas avec ggplot2, fortify(model,data, region) ne garde pas les variables du dataframe
library("ggplot2")
x11(20,12)
ggplot(cb2,aes(x =long, y = lat,group=group))+
		geom_polygon(aes(fill=p_art))+
		scale_fill_gradientn(colour = topo.colors(10))+
		geom_path( colour = "white",size = .2)+
		opts(title="Pourcentage d'urbanisation du bassin")

# ci dessous ne marche pas
ggplot(cb2,aes(x =long, y = lat,fill=p_art))+geom_polygon(aes(group = group))+coord_map(project="lambert", lat0 = 50,lat1=45)
ggplot(cb2,aes(x =long, y = lat,fill=p_art))+geom_polygon(aes(group = group))+coord_map(project="conic",lat0=52)

#----------------------------------------------------------
# graphique des pourcentages de surf artificielles par bassins (france)
#---------------------------------------------------------------
cb=readShapePoly(paste(shpwd,"catchments_france.shp",sep=""))
req=new("RequeteODBC")
req@baseODBC<-baseODBCccm
req@sql<-"select wso1_id,artificial_surfaces_11_13/catchment_area as p_art from clc.surf_area1_bretagne"
req<-connect(req)
surf<-req@query
gpclibPermit() #You need to execute gpclibPermit()  to enable gpclib.
cb1<-fortify(cb,region="wso1_id") # transforme en data.frame avec long et lat mais perd les autres variables
#str(cb1)
cb2<-merge(cb1,surf,by.x="id",by.y="wso1_id") # il faut donc faire le merge après cette étape



# ? mapproj::mapproject #projections


library(maps)
map('france', fill = TRUE, col = 3)
map_data("france")
str(map_data("county"))

#-----------------------------------#
# Traitement des données de noeuds de la version v0.1
#-----------------------------------#

load(paste(datawd,"/dataEDAcommun/chainage/parcours_source/noeud&troncon_final.RData",sep=""))
ex(colnames(noeuds_final))
noeuds_1<-read.delim(paste(datawd,"/dataEDAcommun/amorce_mer/bassin final/source/troncon_parcouru_source.txt",sep=""),sep="\t")
#write.table(noeuds_final,file=paste(datawd,"/dataEDAcommun/chainage/parcours_source/noeud_troncon_final.csv",sep=""),sep=";",row.names=FALSE,col.names=TRUE)
str(noeuds_final)
str(noeuds_1)
noeuds_final.1<-merge(noeuds_1[,c("nouveau_noeud_aval","dist_source_max_aval")],noeuds_final,by.x="nouveau_noeud_aval",by.y="Id_BDCARTHAGE")
plot(noeuds_final.1$dist_source_max_aval,noeuds_final.1$distance_source) # inquiétant non ?
str(noeuds_final.1)
noeuds_final.1[is.infinite(noeuds_final.1)]
write.table(noeuds_final.1,file=paste(datawd,"/dataEDAcommun/chainage/parcours_source/noeud_troncon_final_2.csv",sep=""),sep=";",row.names=FALSE,col.names=TRUE)
#---------------------------------------------------------------------------------------------
#---------------------------------------------------------------------------------------------
# analyse des relations entre distance source et distance mer pour les projections sur la ccm
#---------------------------------------------------------------------------------------------
#---------------------------------------------------------------------------------------------
source("EDACCM/init.r")
library(lattice)
library(ggplot2)
ccm_bd<-read.csv(paste(datawd,"/dataEDAccm/export_jointure_bdcarthage_ccm.csv",sep=""),sep=";",stringsAsFactors = FALSE)
str(ccm_bd)
ccm_bd$dist_source_ccm=ccm_bd$dist_source_ccm/1000
ccm_bd$dist_sea_ccm=ccm_bd$dist_sea_ccm/1000
ccm_bd$pbstrahler=ccm_bd$strahler_ccm>(ccm_bd$strahler+1) # which strahler are larger in ccm than in bd_carthage, allowing diff of one 
ratio_dist_sea=ccm_bd$dist_sea_ccm/ccm_bd$dist_sea
ccm_bd$pb_ratio_dist_sea<-ratio_dist_sea>2&ccm_bd$dist_sea_ccm>100 # la distance mer est le tripe pour la ccm (peut arriver pour les faibles valeurs)
layout(matrix(c(1,2), 2, 1, byrow = TRUE))
hist(ccm_bd$dist_source,100,ylim=c(50,15000))
hist(ccm_bd$dist_source,100,ylim=c(0,50))
diffsource<-ccm_bd$dist_source_ccm-ccm_bd$dist_source
ratiosource<-ccm_bd$dist_source_ccm/ccm_bd$dist_source
ccm_bd$pbdiffsource<-!((diffsource>-20&diffsource< 20)|(ratiosource>0.7&ratiosource<1.3))
sum(ccm_bd$pbdiffsource,na.rm=TRUE)/nrow(ccm_bd) # 14 % 2027
sum(ccm_bd$pb_ratio_dist_sea,na.rm=TRUE)/nrow(ccm_bd) # 12 0.00087
sum(ccm_bd$pbstrahler,na.rm=TRUE)/nrow(ccm_bd) #3% 457
#sum(!ccm_bd$pbdiffsource&!ccm_bd$pbstrahler&!ccm_bd$pb_ratio_dist_sea,na.rm=TRUE)/nrow(ccm_bd) # 64 % si on garde strahler
# finally I don't trust there is a strahler rank pb
sum(!ccm_bd$pbdiffsource&!ccm_bd$pb_ratio_dist_sea,na.rm=TRUE)/nrow(ccm_bd)  # on garde 74% des données
# histograms
layout(matrix(c(1,2), 1, 2, byrow = TRUE))
hist(ratio_dist_sea[ratio_dist_sea<4],100,main="ratio dist. sea")
abline(v=2,col="red")
mtext(paste(round(sum(ccm_bd$pb_ratio_dist_sea,na.rm=TRUE)/nrow(ccm_bd),2)*100,"% out"),col="red")
hist(diffsource,100,main="ratio dist source",100)
abline(v=-20,col="red")
abline(v=20,col="red")
mtext(paste(round(sum(ccm_bd$pbdiffsource,na.rm=TRUE)/nrow(ccm_bd),3)*100,"% out"),col="red")
# plots
g<-ggplot(ccm_bd)
breaks=as.vector(c(1, 2, 5) %o% 10^(-1:3))
g+geom_point(aes(x=dist_source,y=dist_source_ccm,colour=pbdiffsource),alpha=0.5,size=0.3)+
		geom_abline(slope=1.3,colour="blue",lty=2)+
		geom_abline(slope=0.7,colour="blue",lty=2)+
		#scale_x_log10(name="distance source bd carthage (log scale)",breaks = breaks, labels = breaks,limits=c(1,1000))+
		#scale_y_log10(name="distance source ccm (log scale)",breaks = breaks, labels = breaks,limits=c(1,1000))	+	
		geom_abline(slope=1,colour="brown")
### same with a log scale

breaks=as.vector(c(1, 2, 5) %o% 10^(-1:3))
g1<-g+geom_point(aes(x=dist_source,y=dist_source_ccm,colour=pbdiffsource,alpha=0.5,size=0.3))+
		geom_hline(yintercept=1.3,colour="green")+	
		geom_vline(xintercept=1.3,colour="green")+	
		scale_x_log10(name="distance source bd carthage (log scale)",breaks = breaks, labels = breaks,limits=c(1,1000))+
		scale_y_log10(name="distance source ccm (log scale)",breaks = breaks, labels = breaks,limits=c(1,1000))	+	
		geom_abline(slope=1,colour="brown")
ccm_bd1<-ccm_bd[ccm_bd$pbstrahler,]
g1+geom_point(aes(x=dist_source,y=dist_source_ccm),size=2,data=ccm_bd1,pch=1)

g+geom_point(aes(dist_sea,dist_sea_ccm,colour=pb_ratio_dist_sea))+geom_abline(slope=1,colour="red") +geom_abline(slope=1,intercept=1,colour="green") 
#g+geom_point(aes(dist_sea,dist_sea_ccm,colour=pbdiffsource))+geom_abline(slope=1,colour="red") +geom_abline(slope=1,intercept=1,colour="green") 

g+geom_decale(aes(x=strahler,y=strahler_ccm,colour=pbstrahler),alpha=0.3)



#---------------------------------------------------------------------------------------------
#---------------------------------------------------------------------------------------------
# analyse des relations entre distance source et distance mer pour les projections sur la ccm
# II cas des barrages
#---------------------------------------------------------------------------------------------
#---------------------------------------------------------------------------------------------
source("EDACCM/init.r")
library(lattice)
library(ggplot2)
ccm_bd<-read.csv(paste(datawd,"/dataEDAccm/export_jointure_roe_ccm.csv",sep=""),sep=";",stringsAsFactors = FALSE)
str(ccm_bd)
ccm_bd$dist_source_ccm=ccm_bd$dist_source_ccm/1000
ccm_bd$dist_sea_ccm=ccm_bd$dist_sea_ccm/1000
ccm_bd$pbstrahler=ccm_bd$strahler_ccm>(ccm_bd$strahler+1) # which strahler are larger in ccm than in bd_carthage, allowing diff of one 
ratio_dist_sea=ccm_bd$dist_sea_ccm/ccm_bd$dist_sea
ccm_bd$pb_ratio_dist_sea<-ratio_dist_sea>2&ccm_bd$dist_sea_ccm>100 # la distance mer est le tripe pour la ccm (peut arriver pour les faibles valeurs)
layout(matrix(c(1,2), 2, 1, byrow = TRUE))
hist(ccm_bd$dist_source,100)
hist(ccm_bd$dist_source,100,ylim=c(0,50))
diffsource<-ccm_bd$dist_source_ccm-ccm_bd$dist_source
ratiosource<-ccm_bd$dist_source_ccm/ccm_bd$dist_source
ccm_bd$pbdiffsource<-!((diffsource>-20&diffsource< 20)|(ratiosource>0.7&ratiosource<1.3)|ccm_bd$dist_source>100&ccm_bd$dist_source_ccm>100)
x11()
layout(matrix(c(1,2), 1, 2, byrow = TRUE))
hist(ratio_dist_sea[ratio_dist_sea<4],100,main="ratio dist. sea")
abline(v=2,col="red")
mtext(paste(round(sum(ccm_bd$pb_ratio_dist_sea,na.rm=TRUE)/nrow(ccm_bd),2)*100,"% out"),col="red")
hist(diffsource,100,main="ratio dist source",100)
abline(v=-20,col="red")
abline(v=20,col="red")
mtext(paste(round(sum(ccm_bd$pbdiffsource,na.rm=TRUE)/nrow(ccm_bd),3)*100,"% out"),col="red")
# plots
g<-ggplot(ccm_bd)
breaks=as.vector(c(1, 2, 5) %o% 10^(-1:3))
g+geom_point(aes(x=dist_source,y=dist_source_ccm,colour=pbdiffsource),alpha=0.5,size=0.3)+
		geom_abline(slope=1.3,colour="blue",lty=2)+
		geom_abline(slope=0.7,colour="blue",lty=2)+
		geom_hline(yintercept=100,colour="green")+	
		geom_vline(xintercept=100,colour="green")+
		#scale_x_log10(name="distance source bd carthage (log scale)",breaks = breaks, labels = breaks,limits=c(1,1000))+
		#scale_y_log10(name="distance source ccm (log scale)",breaks = breaks, labels = breaks,limits=c(1,1000))	+	
		geom_abline(slope=1,colour="brown")
### same with a log scale

breaks=as.vector(c(1, 2, 5) %o% 10^(-1:3))
g1<-g+geom_point(aes(x=dist_source,y=dist_source_ccm,colour=pbdiffsource,alpha=0.5,size=0.3))+
		geom_hline(yintercept=2,colour="purple")+	
		geom_vline(xintercept=2,colour="purple")+
		scale_x_log10(name="distance source bd carthage (log scale)",breaks = breaks, labels = breaks,limits=c(1,1000))+
		scale_y_log10(name="distance source ccm (log scale)",breaks = breaks, labels = breaks,limits=c(1,1000))	+	
		geom_abline(slope=1,colour="brown")
ccm_bd1<-ccm_bd[ccm_bd$pbstrahler,]
g1+geom_point(aes(x=dist_source,y=dist_source_ccm),size=2,data=ccm_bd1,pch=1)

g+geom_point(aes(dist_sea,dist_sea_ccm,colour=pb_ratio_dist_sea))+geom_abline(slope=1,colour="red") +geom_abline(slope=1,intercept=1,colour="green") 
#g+geom_point(aes(dist_sea,dist_sea_ccm,colour=pbdiffsource))+geom_abline(slope=1,colour="red") +geom_abline(slope=1,intercept=1,colour="green") 

g+geom_decale(aes(x=strahler,y=strahler_ccm,colour=pbstrahler),alpha=0.3)

sum(ccm_bd$pbdiffsource,na.rm=TRUE)/nrow(ccm_bd) # 12 % 7901
sum(ccm_bd$pb_ratio_dist_sea,na.rm=TRUE)/nrow(ccm_bd) # 0.0022 148 
sum(ccm_bd$pbstrahler,na.rm=TRUE)/nrow(ccm_bd) #2% 1702
#sum(!ccm_bd$pbdiffsource&!ccm_bd$pbstrahler&!ccm_bd$pb_ratio_dist_sea,na.rm=TRUE)/nrow(ccm_bd) # 64 % si on garde strahler
# finally I don't trust there is a strahler rank pb
sum(!ccm_bd$pbdiffsource&!ccm_bd$pb_ratio_dist_sea,na.rm=TRUE)/nrow(ccm_bd)  # on garde 64% des données
# histograms

#########################################
# travail pour Elvira
########################################

elvi<-read.table("clipboard",header=TRUE)
elvi_id<-unique(elvi$WSO_ID)[unique(elvi$WSO_ID)!=999]
elvi<-paste("(",paste(elvi_id,collapse=","),")",sep="")
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="Western")
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="Ireland")
ccm<-loaddb(ccm)# 958 lines
unique(elvi$WSO_ID)%in%ccm@data$wso_id
wso<-new("BaseEda",
		baseODBC="baseODBCccm",
		schema="europe",
		table="wso",
		prkey="id")
wso<-loaddb(wso)
# here I'm replacing the data with new ones before importing
wso@data<-data.frame("id"=NA,"wso_id"=unique(elvi$WSO_ID),"area"="'Elvira_s_segments'")
insert_into(wso,columns=c("wso_id","area"))




ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="Elvira_s_segments")
ccm<-loaddb(ccm)# 126222 lines
#bp bassins non parcourus
bp<-unique(ccm@data[!is.na(ccm@data$cum_len_sea),"wso_id"]) # 53141
vbp<-paste("(",paste(bp,collapse=","),")",sep="")
requete<-new("RequeteODBC")
requete@baseODBC<-get(ccm@baseODBC)
requete@sql=  paste("delete from europe.wso where wso_id in",vbp," and area='Elvira_s_segments'")
requete<-connect(requete) 
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="Elvira_s_segments")
ccm<-loaddb(ccm)# 53141 lines
ccm1<-distance_sea_fromnodes(ccm)
import_column(ccm1,newcolumn="cum_len_sea",newcolumntype="numeric",display=TRUE)
"showmerequest"<-1
write.table(ccm1@data,file="elvira.csv",sep=";",row.names=FALSE)		


#########################
# STATIONS ORIA GV
###########################
source("EDACCM/init.r")
library(RODBC)
stgv<-odbcConnectExcel("C:/eda/oria/POSE/EDA/DATOSPARAEDA/GV/GVanguila.xls")
# Erreur dans scan(file, what, nmax, sep, dec, quote, skip, nlines, na.strings,  : 
#   la ligne 2 n'avait pas 13 éléments
 # stationsgv

stgv<-sqlFetch(stgv,'DATA')
odbcCloseAll()
stgv<-stgv[,2:8]
str(stgv)
station<-stgv[,c(2,2,1,2,4,5,6,7,2)]
colnames(station)<-c(
"st_id",
"st_ecoregion",
"st_river",
"st_name",
"st_x",
"st_y",
"st_z",
"st_pk_des",
"the_geom")
station[,c(2,4,9)]<-NA
station<-station[induk(station$st_id),]
write.table(station,file="C:/eda/oria/POSE/EDA/DATOSPARAEDA/GV/stationGV.csv",sep=";",row.names=FALSE)

###########################################################
# OPERATIONS ORIA GV
########################################################
setwd("C:/Documents and Settings/cedric/Mes documents/Migrateur/programmes/workspace3.5/EDA")
source("EDACCM/init.r")
library(RODBC)
opgv<-odbcConnectExcel("C:/eda/oria/POSE/EDA/DATOSPARAEDA/GV/GVanguila.xls")
# Erreur dans scan(file, what, nmax, sep, dec, quote, skip, nlines, na.strings,  : 
#   la ligne 2 n'avait pas 13 éléments
# opgv operationsgovernement
opgv<-sqlFetch(opgv,'DATA')
opgv<-opgv[,-c(5:8)]
str(opgv)
colnames(opgv)<-c('op_date','op_river','op_st_id','op_id','op_surf',
		'op_methodest','op_fishingobj','op_nbpas','op_ef_wetted_area',
		'op_density','op_nbtot','op_nbp1','op_nbp2','op_nbp3',
		'op_nb150','op_nb150_300','op_nb300_450','op_nb_450_600',
		'op_nb_600','op_glass_eel_transport')
opgv<-opgv[c(1:324),]		
# sizestructuregv
ssgv<-read.csv("C:/eda/oria/POSE/EDA/DATOSPARAEDA/GV/biometriasGVesti.csv",sep=";", stringsAsFactors=FALSE)
# samplednumbergv
# this file contains information about the number of eel sampled for size for extrapolation
# Issued from biometricasGV.xls
sngv<-read.csv("C:/eda/oria/POSE/EDA/DATOSPARAEDA/GV/sample_number.csv",sep=";", stringsAsFactors=FALSE)
odbcCloseAll()

# I will calculate size structures below
str(ssgv) # 3790 obs. of  6 variables:

colnames(ssgv)<-c("op_id","op_date","op_pas","numbers","size","weight")
ssgv<-ssgv[!is.na(ssgv$numbers),]
ssgv$weight<-as.numeric(ssgv$weight)
library(ggplot2)
g<-ggplot(ssgv,aes(x=size,y=weight))
g+geom_point(aes(col=numbers))
repeated<-ssgv[ssgv$numbers>1,]
ssgv<-ssgv[ssgv$numbers==1,]

# reintegrating repeated numbers
repeated1<-repeated[1,]
repeated1[,]<-NA
for (i in 1 :nrow(repeated)){
	li<-repeated[i,,drop=FALSE]
	li$weight=li$weight/li$numbers
 	for(j in 1:repeated[i,"numbers"]){		
 repeated1<-rbind(repeated1,li)
	}	
}
repeated1<-repeated1[-1,]
repeated1$numbers<-1
ssgv<-rbind(ssgv,repeated1)
library(ggplot2)
g<-ggplot(ssgv,aes(x=size,y=weight))
g+geom_point()


#Calculating the number of individuals by sampling code and length range... 
# < 150
ssgv$size=ssgv$size*10

len1 <- ssgv[ssgv$size<150, ] # Choosing just the ssgv that correspond to this length range.
num1 <- as.data.frame(tapply (len1$numbers, len1$op_id, sum))     # Making the ssgv frame...
num1 <- na.omit(num1)   #Putting out the missing values, just to be sure that this ssgvframe matches with the final one (ORIAEDA.xls)
#write.table(num1, "LD1.txt", sep="\t", col.names=NA)   # I write it on a table
mtch<-match(rownames(num1),opgv$op_id)
indexna<-!is.na(mtch)
print(paste("missing stations=",rownames(num1)[!indexna]))
opgv[mtch[indexna],"op_nb150"]<-num1[indexna,1]
#  [150-300)
len2 <- ssgv[ssgv$size>=150 & ssgv$size<300, ]
num2 <- as.data.frame(tapply (len2$numbers, len2$op_id, sum), rm.na=T)
num2 <- na.omit(num2)
#write.table(num2, "LD2.txt", sep="\t", col.names=NA)
mtch<-match(rownames(num2),opgv$op_id)
indexna<-!is.na(mtch)
print(paste("missing stations=",rownames(num2)[!indexna]))
opgv[mtch[indexna],"op_nb150_300"]<-num2[indexna,1]
# [300-450)
len3 <- ssgv[ssgv$size>=300 & ssgv$size<450, ]
num3 <- as.data.frame(tapply (len3$numbers, len3$op_id, sum))
num3 <- na.omit(num3)
mtch<-match(rownames(num3),opgv$op_id)
indexna<-!is.na(mtch)
print(paste("missing stations=",rownames(num3)[!indexna]))
opgv[mtch[indexna],"op_nb300_450"]<-num3[indexna,1]
#write.table(num3, "LD3.txt", sep="\t", col.names=NA)

# [450-600)
len4 <- ssgv[ssgv$size >= 450 & ssgv$size <600, ]
num4 <- as.data.frame(tapply (len4$numbers, len4$op_id, sum))
num4 <- na.omit(num4)
mtch<-match(rownames(num4),opgv$op_id)
indexna<-!is.na(mtch)
print(paste("missing stations=",rownames(num4)[!indexna]))
opgv[mtch[indexna],"op_nb_450_600"]<-num4[indexna,1]
#write.table(num4, "LD4.txt", sep="\t", col.names=NA)

# For individuals len smaller than 150
len5 <- ssgv[ssgv$size >= 600, ]
num5 <- as.data.frame(tapply (len5$numbers, len5$op_id, sum))
num5 <- na.omit(num5)
mtch<-match(rownames(num5),opgv$op_id)
indexna<-!is.na(mtch)
print(paste("missing stations=",rownames(num5)[!indexna]))
opgv[mtch[indexna],"op_nb_600"]<-num5[indexna,1]
#write.table(num5, "LD5.txt", sep="\t", col.names=NA)

#edit(opgv)
#opgv<-merge(opgv,sngv, by="op_id")
res<-cbind(opgv[,c('op_id','op_nbtot')],rowSums(opgv[,c('op_nb150','op_nb150_300','op_nb300_450','op_nb_450_600',
		'op_nb_600')],na.rm=TRUE),opgv$"sample_number")
ex(res)
opgv[,'op_nbtot']<-rowSums(opgv[,c('op_nb150','op_nb150_300','op_nb300_450','op_nb_450_600',
						'op_nb_600')],na.rm=TRUE)
write.table(opgv,file="C:/eda/oria/POSE/EDA/DATOSPARAEDA/GV/operationGV.csv",sep=";",row.names=FALSE)

ssgv<-ssgv[ssgv$op_id %in% opgv$op_id,]
write.table(ssgv,file="C:/eda/oria/POSE/EDA/DATOSPARAEDA/GV/fishGV.csv",sep=";",row.names=FALSE)

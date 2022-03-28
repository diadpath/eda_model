# 
# 
# Author: cedric.briand
###############################################################################


ers
str(ers)
ers$NCS
ers$d
nrow(ers) # 2470
nrow(ers_full) # 2751
dplyr::glimpse(ers)
plot(ers$mdxmpa,ers$d)
ers$totalnumber
ers$ef_wetted_area
ers$ob_origin
hist(ers$ef_wetted_area,500)
ers<-merge(ers,ccm[,c("wso1_id","emu_coun_abrev")],by="wso1_id")
par( mfrow=c(2,1))
hist(ers[ers$emu_coun_abrev=='BE',"ef_wetted_area"],500,main="BE",xlim=c(0,5000))
hist(ers[ers$emu_coun_abrev=='FR',"ef_wetted_area"],500,main="FR",xlim=c(0,5000))
# Pour rappel on a
ccm$riverareakm<-(ccm$riverwidth*ccm$shape_leng)/10^6   #(riverwidth (m) * shape_leng (m))/10^6 -->km²
ccm$nb_eel_per_segment<-ccm$pred_d*ccm$pred_mpa*ccm$riverarea/100  #Nb of eel per segment densities are calculated per 100 m2 
# comment calcule t'on d

layout(matrix(c(1:4),2,2))
hist(100*ers$d,100,xlim=c(0,250),main="eel.100 m-2")
boxplot(100*ers$d[ers$d>0],log="y",main="eel.100 m-2 >0")
hist(xlab="wetted area m2",ers[ers$emu_coun_abrev=='BE',"ef_wetted_area"],500,main="BE",xlim=c(0,5000))
hist(xlab="wetted area m2",ers[ers$emu_coun_abrev=='FR',"ef_wetted_area"],500,main="FR",xlim=c(0,5000))

ggplot(ers)+geom_bar(aes(x=d,fill=emu_coun_abrev))



# ========================================================
# Chargement des cartes
#=========================================================
load(file=paste(datawd,"/dataEDAccm/ers_full_Meuse.RData",sep=""))
#pgsql2shp -f "C:/Users/user/workspace/EDAdata/dataEDAccm/shape/mapstationmeuse" -h 1.100.1.6 -p 5432 -u postgres -g the_geom -r -k eda2 "select id,st_transform(the_geom,4326) as the_geom,op_id from dbeel.observation_places_ccm_500 where  op_gis_layername='BDMAP' or op_gis_layername='STATIONS';"
#pgsql2shp -f "C:/Users/user/workspace/EDAdata/dataEDAccm/shape/mapobstaclemeuse" -h 1.100.1.6 -p 5432 -u postgres -g the_geom -r -k eda2 "select id,st_transform(the_geom,4326) as the_geom,op_id from dbeel.observation_places_ccm_500 where  op_gis_layername='OBSTACLES' or op_gis_layername='roe';"
#pgsql2shp -f "C:/Users/user/workspace/EDAdata/dataEDAccm/shape/mapemumeuse" -h 1.100.1.6 -p 5432 -u postgres -g geom -r -k wgeel "select gid,geom,emu_coun_abrev,emu_name,emu_name_short from carto.t_emuagreg_ema where emu_coun_abrev='BE' or emu_coun_abrev='LU' or emu_coun_abrev='NL' or emu_name='Meuse'  or emu_name='Maas' or emu_name_short='FR_Arto' ;"
#pgsql2shp -f "C:/Users/user/workspace/EDAdata/dataEDAccm/shape/Meu" -h 1.100.1.6 -p 5432 -u postgres -g the_geom -r -k eda2 "select wso1_id,ST_transform(ST_SimplifyPreserveTopology(the_geom,50),4326) as the_geom from ccm21.riversegments where wso1_id in (select wso1_id from europe.wso1 where area='Meuse');"
# This command is used to generate a shape follow instructions
# it will use the data 
#exportshape(ccm,host="1.100.1.6",area="Meuse")

# the following is developped in BaseEdamodel.R but I need models to make it run.
# So I repeat everything manually there (no class method)
library(sp)
dsn=str_c(shpwd,"mapemumeuse",".shp")
fond<-readOGR(dsn,"mapemumeuse")
#print(CRSargs(CRS("+init=epsg:4326")))
fond<-spTransform(fond,CRS("+init=epsg:4326"))
#assign(x="fond",value=fond, envir=.GlobalEnv)
#Elvira replace host="localhost" or use simply exportshape(ccm,area="Ireland")
dsn=str_c(shpwd,"Meu",".shp")
mapccm<-readOGR(dsn,"Meu")
dsn=str_c(shpwd,"mapstationmeuse",".shp")
mapstation<-readOGR(dsn,"mapstationmeuse")

#require(dplyr)
#ers_full_fr<-dplyr::select(ers_full,name,ob_dp_name,densCS,ef_fishingmethod,ob_id,op_id,wso1_id)%.%
#		filter(ob_dp_name =="Laurent Beaulaton")%.%
#		group_by(op_id,name)%.%
#		summarize(n = n())%.%
#		arrange(op_id)				
#tolower(ers_full_fr[,1])
#		
#
#mapstationtest<-select(mapstation@data,op_id)%.%arrange(op_id)%.%group_by(op_id)%.%
#		summarize(n = n())
#mapstationtest[1,1]

nrow(mapstation@data) #12317
mapstation@data[,"x"]<-coordinates(mapstation)[,1]
mapstation@data[,"y"]<-coordinates(mapstation)[,2]

#mapstation@data$op_id%in%tolower(ers_full$op_id)
# je ne prends pas toutes les stations....
mapstation1<-mapstation[mapstation@data$op_id%in%tolower(ers_full$op_id),]
#891
plot(fond,col="grey80")
plot(mapccm,col="blue",add=TRUE)
title(iconv("Meuse", "utf-8"))
points(mapstation1,
		col="red",
		bg="red",
		pch=21,
		cex=0.5
)
dens<-ers_full[,"densCS"]
# mean density per station (all years)
dens=data.frame(dens=tapply(dens,ers_full[,"op_id"],mean,na.rm=TRUE),op_id=names(
				tapply(dens,ers_full[,"op_id"],mean,na.rm=TRUE)))
# summary(ers_full)
mapstation1@data<-merge(mapstation1@data,dens,by="op_id",all.x=FALSE,all.y=TRUE)
nb=data.frame(nb=tapply(ers_full[,"op_id"],ers_full[,"op_id"],length),
		op_id=names(tapply(ers_full[,"op_id"],ers_full[,"op_id"],length)))
mapstation1@data<-merge(mapstation1@data,nb,by="op_id",all.x=FALSE,all.y=TRUE)
bb<-bbox(mapstation1)
elargit<-function(bb,coeff1,coeff2){
	if (bb[1,1]<0){
		bb[1,1]<-bb[1,1]+bb[1,1]*coeff1
	} else{
		bb[1,1]<-bb[1,1]-bb[1,1]*coeff1
	}
	if (bb[1,2]<0){
		bb[1,2]<-bb[1,2]-bb[1,2]*coeff1
	} else{
		bb[1,2]<-bb[1,2]+bb[1,2]*coeff1
	}
	if (bb[2,1]<0){
		bb[2,1]<-bb[2,1]+bb[2,1]*coeff2
	} else{
		bb[2,1]<-bb[2,1]-bb[2,1]*coeff2
	}
	if (bb[2,2]<0){
		bb[2,2]<-bb[2,2]-bb[2,2]*coeff2
	} else{
		bb[2,2]<-bb[2,2]+bb[2,2]*coeff2
	}
	return(bb)
}
bb<-elargit(bb,0.001,0.005)
#====================================================================
x11()
plot(fond,col="grey80",xlim=bb[1,],	ylim=bb[2,])
title(iconv("Observed densities per electrofishing eel.m-2", "utf-8"))
mypalette= colorRampPalette(c("darkblue","orange","azure4","deeppink","red"))
niveaux =cut(mapstation1[["dens"]],c(-0.01,0,0.01,0.05,max(mapstation1[["dens"]],na.rm=TRUE)))
couleur=mypalette(length(levels(as.factor(niveaux))))[match(niveaux,levels(as.factor(niveaux)))]
cex<-as.numeric(cut(mapstation1[["nb"]],c(0,1,5,10,50,100)))/3
cex.name<-levels(cut(mapstation1[["nb"]],c(0,1,5,10,50,100)))
points(mapstation1,
		mapstation1[["mean_dens"]],
		col=couleur,
		bg=couleur,
		pch=21,
		cex=cex)
legend(    x= "bottomleft",
		title="Classes",
		legend= levels(niveaux)    ,
		pch=19,
		xjust=0,
		pt.cex=1.5,
		col=c(mypalette(length(levels(as.factor(niveaux))))),
		horiz=FALSE,
		bty="n" )
legend( x= "bottomright",
		title="Nb",
		legend= cex.name,
		pch=19,
		col=c("grey"),
		pt.cex=unique(cex)[order(unique(cex))],
		horiz=FALSE,
		bty="n" )



#===================================
# Analyse des surface en eau
#==================================

dens=ers[,c("op_id","d","ef_wetted_area","op_placename","ob_starting_date")]
#str(dens)
mapstation2<-mapstation
mapstation2@data<-merge(mapstation@data,dens,by="op_id",all.x=FALSE,all.y=TRUE)

x11()
plot(fond,col="grey80",xlim=bb[1,],	ylim=bb[2,])
title(iconv("Observed densities per electrofishing eel.m-2", "utf-8"))
mypalette= colorRampPalette(c("darkblue","orange","azure4","deeppink","red"))
niveaux =cut(mapstation1[["dens"]],c(-0.01,0,0.01,0.05,max(mapstation1[["dens"]],na.rm=TRUE)))
couleur=mypalette(length(levels(as.factor(niveaux))))[match(niveaux,levels(as.factor(niveaux)))]
cex<-as.numeric(cut(mapstation1[["nb"]],c(0,1,5,10,50,100)))/3
cex.name<-levels(cut(mapstation1[["nb"]],c(0,1,5,10,50,100)))
points(mapstation1,
		mapstation2[["d"]],
		col=couleur,
		bg=couleur,
		pch=21,
		cex=cex)
legend(    x= "bottomleft",
		title="Classes",
		legend= levels(niveaux)    ,
		pch=19,
		xjust=0,
		pt.cex=1.5,
		col=c(mypalette(length(levels(as.factor(niveaux))))),
		horiz=FALSE,
		bty="n" )
legend( x= "bottomright",
		title="Nb",
		legend= cex.name,
		pch=19,
		col=c("grey"),
		pt.cex=unique(cex)[order(unique(cex))],
		horiz=FALSE,
		bty="n" )
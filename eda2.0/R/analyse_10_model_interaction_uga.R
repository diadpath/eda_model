# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#library(gam)
#library(effects)
#library(car)

#valpardef<-2008 #quelle valeur par défaut prendre ? NA, 0, ou une année 1983/1984/2008/2009? ou le début de la période pour chaque UGA
#valpardef<-NA #quelle valeur par défaut prendre ? NA, 0, ou une année 1983/1984/2008/2009? ou le début de la période pour chaque UGA

#Regroupement Rhin et Meuse dans UGA11

duga<-function(data,valpardef){
	data$UGA1<-ifelse(data$uga=="Adour",data$annee,valpardef)
	data$UGA2<-ifelse(data$uga=="ArtoisPicardie",data$annee,valpardef)
	data$UGA3<-ifelse(data$uga=="Bretagne",data$annee,valpardef)
	data$UGA4<-ifelse(data$uga=="Corse",data$annee,valpardef)
	data$UGA5<-ifelse(data$uga=="Garonne",data$annee,valpardef)
	data$UGA6<-ifelse(data$uga=="Loire",data$annee,valpardef)
	data$UGA7<-ifelse(data$uga=="Meuse",data$annee,valpardef)
	data$UGA8<-ifelse(data$uga=="Rhin",data$annee,valpardef)
	data$UGA9<-ifelse(data$uga=="RhoneMediterranee",data$annee,valpardef)
	data$UGA10<-ifelse(data$uga=="SeineNormandie",data$annee,valpardef)
	data$UGA11<-ifelse(data$uga%in%c("Meuse","Rhin"),data$annee,valpardef)
	return(data)
}
#Adour, Bretagne, Garonne, Loire, Rhone Mediterranée, Seine Normandie :1984
#Artois Picardie : 1987, Corse : 1988, Rhin :1985, Meuse : 2000
valpardef1<-1984
valpardef2<-1987
valpardef3<-1984
valpardef4<-1988
valpardef5<-1984
valpardef6<-1984
valpardef7<-2000
valpardef8<-1985
valpardef9<-1984
valpardef10<-1984
valpardef11<-1984

duga2<-function(data){
data$UGA1<-ifelse(data$uga=="Adour",data$annee,valpardef1)
data$UGA2<-ifelse(data$uga=="ArtoisPicardie",data$annee,valpardef2)
data$UGA3<-ifelse(data$uga=="Bretagne",data$annee,valpardef3)
data$UGA4<-ifelse(data$uga=="Corse",data$annee,valpardef4)
data$UGA5<-ifelse(data$uga=="Garonne",data$annee,valpardef5)
data$UGA6<-ifelse(data$uga=="Loire",data$annee,valpardef6)
data$UGA7<-ifelse(data$uga=="Meuse",data$annee,valpardef7)
data$UGA8<-ifelse(data$uga=="Rhin",data$annee,valpardef8)
data$UGA9<-ifelse(data$uga=="RhoneMediterranee",data$annee,valpardef9)
data$UGA10<-ifelse(data$uga=="SeineNormandie",data$annee,valpardef10)
data$UGA11<-ifelse(data$uga=="Rhin"|data$uga=="Meuse",data$annee,valpardef11)
return(data)
}



# check for interactions example
#wt<-wind*temp
#ozone.gam3 <- gam(ozone~s(temp)+s(wind)+s(rad)+s(wt))
#summary(ozone.gam3)
#plot(ozone.gam3, resid=T, pch=16)

#gam1<-gam(d~s(annee,by=as.numeric(as.factor(uga))),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
#Ne fonctionne pas
#gam1<-gam(d~annee:as.factor(uga)+s(elev_mean),data=ers[ers$totalnumber>0,],family=Gamma(link=log));summary(gam1)
#fonctionne

#valpardef<-2008  # année où l'ensemble des UGA ont des relevés
ers<-duga(ers,2008)
#gam1<-gam(d~s(annee)+s(UGA1)+s(UGA2)+s(UGA3)+s(UGA4)+s(UGA5)+s(UGA6)++s(UGA9)+s(UGA10)+s(UGA11),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
#Erreur dans gam.match(data) : 
#		A smoothing variable encountered with 3 or less unique values; at least 4 needed

#Suppression de UGA7 et UGA8 (suppression de Rhin et Meuse)
gam1<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
par(mfrow=c(2,5))
plot(gam1,se=T,residuals=T)


#Nouvelles variables
ers$p_unimpact<-ers$p_no_impact+ers$p_wet



mduga17<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga29<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga31<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga41<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga53<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga55<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga65<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga67<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga77<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga89<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)



#Modèle de densité avec s=3
mduga98<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga99<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga100<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga101<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga102<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga103<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga104<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga105<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga106<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga107<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga108<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga109<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga110<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga111<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga112<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga113<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga114<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga115<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga116<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga117<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga118<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga119<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga120<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga121<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga122<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga123<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga124<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga125<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga126<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga127<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga128<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga129<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga130<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga131<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga132<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga133<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga134<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga135<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga136<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga137<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga138<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga139<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga140<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga141<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga142<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga143<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga144<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga145<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

#Avec 3 classes CLC (urban, agricultural, unimpact) mais que deux variables sélectionnées
mduga146<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga147<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga148<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga149<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga150<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga151<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga152<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga153<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga154<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga155<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga156<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga157<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga158<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga159<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga160<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga161<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga162<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga163<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga164<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga165<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga166<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga167<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga168<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga169<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga170<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga171<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga172<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga173<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga174<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga175<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga176<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga177<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga178<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga179<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga180<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga181<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga182<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga183<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga184<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga185<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga186<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga187<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga188<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga189<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga190<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga191<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga192<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga193<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga194<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga195<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga196<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga197<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga198<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga199<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga200<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga201<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga202<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga203<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga204<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga205<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga206<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga207<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga208<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga209<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga210<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga211<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga212<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga213<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)

mduga214<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga215<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga216<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mduga217<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)



min(AIC(mduga98,mduga99,mduga100,mduga101,mduga102,mduga103,mduga104,mduga105,mduga106,mduga107,mduga108,mduga109,mduga110,mduga111)$AIC)
min(AIC(mduga112,mduga113,mduga114,mduga115,mduga116,mduga118,mduga119,mduga120,mduga121,mduga122,mduga123,mduga124,mduga125,mduga126,mduga127,mduga128,mduga129,mduga130)$AIC)
min(AIC(mduga131,mduga132,mduga133,mduga134,mduga135,mduga136,mduga137,mduga138,mduga139,mduga140,mduga141,mduga142,mduga143,mduga144,mduga145,mduga146,mduga147,mduga148,mduga149,mduga150)$AIC)
AIC(mduga151,mduga152,mduga153,mduga154,mduga155,mduga156,mduga157,mduga158,mduga159,mduga160,mduga161,mduga162,mduga163,mduga164,mduga165,mduga166,mduga167,mduga168,mduga169,mduga170)
AIC(mduga171,mduga172,mduga173,mduga174,mduga175,mduga176,mduga177,mduga178,mduga179,mduga180,mduga181,mduga182,mduga183,mduga184,mduga185,mduga186,mduga187,mduga188,mduga189,mduga190)
AIC(mduga191,mduga192,mduga193,mduga194,mduga195,mduga196,mduga197,mduga198,mduga199,mduga200,mduga201,mduga202,mduga203,mduga204,mduga205,mduga206,mduga207,mduga208,mduga209,mduga210)
AIC(mduga211,mduga212,mduga213,mduga214,mduga215,mduga216,mduga217)

#Liste modèle à sélectionner pour tableau récapitulatif
AIC(mduga126,mduga128,mduga138,mduga140,mduga150,mduga151,mduga152,mduga162,mduga164,mduga174,mduga175,mduga176,mduga186,mduga188,mduga198,mduga200,mduga210,mduga212)


mpauga17<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga29<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga31<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga41<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga53<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga55<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga65<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga67<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga77<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga89<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)



#Modèle de présence/absence avec s=3
mpauga98<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga99<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga100<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga101<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga102<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga103<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga104<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga105<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga106<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga107<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga108<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga109<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga110<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga111<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga112<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga113<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga114<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga115<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga116<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga117<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga118<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga119<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga120<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga121<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga122<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga123<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga124<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga125<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga126<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga127<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga128<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga129<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga130<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga131<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga132<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga133<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga134<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga135<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga136<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga137<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga138<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga139<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga140<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga141<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga142<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga143<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga144<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga145<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

#Avec 3 classes CLC (urban, agricultural, unimpact) mais que deux variables sélectionnées
mpauga146<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga147<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga148<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga149<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga150<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga151<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga152<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga153<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga154<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga155<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga156<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga157<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga158<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga159<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga160<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga161<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga162<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga163<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga164<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga165<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga166<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga167<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga168<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga169<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga170<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga171<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga172<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga173<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga174<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga175<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga176<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga177<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga178<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga179<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga180<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga181<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga182<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga183<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga184<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga185<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga186<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga187<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga188<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga189<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga190<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga191<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga192<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga193<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga194<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga195<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga196<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga197<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga198<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga199<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga200<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga201<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga202<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga203<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga204<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga205<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga206<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga207<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga208<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga209<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga210<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga211<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga212<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga213<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)

mpauga214<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga215<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga216<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)
mpauga217<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial(),na=na.gam.replace)

min(AIC(mpauga98,mpauga99,mpauga100,mpauga101,mpauga102,mpauga103,mpauga104,mpauga105,mpauga106,mpauga107,mpauga108,mpauga109,mpauga110,mpauga111)$AIC)
min(AIC(mpauga112,mpauga113,mpauga114,mpauga115,mpauga116,mpauga118,mpauga119,mpauga120,mpauga121,mpauga122,mpauga123,mpauga124,mpauga125,mpauga126,mpauga127,mpauga128,mpauga129,mpauga130)$AIC)
min(AIC(mpauga131,mpauga132,mpauga133,mpauga134,mpauga135,mpauga136,mpauga137,mpauga138,mpauga139,mpauga140,mpauga141,mpauga142,mpauga143,mpauga144,mpauga145,mpauga146,mpauga147,mpauga148,mpauga149,mpauga150)$AIC)
AIC(mpauga151,mpauga152,mpauga153,mpauga154,mpauga155,mpauga156,mpauga157,mpauga158,mpauga159,mpauga160,mpauga161,mpauga162,mpauga163,mpauga164,mpauga165,mpauga166,mpauga167,mpauga168,mpauga169,mpauga170)
AIC(mpauga171,mpauga172,mpauga173,mpauga174,mpauga175,mpauga176,mpauga177,mpauga178,mpauga179,mpauga180,mpauga181,mpauga182,mpauga183,mpauga184,mpauga185,mpauga186,mpauga187,mpauga188,mpauga189,mpauga190)
AIC(mpauga191,mpauga192,mpauga193,mpauga194,mpauga195,mpauga196,mpauga197,mpauga198,mpauga199,mpauga200,mpauga201,mpauga202,mpauga203,mpauga204,mpauga205,mpauga206,mpauga207,mpauga208,mpauga209,mpauga210)
AIC(mpauga211,mpauga212,mpauga213,mpauga214,mpauga215,mpauga216,mpauga217)

#Liste modèle à sélectionner pour tableau récapitulatif
AIC(mpauga126,mpauga128,mpauga138,mpauga140,mpauga150,mpauga151,mpauga152,mpauga162,mpauga164,mpauga174,mpauga175,mpauga176,mpauga186,mpauga188,mpauga198,mpauga200,mpauga210,mpauga212)


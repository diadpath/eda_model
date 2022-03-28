# Using the calss 
# 
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################

# uga2010
# C:\"Program Files"\PostgreSQL\8.4\bin\pgsql2shp -f "C:\eda\exports_shape\uga2010" -p 5433 -u postgres -P postgres -g the_geom -r -k eda2.0 uga2010.uga
# stationsp2
#C:\"Program Files"\PostgreSQL\8.4\bin\pgsql2shp -f "C:\eda\exports_shape\stationsp2" -p 5433 -u postgres -P postgres -g the_geom -r -k eda2.0 "select st_x(the_geom) as X, st_y(the_geom) as Y, st_id,st_codecsp, the_geom from bd_map.stationsp2;"
library(sp)
source("EDACCM/init.r")
library(gam)
library(RColorBrewer)
model_mod<-new("BaseEdamodel",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="model_mod",
		prkey="mod_id",
		zonegeo="France",
		namemd="md210",
		namempa="mpa219",
		annee=2005,
		mapfond="uga2010",
		mapstation="stationsp2",
		prkeystation="st_codecsp")
#model_mod<-loadrdata(model_mod)
#model_mod<-loadshp(model_mod)
# debug object<-model_mod ;object<-model_mod
#model_mod<-predict(model_mod) # not necessary to run is called by map and resid
#model_mod<-resid(model_mod) # runs also the previous method
x11(14,10)

model_mod<-map(	object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=0.8,
		title=iconv("Résidus", "utf-8"))
# ci dessous essai de l'option group = "cte"
model_mod<-map(	object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=0.8,
		title=iconv("Résidus moyens pour 2005", "utf-8"),
		group="cte")
model_mod<-map(	object=model_mod,
		type="predites",    #residus, predites
		couleurs=c("deepskyblue","red"),
		probs=NULL,
		cutn=c(0,0.1,0.5,1,5,max(model_mod@predmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=0.8,
		title=iconv("Prédictions du modèle", "utf-8"))
model_mod<-map(	object=model_mod,
		type="d",    #residus, predites
		couleurs=c("deepskyblue","red"),
		probs=NULL,
		cutn=c(0,0.1,0.5,1,5,max(model_mod@predmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=0.8,
		title=iconv("Densités observées>0", "utf-8"))
model_mod<-map(	object=model_mod,
		type="ot_effectif",    #residus, predites
		couleurs=c("deepskyblue","red"),
		probs=NULL,
		cutn=c(0,0.1,0.5,1,5,max(model_mod@predmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=0.8,
		title=iconv("Densités observées", "utf-8"))
str(model_mod)
# Pour renvoyer les prédicitons par année
model_mod<-new("BaseEdamodel",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="model_mod",
		prkey="mod_id",
		zonegeo="France",
		namemd="md210",
		namempa="mpa219",
		annee=numeric(),# pour renvoyer un vecteur de longueur zéro on ne peut pas passer NULL dans la classe
		mapfond="uga2010",
		mapstation="stationsp2",
		prkeystation="st_codecsp")
model_mod<-loadrdata(model_mod)
model_mod<-predict(model_mod)# prediction par annee
model_mod<-map(	object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=0.8,
		title=iconv("Résidus moyens pour une prédiction correspondant à l'année de pêche", "utf-8"),
		group="cte")
model_mod<-map(	object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=0.8,
		title=iconv("Résidus moyens prédiction année taille variable", "utf-8"),
		group="size")
model_mod<-map(object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=0.5,
		title=iconv("Résidus", "utf-8"),
		group="decale")

#Zoom bretagne
model_mod<-map(object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=NULL,
		title=iconv("decaleed residuals for Britany", "utf-8"),
		group="decale",
		xlim=c(3235250,3506081),
		ylim=c(2764950,2944650))

#Zoom Seine Normandie - Artois Picardie-Meuse
model_mod<-map(object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=NULL,
		title=iconv("decaleed residuals for Seine Normandie, Artois-Picardie, Meuse", "utf-8"),
		group="decale",
		xlim=c(3475507,4004837),
		ylim=c(2700100,3065903))

#Zoom Adour - Garonne
model_mod<-map(object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=NULL,
		title=iconv("decaleed residuals for Adour-Garonne", "utf-8"),
		group="decale",
		xlim=c(3368096,3827794),
		ylim=c(2145434,2636111))
#Zoom Adour
model_mod<-map(object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=NULL,
		title=iconv("decaleed residuals for Adour", "utf-8"),
		group="decale",
		xlim=c(3378096,3516794),
		ylim=c(2235434,2456111))

#Zoom Rhone-Méditerrannée
model_mod<-map(object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=NULL,
		title=iconv("decaleed residuals for Rhône-Méditerranée", "utf-8"),
		group="decale",
		xlim=c(3638077,4156343),
		ylim=c(2160593,2783512))

#Zoom Corse
model_mod<-map(object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=NULL,
		title=iconv("decaleed residuals for Corse", "utf-8"),
		group="decale",
		xlim=c(4197322,4288923),
		ylim=c(2026602,2219466))

#Zoom Loire
model_mod<-map(object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=NULL,
		title=iconv("decaleed residuals for Loire", "utf-8"),
		group="decale",
		xlim=c(3425949,3917699),
		ylim=c(2407468,2908860))

#Zoom Rhin-Meuse
model_mod<-map(object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=NULL,
		title=iconv("decaleed residuals for Rhin, Meuse", "utf-8"),
		group="decale",
		xlim=c(3965910,4156322),
		ylim=c(2717427,3028387))

#Zoom Artois-Picardie
model_mod<-map(object=model_mod,
		type="residus",    #residus, predites
		couleurs=c("deepskyblue","forestgreen","azure4","deeppink","red"),
		probs=NULL,
		cutn=c(min(model_mod@residmdmpa,na.rm=TRUE),-5,-0.5,0.5,5,max(model_mod@residmdmpa,na.rm=TRUE)),         # ignore les quantiles
		cex=NULL,
		title=iconv("decaleed residuals for Artois-Picardie", "utf-8"),
		group="decale",
		xlim=c(3710393,3912878),
		ylim=c(2973945,3140272))





#Validations
boxplot(model_mod@mpa$data[,variable_reponse]~model_mod@mpa$data[,"uga"],las=3)
model_mod@mpa$data[5329,variable_reponse]-model_mod@predmdmpa[5329]

x11(); par(mar=c(8.5,3,2,1));boxplot(model_mod@mpa$data[,variable_reponse]~model_mod@mpa$data[,"uga"],las=2,main=iconv("Densité en fonction de l'uga","UTF8"))
x11(); par(mar=c(8.5,3,2,1));boxplot(model_mod@predmdmpa~model_mod@mpa$data[,"uga"],las=2,main=iconv("Prédictions du modèle predmdmpa en fonction de l'uga","UTF8"))
x11(); par(mar=c(8.5,3,2,1));boxplot(model_mod@predmd~model_mod@mpa$data[,"uga"],las=2,main=iconv("Prédictions du modèle predmd en fonction de l'uga","UTF8"))
x11(); par(mar=c(8.5,3,2,1));boxplot(model_mod@predmpa~model_mod@mpa$data[,"uga"],las=2,main=iconv("Prédictions du modèle predmpa en fonction de l'uga","UTF8"))

x11();plot(model_mod@residmdmpa~model_mod@predmdmpa)
x11();plot(model_mod@residmdmpa)
x11();plot(model_mod@mpa$residuals,main=iconv("Résidus du modèle de présence-absence","UTF8"))
x11();plot(model_mod@md$residuals,main=iconv("Résidus du modèle de densité","UTF8"))

x11();boxplot(model_mod@residmdmpa)
x11();boxplot(model_mod@mpa$residuals)
x11();boxplot(model_mod@md$residuals)


#Distance de Cook
x11();plot(cooks.distance(model_mod@md),type="h",ylab="Distance de Cook")
x11();plot(cooks.distance(model_mod@mpa),type="h",ylab="Distance de Cook")

#Durbin-Watson pour tester l'autocorrélation des résidus.#dwtest library(lmtest) library(car)


durbin.watson(model_mod@mpa)

#Estimation de l'erreur de prédiction : la somme des carré des différences entre valeurs prédites et valeurs observées,
#renseigne sur la qualité d'un modèle et permet de les comparer entre eux.
#Résidus: différence entre valeur observée et valeur prédite

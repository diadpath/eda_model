# Analyse : Modèle de densité et de présence absence
# sur le jeu de données ers
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#******************************************************************************
source("EDACCM/init.r")
# A LANCER POUR LES MODELES
secteur<-select.list(c("France","Adour","Artois-Picardie","Bretagne","Corse","Garonne","Loire","Meuse","Rhin","Rhone-Mediterranee","Seine-Normandie"),multiple=FALSE)

load(file=paste(datawd,"/dataEDArht/rht_",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDArht/ers_",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDArht/ers_full_",secteur,".RData",sep=""))

Suivi2<-tapply(ers$N,ers$id_drain,sum)
Suivi2<-data.frame(id_drain=names(Suivi2),Suivi2=Suivi2)
ers<-merge(ers,Suivi2,all.x=T)
Ndata<-dim(ers)[1]
#ers$suiviok<-rep(0,Ndata)
#Permet de repérer les stations où il y a eu un changement dans la méthode de prospection (suiviok=0)
#ers$suiviok[ers$Suivi==ers$Suivi2]<-1
#ersini<-ers
#ers<-ersini
#Conserve que les stations suivies au moins trois fois et
#où il n'y a pas eu de changement dans la méthode de prospection
#ers<-ers[ers$suiviok==1&ers$Suivi2>=3,]

#.................................................................................................................................
#suppression des opérations avec des températures moyenne négatives
#ers<-ers[!ers$tjan_moy<0,]
#essai avec suppression des températures inférieures à 4
#ers<-ers[ers$tjan_moy>4,]

#Colonne permettant de connaître les id_drain intégrés dans ers pour le modèle
rht$ersdata[rht$id_drain%in%ers$id_drain]<-2
rht$ersdata[is.na(rht$ersdata)]<-1

#Lancement pour créer le jeu de calibration/validation analyse_10_modele_calibration

ers<-ers[!ers$st_id%in%c("05331142","04290066",'06380208','06840051'),]
ers<-ers[!ers$id_drain=="300036",]

##############################################################################################
# GAMAIC
#Modéle de densité (non nulles) gamma(link=log)
library(hier.part)
#detach("package:mgcv")
library(gam)  
source("EDAcommun/prg/outils/effet.R") 
source("EDAcommun/prg/outils/aide_modele.R") 

#4 effets  (avec script f_modele2)
source("EDAcommun/prg/outils/f_modele2.R") 


#Sélection des variables dans le modèle avec 11 groupes CLC

# FRANCE (tester avant la comparaison RHT-ERS)
if (secteur%in%"France"){
	#modèle présence-absence avec ef_wetted_area
	effet1=list(c("as.factor(annee)","as.factor(annee)+s(month,3)",
					"as.factor(annee)+as.factor(uga)","as.factor(annee)+s(month,3)+as.factor(uga)",
					"as.factor(annee)+as.factor(facade)","as.factor(annee)+s(month,3)+as.factor(facade)",
					"as.factor(annee)+s(ef_wetted_area,3)","as.factor(annee)+s(month,3)+s(ef_wetted_area,3)",
					"as.factor(annee)+as.factor(uga)+s(ef_wetted_area,3)","as.factor(annee)+s(month,3)+as.factor(uga)+s(ef_wetted_area,3)",
					"as.factor(annee)+as.factor(facade)+s(ef_wetted_area,3)","as.factor(annee)+s(month,3)+as.factor(facade)+s(ef_wetted_area,3)"),
			c("s(tjuil_moy,3)"),
			c("s(minqmx,3)","s(module,3)","s(distance_source,3)","s(up_catchment_area,3)"),
			c("s(p_urban,3)","s(p_up_urban,3)"),
			c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_unimpact,3)","s(p_agricultural,3)"),
			c("s(cs_nbdams,3)"),
			c("s(elev_mean,3)","s(slope,3)"),
			c("s(relative_distance,3)","s(tjan_moy,3)","s(distance_sea,3)"))
	#modèle densité
	effet=list(c("as.factor(annee)","as.factor(annee)+s(month,3)",
					"as.factor(annee)+as.factor(uga)","as.factor(annee)+s(month,3)+as.factor(uga)",
					"as.factor(annee)+as.factor(facade)","as.factor(annee)+s(month,3)+as.factor(facade)"),
			c("s(tjuil_moy,3)"),
			c("s(minqmx,3)","s(module,3)","s(distance_source,3)","s(up_catchment_area,3)"),
			c("s(p_urban,3)","s(p_up_urban,3)"),
			c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_unimpact,3)","s(p_agricultural,3)"),
			c("s(cs_nbdams,3)"),
			c("s(elev_mean,3)","s(slope,3)"),
			c("s(relative_distance,3)","s(tjan_moy,3)","s(distance_sea,3)"))
}

# FRANCE testé après la comparaison RHT-ERS (OK)
if (secteur%in%"France"){
	#modèle présence-absence avec ef_wetted_area
	effet1=list(c("as.factor(annee)","as.factor(annee)+s(month,3)",
					"as.factor(annee)+as.factor(uga)","as.factor(annee)+s(month,3)+as.factor(uga)",
					"as.factor(annee)+as.factor(facade)","as.factor(annee)+s(month,3)+as.factor(facade)",
					"as.factor(annee)+s(ef_wetted_area,3)","as.factor(annee)+s(month,3)+s(ef_wetted_area,3)",
					"as.factor(annee)+as.factor(uga)+s(ef_wetted_area,3)","as.factor(annee)+s(month,3)+as.factor(uga)+s(ef_wetted_area,3)",
					"as.factor(annee)+as.factor(facade)+s(ef_wetted_area,3)","as.factor(annee)+s(month,3)+as.factor(facade)+s(ef_wetted_area,3)"),
			c("s(tjuil_moy,3)"),
			c("s(p_urban,3)","s(p_up_urban,3)"),
			c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_unimpact,3)","s(p_agricultural,3)","s(elev_mean,3)"),
			c("s(cs_nbdams,3)"),
			c("s(tjan_moy,3)","s(distance_sea,3)"))
	#modèle densité
	effet=list(c("as.factor(annee)","as.factor(annee)+s(month,3)",
					"as.factor(annee)+as.factor(uga)","as.factor(annee)+s(month,3)+as.factor(uga)",
					"as.factor(annee)+as.factor(facade)","as.factor(annee)+s(month,3)+as.factor(facade)"),
			c("s(tjuil_moy,3)"),
			c("s(p_urban,3)","s(p_up_urban,3)"),
			c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_unimpact,3)","s(p_agricultural,3)","s(elev_mean,3)"),
			c("s(cs_nbdams,3)"),
			c("s(tjan_moy,3)","s(distance_sea,3)"))
}


#TODO effet pour différents UGA
#Bretagne  
if (secteur%in%"Bretagne"){
	effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),c("s(elev_mean,3)","s(slope,3)","s(tjuil_moy,3)","s(tjan_moy,3)",
					"s(slope,3)+s(tjuil_moy,3)","s(slope,3)+s(tjan_moy,3)","s(tjuil_moy,3)+s(tjan_moy,3)",
					"s(tjan_moy,3)+s(elev_mean,3)","s(tjuil_moy,3)+s(elev_mean,3)"),
			c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(up_catchment_area,3)",
					"s(minqmx,3)","s(module,3)",
					"s(distance_source,3)+s(distance_sea,3)","s(relative_distance,3)+s(distance_sea,3)",
					"s(distance_sea,3)+s(minqmx,3)",
					"s(distance_sea,3)+s(module,3)",
					"s(up_catchment_area,3)+s(distance_sea,3)",
					"s(cs_nbdams,3)",
					"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)","s(distance_sea,3)+s(cs_nbdams,3)",
					"s(cs_nbdams,3)+s(up_catchment_area,3)","s(cs_nbdams,3)+s(minqmx,3)","s(cs_nbdams,3)+s(module,3)"),
			c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)","s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
					"s(p_up_urban,3)+s(p_up_agricultural,3)","s(p_up_urban,3)+s(p_up_no_impact,3)",
					"s(p_urban,3)+s(p_agricultural,3)","s(p_urban,3)+s(p_unimpact,3)"))
}

if (secteur%in%"Rhone-Mediterranee"){
	effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),c("s(elev_mean,3)","s(slope,3)","s(tjuil_moy,3)","s(tjan_moy,3)",
					"s(slope,3)+s(tjuil_moy,3)","s(slope,3)+s(tjan_moy,3)"),
			c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(up_catchment_area,3)",
					"s(minqmx,3)","s(module,3)",
					"s(distance_source,3)+s(distance_sea,3)","s(relative_distance,3)+s(distance_sea,3)",
					"s(distance_source,3)+s(minqmx,3)","s(relative_distance,3)+s(minqmx,3)","s(distance_sea,3)+s(minqmx,3)",
					"s(distance_source,3)+s(module,3)","s(relative_distance,3)+s(module,3)","s(distance_sea,3)+s(module,3)",
					"s(up_catchment_area,3)+s(distance_sea,3)",
					"s(cs_nbdams,3)",
					"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)",
					"s(cs_nbdams,3)+s(up_catchment_area,3)","s(cs_nbdams,3)+s(minqmx,3)","s(cs_nbdams,3)+s(module,3)"),
			c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)","s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
					"s(p_up_urban,3)+s(p_up_agricultural,3)","s(p_up_urban,3)+s(p_up_no_impact,3)",
					"s(p_urban,3)+s(p_agricultural,3)","s(p_urban,3)+s(p_unimpact,3)"))
}

if (secteur%in%"Garonne"){
#effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),c("s(elev_mean,3)","s(slope,3)","s(tjuil_moy,3)","s(tjan_moy,3)",
#				"s(slope,3)+s(tjuil_moy,3)","s(slope,3)+s(tjan_moy,3)"),
#		c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(up_catchment_area,3)",
#				"s(minqmx,3)","s(module,3)",
#				"s(distance_source,3)+s(distance_sea,3)","s(relative_distance,3)+s(distance_sea,3)",
#				"s(distance_source,3)+s(minqmx,3)","s(relative_distance,3)+s(minqmx,3)","s(distance_sea,3)+s(minqmx,3)",
#				"s(distance_source,3)+s(module,3)","s(relative_distance,3)+s(module,3)","s(distance_sea,3)+s(module,3)",
#				"s(up_catchment_area,3)+s(distance_sea,3)",
#				"s(cs_nbdams,3)",
#				"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)","s(distance_sea,3)+s(cs_nbdams,3)",
#				"s(cs_nbdams,3)+s(up_catchment_area,3)","s(cs_nbdams,3)+s(minqmx,3)","s(cs_nbdams,3)+s(module,3)"),
#		c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)","s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
#				"s(p_up_urban,3)+s(p_up_agricultural,3)","s(p_up_urban,3)+s(p_up_no_impact,3)",
#				"s(p_urban,3)+s(p_agricultural,3)","s(p_urban,3)+s(p_unimpact,3)"))

	#Problème tjuil_moy et p_up_no_impact sont corrélés (-0.66)
	#tjuil et p_agricultural 0.63, tjuil et p_unimpact
effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),
		c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(up_catchment_area,3)",
				"s(minqmx,3)","s(module,3)",
				"s(distance_source,3)+s(distance_sea,3)","s(relative_distance,3)+s(distance_sea,3)",
				"s(distance_source,3)+s(minqmx,3)","s(relative_distance,3)+s(minqmx,3)","s(distance_sea,3)+s(minqmx,3)",
				"s(distance_source,3)+s(module,3)","s(relative_distance,3)+s(module,3)","s(distance_sea,3)+s(module,3)",
				"s(up_catchment_area,3)+s(distance_sea,3)",
				"s(cs_nbdams,3)",
				"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)","s(distance_sea,3)+s(cs_nbdams,3)",
				"s(cs_nbdams,3)+s(up_catchment_area,3)","s(cs_nbdams,3)+s(minqmx,3)","s(cs_nbdams,3)+s(module,3)"),
		c("s(elev_mean,3)","s(slope,3)","s(tjuil_moy,3)","s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)","s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
				"s(elev_mean,3)+s(p_agricultural,3)","s(elev_mean,3)+s(p_urban,3)","s(elev_mean,3)+s(p_unimpact,3)",
				"s(elev_mean,3)+s(p_up_agricultural,3)","s(elev_mean,3)+s(p_up_urban,3)","s(elev_mean,3)+s(p_up_no_impact,3)",
				"s(slope,3)+s(p_agricultural,3)","s(slope,3)+s(p_urban,3)","s(slope,3)+s(p_unimpact,3)",
				"s(slope,3)+s(p_up_agricultural,3)","s(slope,3)+s(p_up_urban,3)","s(slope,3)+s(p_up_no_impact,3)",
				"s(slope,3)+s(tjuil_moy,3)","s(slope,3)+s(tjan_moy,3)",
				"s(tjuil_moy,3)+s(p_urban,3)",
				"s(tjuil_moy,3)+s(p_up_urban,3)",
				"s(p_up_urban,3)+s(p_up_agricultural,3)","s(p_up_urban,3)+s(p_up_no_impact,3)",
				"s(p_urban,3)+s(p_agricultural,3)","s(p_urban,3)+s(p_unimpact,3)"))
}

if (secteur%in%"Loire"){
	effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),c("s(elev_mean,3)","s(slope,3)","s(tjuil_moy,3)","s(tjan_moy,3)",
					"s(slope,3)+s(tjuil_moy,3)","s(slope,3)+s(tjan_moy,3)","s(tjuil_moy,3)+s(tjan_moy,3)",
					"s(tjuil_moy,3)+s(elev_mean,3)"),
			c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(up_catchment_area,3)",
					"s(minqmx,3)","s(module,3)",
					"s(distance_source,3)+s(distance_sea,3)","s(relative_distance,3)+s(distance_sea,3)",
					"s(relative_distance,3)+s(minqmx,3)","s(distance_sea,3)+s(minqmx,3)",
					"s(relative_distance,3)+s(module,3)","s(distance_sea,3)+s(module,3)",
					"s(up_catchment_area,3)+s(distance_sea,3)","s(relative_distance,3)+s(up_catchment_area,3)",
					"s(cs_nbdams,3)",
					"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)","s(distance_sea,3)+s(cs_nbdams,3)",
					"s(cs_nbdams,3)+s(up_catchment_area,3)","s(cs_nbdams,3)+s(minqmx,3)","s(cs_nbdams,3)+s(module,3)"),
			c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)","s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
					"s(p_up_urban,3)+s(p_up_agricultural,3)","s(p_up_urban,3)+s(p_up_no_impact,3)",
					"s(p_urban,3)+s(p_agricultural,3)","s(p_urban,3)+s(p_unimpact,3)"))
}

if (secteur%in%"Seine-Normandie"){
	effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),c("s(elev_mean,3)","s(slope,3)","s(tjuil_moy,3)","s(tjan_moy,3)",
					"s(slope,3)+s(tjuil_moy,3)","s(slope,3)+s(tjan_moy,3)","s(tjuil_moy,3)+s(tjan_moy,3)",
					"s(tjuil_moy,3)+s(elev_mean,3)"),
			c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(up_catchment_area,3)",
					"s(minqmx,3)","s(module,3)",
					"s(distance_source,3)+s(relative_distance,3)","s(distance_source,3)+s(distance_sea,3)","s(relative_distance,3)+s(distance_sea,3)",
					"s(relative_distance,3)+s(minqmx,3)","s(distance_sea,3)+s(minqmx,3)",
					"s(relative_distance,3)+s(module,3)","s(distance_sea,3)+s(module,3)",
					"s(up_catchment_area,3)+s(distance_sea,3)","s(relative_distance,3)+s(up_catchment_area,3)",
					"s(cs_nbdams,3)",
					"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)",
					"s(cs_nbdams,3)+s(up_catchment_area,3)","s(cs_nbdams,3)+s(minqmx,3)","s(cs_nbdams,3)+s(module,3)"),
			c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)","s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
					"s(p_up_urban,3)+s(p_up_agricultural,3)","s(p_up_urban,3)+s(p_up_no_impact,3)",
					"s(p_urban,3)+s(p_agricultural,3)","s(p_urban,3)+s(p_unimpact,3)"))
}

if (secteur%in%"Adour"){
	effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),c("s(elev_mean,3)","s(slope,3)","s(tjuil_moy,3)","s(tjan_moy,3)",
					"s(slope,3)+s(tjan_moy,3)","s(tjuil_moy,3)+s(tjan_moy,3)",
					"s(elev_mean,3)+s(tjan_moy,3)","s(elev_mean,3)+s(tjuil_moy,3)"),
			c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(up_catchment_area,3)",
					"s(minqmx,3)","s(module,3)",
					"s(distance_source,3)+s(relative_distance,3)","s(distance_source,3)+s(distance_sea,3)","s(relative_distance,3)+s(distance_sea,3)",
					"s(relative_distance,3)+s(minqmx,3)","s(distance_sea,3)+s(minqmx,3)",
					"s(relative_distance,3)+s(module,3)","s(distance_sea,3)+s(module,3)",
					"s(up_catchment_area,3)+s(distance_sea,3)","s(relative_distance,3)+s(up_catchment_area,3)",
					"s(cs_nbdams,3)",
					"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)","s(distance_sea,3)+s(cs_nbdams,3)",
					"s(cs_nbdams,3)+s(up_catchment_area,3)","s(cs_nbdams,3)+s(minqmx,3)","s(cs_nbdams,3)+s(module,3)"),
			c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)","s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
					"s(p_up_urban,3)+s(p_up_agricultural,3)","s(p_up_urban,3)+s(p_up_no_impact,3)",
					"s(p_urban,3)+s(p_agricultural,3)","s(p_urban,3)+s(p_unimpact,3)"))
}

#Modèle de densité non nulles (lien logarithme, distribution gamma)
modele<-f_modele2(effet,y="d")
length(modele)
select<-ers$d>0  #sélection des effectifs non nuls
result=gamaic(modele,poids=NULL,data=ers[select,],family=Gamma(link=log))
print.aic.glm(resultat=result,nb_model=5,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)
print(summary(as.factor(ers$uga)))
save(result,file=paste(datawd,"/dataEDArht/predictions/",secteur,"_md_allmodel12.RData",sep=""))
#save(result,file=paste(datawd,"/dataEDArht/predictions/",secteur,"_md_allmodel12_prospection.RData",sep=""))


mod<-gam(d~NULL,data=ers[ers$d>0,],family=Gamma(link=log))


#Modèle de présence/absence (lien logit, distribution binomiale) 
modele1<-f_modele2(effet1,y="d!=0")
length(modele1)
result1=gamaic(modele1,poids=NULL,data=ers,family=binomial())
print.aic.glm(resultat=result1,nb_model=5,delta.aic=20000,kappa=FALSE,nb_digit_aic=1)
print(summary(as.factor(ers$uga)))
save(result1,file=paste(datawd,"/dataEDArht/predictions/",secteur,"_mpa_allmodel12.RData",sep=""))
#save(result1,file=paste(datawd,"/dataEDArht/predictions/",secteur,"_mpa_allmodel12_prospection.RData",sep=""))

#mpa<-gam(d!=0~as.factor(annee)+as.factor(uga) + s(distance_source,3) + s(elev_mean,3) + s(relative_distance,3),data=ers,family=binomial())

save(result1,file=paste(datawd,"/dataEDArht/predictions/",secteur,"_mpa_allmodeljanv.RData",sep=""))
save(result,file=paste(datawd,"/dataEDArht/predictions/",secteur,"_md_allmodeljanv.RData",sep=""))
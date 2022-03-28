# Analyse : Modèle de densité et de présence absence
# sur le jeu de données ers
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#******************************************************************************
# A LANCER POUR LES MODELES

Suivi2<-tapply(ers$N,ers$gid,sum)
Suivi2<-data.frame(gid=names(Suivi2),Suivi2=Suivi2)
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
ers<-ers[!ers$temp_mean<0,]
#essai avec suppression des températures inférieures à 4
#ers<-ers[ers$temp_mean>4,]

#.................................................................................................................................
#suppression des lignes avec NA (à voir pourquoi il y a encore NA) wso1_id=388638 (mer)
ers<-ers[!is.na(ers$p_up_pasture_23),]
if (secteur=="France"){
#.................................................................................................................................
#Sélection des données pour le modèle avec suppression de certaines opérations aupréalable
#Suppression de cette opération et station de pêche st_id=="01620070" pour Artois Picardie avec densité aberrante
	ers<-ers[!ers$st_id=="01620070",]
#Problème avec un point où elev_mean>1500 m
	ers[ers$totalnumber>0&ers$elev_mean>1500,c("st_id","gid","wso1_id","up_area","elev_mean","temp_mean","uga","totalnumber")]
#Suppression de st_id =06660102 car totalnumber=616 hors pour st_id avec elev_mean>1000 mean(totalnumber)=20
	ers<-ers[!ers$st_id=="06660102",]
	
#Suppression de opérations avec des fortes densité 
#Pour la Loire pas possible de faire tourner le modèle avec cette densité (wso1_id=35552, 1 seule annee 1991, d 86.7, effectif 127, cs_nbdams 3)
	ers<-ers[!ers$st_id=="04440001",]
#Autre densité élevée supprimée : Adour (wso1_id=421874) et Corse (wso1_id=246574 et 260944)
	ers<-ers[!ers$st_id%in%c("0540M010","062B0080","062A0088"),]
#Avec des densités élevées (Loire, Garonne)
	ers<-ers[!(ers$st_id=="04790018"&ers$annee=="1995"),]
	ers<-ers[!(ers$st_id=="05331142"&ers$annee=="1995"),]
	ers<-ers[!ers$st_id=="01620072",]  #pour même month même année densités très différentes !!
#Rhone
	#Point d=48.52941  2005 st_id 06110145
	ers<-ers[!ers$st_id%in%c("06340098","06130031","06110145"),]
#Corse à voir !!
	
#Brittany - period : june to november
	ers<-ers[!(ers$month%in%c(4,5)&ers$uga=="Brittany"),]
	
}

#Colonne permettant de connaître les wso1_id et wso_id intégrés dans ers pour le modèle
ccm$ersdata[ccm$wso1_id%in%ers$wso1_id]<-2
ccm$ersdata[is.na(ccm$ersdata)]<-1

#Lancement pour créer le jeu de calibration/validation analyse_10_modele_calibration

#save(ccm,file=paste(datawd,"/dataEDAccm/ccm.RData",sep=""))
#******************************************************************************************************************************
#Voir analyse_10_modele_calibration
if (secteur=="France"){
	ersini<-ers
	ers<-ersini
	save(ers,file=paste(datawd,"/dataEDAccm/ersFrance.RData",sep=""))
	load(file=paste(datawd,"/dataEDAccm/ersFrance.RData",sep=""))
	ersB<-ersini[ersini$uga=="Brittany",]
	save(ersB,file=paste(datawd,"/dataEDAccm/ersBrittany.RData",sep=""))
	ersR<-ersini[ersini$uga=="Rhone",]
	save(ersR,file=paste(datawd,"/dataEDAccm/ersRhone.RData",sep=""))
	ers<-ers[ers$uga=="Brittany"&ers$Val==1,]  #Pour la calibration du modèle (2/3 des données, Val=1)
	ers<-ers[ers$uga=="Rhone"&ers$Val==1,]  #Pour la calibration du modèle (2/3 des données, Val=1)
	ers<-ers[ers$uga=="Rhone",]
	ers<-ers[ers$Val==1,]
	save(ers,file=paste(datawd,"/dataEDAccm/ersRhoneVal1.RData",sep=""))
	ersR<-load(file=paste(datawd,"/dataEDAccm/ersRhoneVal1.RData",sep=""))
	load(file=paste(datawd,"/dataEDAccm/ersRhone.RData",sep=""))
}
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

#S=3 # !!!!! on prend celui là
effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),c("s(elev_mean,3)","s(alt_gradie,3)","s(slope_mean,3)","s(temp_mean,3)","s(rain_mean,3)"),
		c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(distance_source,3)+s(distance_sea,3)","s(cnbdams_dsea,3)",
				"s(cs_nbdams,3)",
				"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_sea,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)"),
		c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)",
				"s(p_up_agricultural,3)+s(p_up_no_impact,3)","s(p_up_urban,3)+s(p_up_agricultural,3)","s(p_up_urban,3)+s(p_up_no_impact,3)",
				"s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
				"s(p_urban,3)+s(p_unimpact,3)","s(p_urban,3)+s(p_agricultural,3)","s(p_agricultural,3)+s(p_unimpact,3)"))

#Sélection des variables dans le modèle avec 11 groupes CLC
#Beaucoup de variables à tester, faut être patient...
effet=list(c("s(annee)"),c("s(elev_mean)","s(alt_gradie)","s(slope_mean)","s(temp_mean)","s(rain_mean)","s(month)"),
		c("s(relative_distance)","s(distance_sea)","s(distance_source)","s(distance_source)+s(distance_sea)"),
		c("s(nbdams)","s(cs_nbdams)"),
		c("s(p_hetagr_24)","s(p_pasture_23)","s(p_arable_21)","s(p_forest_31)","s(p_art_11_13)","s(p_art_14)","s(p_up_permcrop_22)",
				"s(p_up_hetagr_24)","s(p_up_pasture_23)","s(p_up_arable_21)","s(p_up_forest_31)","s(p_up_art_11_13)","s(p_up_art_14)",
				"s(p_natural_32_33)","s(p_wetlands_4)","s(p_inwat_51)","s(p_up_natural_32_33)","s(p_up_wetlands_4)","s(p_up_inwat_51)"))

#Sélection des variables dans le modèle avec 4 groupes CLC
effet=list(c("s(annee)"),c("s(elev_mean)","s(alt_gradie)","s(slope_mean)","s(temp_mean)","s(rain_mean)","s(month)"),
		c("s(relative_distance)","s(distance_sea)","s(distance_source)","s(distance_source)+s(distance_sea)"),
		c("s(nbdams)","s(cs_nbdams)"),
		c("s(temp_mean)","s(distance_source)","s(cs_nbdams)","s(cs_height)",
				"s(p_agricultural)","s(p_no_impact)","s(p_wet)","s(p_up_urban)","s(p_up_agricultural)","s(p_up_no_impact)"))

effet=list(c("s(annee)"),c("s(elev_mean)","s(alt_gradie)","s(slope_mean)","s(temp_mean)","s(rain_mean)","s(month)"),
		c("s(relative_distance)","s(distance_sea)","s(distance_source)","s(distance_source)+s(distance_sea)"),
		c("s(nbdams)","s(cs_nbdams)"),
		c("s(p_hetagr_24)","s(p_pasture_23)","s(p_arable_21)","s(p_forest_31)","s(p_art_11_13)",
				"s(p_natural_32_33)","s(p_wetlands_4)","s(p_inwat_51)"))


#Liste des variables à prendre en compte et groupe de variables à sélectionner avec 3 groupes pour la CLC
#avec combinaison p_up et p
effet=list(c("s(annee)"),c("s(elev_mean)","s(alt_gradie)","s(slope_mean)","s(temp_mean)","s(rain_mean)","s(month)"),
		c("s(relative_distance)","s(distance_sea)","s(distance_source)","s(distance_source)+s(distance_sea)"),
		c("s(nbdams)","s(cs_nbdams)"),
		c("s(p_up_agricultural)","s(p_agricultural)"),
		c("s(p_urban)","s(p_up_urban)"),
		c("s(p_up_no_impact)","s(p_unimpact)"))

#Liste des variables à prendre en compte et groupe de variables à sélectionner avec 3 groupes pour la CLC
#sans combinaison p_up et p
#S=4
effet=list(c("s(annee)","s(annee)+s(month)","s(annee)+s(week)"),c("s(elev_mean)","s(alt_gradie)","s(slope_mean)","s(temp_mean)","s(rain_mean)","s(month)"),
		c("s(relative_distance)","s(distance_sea)","s(distance_source)","s(distance_source)+s(distance_sea)","s(cnbdams_dsea)"),
		c("s(nbdams)","s(cs_nbdams)","s(cl_cs_nbdams)","s(cl_cs_nbdams2)"),
		c("s(p_up_agricultural)","s(p_up_no_impact)","s(p_up_urban)",
				"s(p_up_agricultural)+s(p_up_no_impact)","s(p_up_urban)+s(p_up_agricultural)","s(p_up_urban)+s(p_up_no_impact)",
				"s(p_urban)","s(p_unimpact)","s(p_agricultural)",
				"s(p_urban)+s(p_unimpact)","s(p_urban)+s(p_agricultural)","s(p_agricultural)+s(p_unimpact)"))
#S=3 # !!!!! on prend celui là
effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),c("s(elev_mean,3)","s(alt_gradie,3)","s(slope_mean,3)","s(temp_mean,3)","s(rain_mean,3)"),
		c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(distance_source,3)+s(distance_sea,3)","s(cnbdams_dsea,3)",
				"s(nbdams,3)","s(cs_nbdams,3)","s(cl_cs_nbdams,3)","s(cl_cs_nbdams2,3)",
				"s(relative_distance,3)+s(nbdams,3)","s(distance_sea,3)+s(nbdams,3)","s(distance_source,3)+s(nbdams,3)",
				"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_sea,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)",
				"s(relative_distance,3)+s(cl_cs_nbdams,3)","s(distance_sea,3)+s(cl_cs_nbdams,3)","s(distance_source,3)+s(cl_cs_nbdams,3)",
				"s(relative_distance,3)+s(cl_cs_nbdams2,3)","s(distance_sea,3)+s(cl_cs_nbdams2,3)","s(distance_source,3)+s(cl_cs_nbdams2,3)"),
		c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)",
				"s(p_up_agricultural,3)+s(p_up_no_impact,3)","s(p_up_urban,3)+s(p_up_agricultural,3)","s(p_up_urban,3)+s(p_up_no_impact,3)",
				"s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
				"s(p_urban,3)+s(p_unimpact,3)","s(p_urban,3)+s(p_agricultural,3)","s(p_agricultural,3)+s(p_unimpact,3)"))
#S=2
effet=list(c("s(annee,2)","s(annee,2)+s(month,2)","s(annee,2)+s(week,2)"),c("s(elev_mean,2)","s(alt_gradie,2)","s(slope_mean,2)","s(temp_mean,2)","s(rain_mean,2)","s(month,2)"),
		c("s(relative_distance,2)","s(distance_sea,2)","s(distance_source,2)","s(distance_source,2)+s(distance_sea,2)","s(cnbdams_dsea,3)"),
		c("s(nbdams,2)","s(cs_nbdams,2)","s(cl_cs_nbdams,2)","s(cl_cs_nbdams2,2)"),
		c("s(p_up_agricultural,2)","s(p_up_no_impact,2)","s(p_up_urban,2)",
				"s(p_up_agricultural,2)+s(p_up_no_impact,2)","s(p_up_urban,2)+s(p_up_agricultural,2)","s(p_up_urban,2)+s(p_up_no_impact,2)",
				"s(p_urban,2)","s(p_unimpact,2)","s(p_agricultural,2)",
				"s(p_urban,2)+s(p_unimpact,2)","s(p_urban,2)+s(p_agricultural,2)","s(p_agricultural,2)+s(p_unimpact,2)"))


#Par UGA  --- problème trop peu de données dans certains UGA ne fonctionne pas !!
#Première méthode
#S=4
effet=list(c("s(annee)","s(annee)+s(month)","s(annee)+s(week)"),c("s(elev_mean)","s(alt_gradie)","s(slope_mean)","s(temp_mean)","s(rain_mean)"),
		c("s(relative_distance)","s(distance_sea)","s(distance_source)","s(distance_source)+s(distance_sea)"),
		c("s(nbdams)","s(cs_nbdams)"),
		c("s(p_up_agricultural)","s(p_up_no_impact)","s(p_up_urban)",
				"s(p_up_agricultural)+s(p_up_no_impact)","s(p_up_urban)+s(p_up_agricultural)","s(p_up_urban)+s(p_up_no_impact)",
				"s(p_urban)","s(p_unimpact)","s(p_agricultural)",
				"s(p_urban)+s(p_unimpact)","s(p_urban)+s(p_agricultural)","s(p_agricultural)+s(p_unimpact)"),
		c("s(UGA1)+s(UGA3)+s(UGA4)+s(UGA5)+s(UGA6)+s(UGA9)+s(UGA10)+s(UGA12)"))
#S=3
effet=list(c("s(annee,3)","s(annee,3)+s(month,3)","s(annee,3)+s(week,3)"),c("s(elev_mean,3)","s(alt_gradie,3)","s(slope_mean,3)","s(temp_mean,3)","s(rain_mean,3)"),
		c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(distance_source,3)+s(distance_sea,3)",
				"s(nbdams,3)","s(cs_nbdams,3)","s(relative_distance,3)+s(nbdams,3)","s(distance_sea,3)+s(nbdams,3)","s(distance_source,3)+s(nbdams,3)",
				"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_sea,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)"),
		c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)",
				"s(p_up_agricultural,3)+s(p_up_no_impact,3)","s(p_up_urban,3)+s(p_up_agricultural,3)","s(p_up_urban,3)+s(p_up_no_impact,3)",
				"s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
				"s(p_urban,3)+s(p_unimpact,3)","s(p_urban,3)+s(p_agricultural,3)","s(p_agricultural,3)+s(p_unimpact,3)"),
		c("s(UGA1,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)"))
#S=2
effet=list(c("s(annee,2)","s(annee,3)+s(month,3)","s(annee,3)+s(week,3)"),c("s(elev_mean,2)","s(alt_gradie,2)","s(slope_mean,2)","s(temp_mean,2)","s(rain_mean,2)"),
		c("s(relative_distance,2)","s(distance_sea,2)","s(distance_source,2)","s(distance_source,2)+s(distance_sea,2)"),
		c("s(nbdams,2)","s(cs_nbdams,2)"),
		c("s(p_up_agricultural,2)","s(p_up_no_impact,2)","s(p_up_urban,2)",
				"s(p_up_agricultural,2)+s(p_up_no_impact,2)","s(p_up_urban,2)+s(p_up_agricultural,2)","s(p_up_urban,2)+s(p_up_no_impact,2)",
				"s(p_urban,2)","s(p_unimpact,2)","s(p_agricultural,2)",
				"s(p_urban,2)+s(p_unimpact,2)","s(p_urban,2)+s(p_agricultural,2)","s(p_agricultural,2)+s(p_unimpact,2)"),
		c("s(UGA1,2)+s(UGA2,2)+s(UGA3,2)+s(UGA4,2)+s(UGA5,2)+s(UGA6,3)+s(UGA9,2)+s(UGA10,2)"))

#Deuxième méthode - library mgcv
#S=3
effet=list(c("s(annee,bs="cr")"),c("s(elev_mean,bs="cr")","s(alt_gradie,bs="cr")","s(slope_mean,bs="cr")","s(temp_mean,bs="cr")","s(rain_mean,bs="cr")","s(month,bs="cr")"),
		c("s(relative_distance,bs="cr")","s(distance_sea,bs="cr")","s(distance_source,bs="cr")","s(distance_source,bs="cr")+s(distance_sea,bs="cr")"),
		c("s(nbdams,bs="cr")","s(cs_nbdams,bs="cr")"),
		c("s(p_up_agricultural,bs="cr")","s(p_up_no_impact,bs="cr")","s(p_up_urban,bs="cr")",
				"s(p_up_agricultural,bs="cr")+s(p_up_no_impact,bs="cr")","s(p_up_urban,bs="cr")+s(p_up_agricultural,bs="cr")","s(p_up_urban,bs="cr")+s(p_up_no_impact,bs="cr")",
				"s(p_urban,bs="cr")","s(p_unimpact,bs="cr")","s(p_agricultural,bs="cr")",
				"s(p_urban,bs="cr")+s(p_unimpact,bs="cr")","s(p_urban,bs="cr")+s(p_agricultural,bs="cr")","s(p_agricultural,bs="cr")+s(p_unimpact,bs="cr")"))


summary(ers[,c("annee","elev_mean","alt_gradie","slope_mean","temp_mean","rain_mean",
						"relative_distance","distance_sea","distance_source",
						"nbdams","cs_nbdams",
						"p_up_agricultural","p_up_no_impact","p_up_urban",
						"p_urban","p_unimpact","p_agricultural")])

#Impossible de faire tourner le modèle avec "s(p_art_14)", (étrange) 

summary(ers[,c("annee","month","week","elev_mean","alt_gradie","slope_mean","rain_mean","month",
						"relative_distance","work","distance_sea",
						"temp_mean","distance_source","cs_nbdams","cs_height",
						"p_pasture_23","p_arable_21","p_forest_31","p_art_11_13","p_art_14",
						"p_natural_32_33","p_wetlands_4","p_inwat_51")])

summary(ers[,c("annee","elev_mean","alt_gradie","slope_mean","rain_mean","month",
						"relative_distance","work","distance_sea",
						"temp_mean","distance_source","cs_nbdams","cs_height",
						"p_hetagr_24","p_pasture_23","p_arable_21","p_forest_31","p_art_11_13","p_art_14","p_up_permcrop_22",
						"p_natural_32_33","p_wetlands_4","p_inwat_51")])


#densité d=totalnumber/ef_wetted_area*100 quand ef_wetted_area !=0
summary(ers[,c("d","elev_mean","alt_gradie","slope_mean","rain_mean","relative_distance","work","distance_sea",
						"temp_mean","distance_source","p_up_art_11_13","p_up_pasture_23","p_up_arable_21","p_up_forest_31","cs_nbdams")])
summary(ers[,c("d","annee","elev_mean","alt_gradie","slope_mean","temp_mean","rain_mean",
						"relative_distance","distance_sea","distance_source","nbdams","cs_nbdams",
						"p_up_agricultural","p_up_no_impact","p_up_urban",
						"p_urban","p_unimpact","p_agricultural")])


#Données négatives dans temp_mean --> pb dans les modèles
ers<-ersini
ers<-split(ers,ers$uga)
ers<-ers[[6]]   #par UGA

ers<-ersini
ers<-split(ers,ers$fUGA)
ers<-ers[[7]]   #pour RhinMeuse

#Pb pour la Loire avec le modèle d~s(p_agricultural)  --> test sur modele<-modele[c(1:1619,1621:2340)]
#Singularité du à une densité élevée max(ers$d)
ers<-ersini
ers<-split(ers,ers$uga)
ers<-ers[[6]]   #par UGA
ers<-ers[ers$d!=max(ers$d),]  #suppression de la densité la plus élevée -->2340 modèles réalisés !!

#Modèle de densité non nulles (lien logarithme, distribution gamma)
modele<-f_modele2(effet,y="d")
select<-ers$d>0  #sélection des effectifs non nuls
result=gamaic(modele,poids=NULL,data=ers[select,],family=Gamma(link=log))
print.aic.glm(resultat=result,nb_model=15,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)
#result[is.na(result$lik),] permet repérer les modèles avec NA
print(summary(as.factor(ers$uga)))
save(result,file=paste(datawd,"/dataEDAccm/predictions/Brittany_md_allmodel.RData",sep=""))
save(result,file=paste(datawd,"/dataEDAccm/predictions/Rhone_md_allmodel.RData",sep=""))

mod<-gam(d~NULL,data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod<-gam(d~ s(annee, 3) + s(month, 2) + s(slope_mean, 3) + s(p_up_urban, 3) + s(p_up_agricultural, 3) ,data=ers[ers$d>0,],family=Gamma(link=log))

#Meilleur modèle densité France (s=4) md210, md198

#result08022011
#result11022011  avec p de la CLC (11 classes)
#result14022011
save(result,file=paste(datawd,"/dataEDAccm/result14022011.RData",sep=""))
result<-load(file=paste(datawd,"/dataEDAccm/result11022011.RData",sep=""))


#Modèle de présence/absence (lien logit, distribution binomiale) 
modele1<-f_modele2(effet,y="totalnumber!=0")
result1=gamaic(modele1,poids=NULL,data=ers,family=binomial())
print.aic.glm(resultat=result1,nb_model=15,delta.aic=20000,kappa=TRUE,
		nb_digit_aic=1)
print(summary(as.factor(ers$uga)))
save(result1,file=paste(datawd,"/dataEDAccm/predictions/Brittany_mpa_allmodel.RData",sep=""))
save(result1,file=paste(datawd,"/dataEDAccm/predictions/Rhone_mpa_allmodel.RData",sep=""))

mpa<-gam(totalnumber!=0~NULL,data=ers,family=binomial())
mod<-gam(totalnumber~NULL,data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Modèle de densité et de présence/absence par UGA à partir des années sélectionnée
#Selection of relevant years
ugaList<-levels(as.factor(ers$fUGA)) #Rhin et Meuse sont regroupés
relevantYears<-c(1994,2005,1984,2004,1994,1994,1999,1994,1988)

for(i in 1:length(ugaList)){
	print(c(dim(ers[ers$fUGA==ugaList[i]&ers$annee>=relevantYears[i],]),ugaList[i]),sep="")
}
#Présence-absence (lien logit, distribution binomiale) 
for(i in c(1:6,8,9)){
	modele1<-f_modele2(effet,y="totalnumber!=0")
	result=gamaic(modele1,poids=NULL,data=ers[ers$fUGA==ugaList[i]&ers$annee>=relevantYears[i],],family=binomial())
	save(result,file=str_c(datawd,"/dataEDAccm/predictions/",ugaList[i],"PrsAbs.Rdata"))
	print.aic.glm(resultat=result,nb_model=15,delta.aic=20000,kappa=TRUE,
			nb_digit_aic=1)
	print(ugaList[i])
}
#Suppression d
#Densité (lien logarithme, distribution gamma)
for(i in c(1:3,5,6,8,9)){
	modele<-f_modele2(effet,y="d")
	select<-ers$totalnumber>0  #sélection des effectifs non nuls
	result=gamaic(modele,poids=NULL,data=ers[ers$totalnumber>0&ers$fUGA==ugaList[i]&ers$annee>=relevantYears[i],],family=Gamma(link=log))
	save(result,file=str_c(datawd,"/dataEDAccm/predictions/",ugaList[i],"Densite.Rdata"))
	print.aic.glm(resultat=result,nb_model=15,delta.aic=20000,kappa=FALSE,
			nb_digit_aic=1)
	print(ugaList[i])
	print(summary(as.factor(ers$uga[select&ers$fUGA==ugaList[i]&ers$annee>=relevantYears[i]])))
}
#le programme s'est arrêté : problème pour la Bretagne pb je peux lancer le dernier modele et avant dernier model je comprend pas
#le modele  2339  est fini		|	ddl :  27.99983 	|	AIC :  3352 	|	temps mis :  0.5  s
#le modele  2340  est fini		|	ddl :  0 	|	AIC :  3928 	|	temps mis :  0.01500010  s
#Messages d'avis :
#1: In gam.fit(x = X, y = Y, smooth.frame = mf, weights = weights, start = start,  :
#  iterations terminated prematurely because of singularities
#2: In gam.fit(x = X, y = Y, smooth.frame = mf, weights = weights, start = start,  :
#  iterations terminated prematurely because of singularities

#Ideme ArtoisPicardie pour la densité arrête modele 777


mpa1<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mod<-gam(totalnumber~s(annee)+s(distance_sea)+s(elev_mean),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

gam(totalnumber~s(annee)+s(distance_sea)+s(temp_mean)+s(elev_mean)+s(p_up_arable_21)+s(p_up_pasture_23)+s(p_up_forest_31)+s(p_up_art_11_13)+s(cs_height),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod1_densite<-gam(totalnumber~s(annee)+s(distance_sea)+s(temp_mean)+s(elev_mean)+s(p_up_arable_21)+s(p_up_pasture_23)+s(p_up_forest_31)+s(p_up_art_11_13)+s(cs_height),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod1_densite<-glm(totalnumber~annee+distance_sea+temp_mean+elev_mean+p_up_arable_21+p_up_pasture_23+p_up_forest_31+p_up_art_11_13+cs_height,data=ers[ers$totalnumber>0,],family=gaussian(link = "identity"))
mod1_densite<-glm(log(totalnumber)~annee+distance_sea+temp_mean+elev_mean+p_up_arable_21+p_up_pasture_23+p_up_forest_31+p_up_art_11_13+cs_height,data=ers[ers$totalnumber>0,],family=gaussian())


mod1_densite<-gam(totalnumber~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_up_art_11_13,2)+s(cs_height,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod1_densite<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_up_art_11_13,2)+s(cs_height,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod1_densite<-gam(pa~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_up_art_11_13,2)+s(cs_height,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))




####Modéles sélectionnés densité non nulle (d=totalnumber/ef_wetted_area*100)
md1<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_up_art_11_13,2)+s(cs_height,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md2<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_up_art_11_13,2)+s(cs_nbdams,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md3<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2)+s(p_up_natural_32_33)+s(p_up_pasture_23),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md4<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md5<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2)+uga,data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md6<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2)+s(cs_height,2)+s(cs_nbdams,2)+s(p_up_pasture_23)+s(p_up_arable_21,2)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md7<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2)+s(cs_height,2)+s(cs_nbdams,2)+s(p_up_pasture_23)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md8<-gam(d~s(annee)+s(elev_mean,2)+s(distance_sea,2)+s(temp_mean,2)+s(distance_source,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2)+s(cs_nbdams,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md9<-gam(d~s(annee)+s(elev_mean,2)+s(work,2)+s(temp_mean,2)+s(distance_source,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2)+s(cs_nbdams,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md10<-gam(d~s(annee)+s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md11<-gam(d~s(annee)+s(elev_mean,2)+s(distance_sea,2)+s(temp_mean,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2)+s(cs_height,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md12<-gam(d~s(annee)+s(elev_mean,2)+s(distance_sea,2)+s(temp_mean,2)+s(p_up_hetagr_24,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2)+s(cs_nbdams,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md13<-gam(d~s(annee)+s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md14<-gam(d~s(annee)+s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md14<-gam(d~s(annee)+s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+as.factor(cl_cs_nbdams)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md15<-gam(d~s(annee)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md71<-gam(d~s(annee)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_pasture_23,2)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md72<-gam(d~s(annee)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_pasture_23,2)+s(p_up_natural_32_33,2)+s(p_up_hetagr_24,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md73<-gam(d~s(annee)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_pasture_23,2)+s(p_up_hetagr_24,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))


md74<-gam(d~s(annee)+s(distance_sea)+s(temp_mean)+s(cs_nbdams)+s(p_up_pasture_23)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md741<-gam(d~s(annee)+s(distance_sea,1)+s(temp_mean,1)+s(cs_nbdams,1)+s(p_up_pasture_23,1)+s(p_up_natural_32_33,1),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md751<-gam(d~s(annee)+s(distance_sea,1)+s(elev_mean,1)+s(cs_nbdams,1)+s(p_up_pasture_23)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md761<-gam(d~s(annee)+s(distance_sea,1)+s(temp_mean,1)+s(cs_height,1)+s(p_up_pasture_23)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md771<-gam(d~s(annee)+s(distance_sea,1)+s(elev_mean,1)+s(cs_height,1)+s(p_up_pasture_23)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md611<-gam(d~s(annee)+s(distance_sea,1)+s(temp_mean,1)+s(cs_height,1)+s(p_up_pasture_23)+s(p_up_arable_21,2)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md621<-gam(d~s(annee)+s(distance_sea,1)+s(elev_mean,1)+s(cs_height,1)+s(p_up_pasture_23)+s(p_up_arable_21,2)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md631<-gam(d~s(annee)+s(distance_sea,1)+s(temp_mean,1)+s(cs_nbdams,1)+s(p_up_pasture_23)+s(p_up_arable_21,2)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md641<-gam(d~s(annee)+s(distance_sea,1)+s(elev_mean,1)+s(cs_nbdams,1)+s(p_up_pasture_23)+s(p_up_arable_21,2)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md771<-gam(d~s(annee)+s(distance_sea,1)+s(elev_mean,1)+s(cs_nbdams,1)+s(p_up_pasture_23)+s(p_up_arable_21,2)+s(p_up_natural_32_33)+s(p_up_forest_31,2)+s(p_up_hetagr_24,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mpa72<-gam(totalnumber!=0~s(annee)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_pasture_23)+s(p_up_natural_32_33)+s(p_up_hetagr_24,2)+s(p_up_arable_21)+s(p_up_forest_31),data=ers,family=binomial())
save(md771, file=str_c(datawd,"/dataEDAccm/predictions/md771.Rdata"))
save(mpa72, file=str_c(datawd,"/dataEDAccm/predictions/mpa72.Rdata"))

AIC(md771)
gamcheck(md771)


m1<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(cs_height,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_up_art_11_13,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
m2<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(cs_nbdams,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_up_art_11_13,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
m3<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_up_natural_32_33,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
m4<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2)+s(cs_height,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_natural_32_33,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
m5<-gam(d~s(annee)+s(distance_source,2)+s(temp_mean,2)+s(cs_height,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_natural_32_33,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
m6<-gam(d~s(annee)+s(distance_source,2)+s(temp_mean,2)+s(cs_nbdams,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_up_art_11_13,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md7<-gam(d~s(annee)+s(distance_sea,2)+s(elev_mean,2)+s(cs_nbdams,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_up_hetagr_24,2)+s(p_up_natural_32_33,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

mod74<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(cs_nbdams,2)+s(p_up_pasture_23)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod75<-gam(d~s(annee)+s(distance_sea,2)+s(elev_mean,2)+s(cs_nbdams,2)+s(p_up_pasture_23)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod76<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(cs_height,2)+s(p_up_pasture_23)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod77<-gam(d~s(annee)+s(distance_sea,2)+s(elev_mean,2)+s(cs_height,2)+s(p_up_pasture_23)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod61<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(cs_height,2)+s(p_up_pasture_23)+s(p_up_arable_21,2)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod62<-gam(d~s(annee)+s(distance_sea,2)+s(elev_mean,2)+s(cs_height,2)+s(p_up_pasture_23)+s(p_up_arable_21,2)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod63<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(cs_nbdams,2)+s(p_up_pasture_23)+s(p_up_arable_21,2)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod64<-gam(d~s(annee)+s(distance_sea,2)+s(elev_mean,2)+s(cs_nbdams,2)+s(p_up_pasture_23)+s(p_up_arable_21,2)+s(p_up_natural_32_33),data=ers[ers$totalnumber>0,],family=Gamma(link=log))



ers$p_up_21_24<-ers$p_up_hetagr_24+ers$p_up_arable_21
ers$p_up_31_33<-ers$p_up_forest_31+ers$p_up_natural_32_33
md16<-gam(d~s(annee)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_21_24,2)+s(p_up_pasture_23,2)+s(p_up_31_33,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))


x11()
plot(ers$temp_mean,ers$elev_mean)
legend(locator(1),paste("cor=",round(cor(ers$temp_mean,ers$elev_mean),2)),bty="n")

AIC(md1,md2,md3,md4,md5,md6,md7,md8,md9,md10,md11,md12,md13,md14,md15,md71,md72,md73,md74,md75,md76,md77,md61,md62,md63,md64)
x11();par(mfrow=c(2,5));plot.gam(md71,se=T,ask=FALSE)
x11();par(mfrow=c(2,5));plot.gam(md72,se=T,ask=FALSE)

#avec suppression T° négative --> md7 meilleur AIC
x11();par(mfrow=c(2,5));plot.gam(md71,se=F,ask=TRUE)

gamcheck(md15)
#Suivant la classe de barrages cumulés
md101<-gam(d~s(annee)+s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers[ers$totalnumber>0&ers$cl_cs_nbdams==1,],family=Gamma(link=log))
md102<-gam(d~s(annee)+s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers[ers$totalnumber>0&ers$cl_cs_nbdams==2,],family=Gamma(link=log))
md103<-gam(d~s(annee)+s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers[ers$totalnumber>0&ers$cl_cs_nbdams==3,],family=Gamma(link=log))
md104<-gam(d~s(annee)+s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers[ers$totalnumber>0&ers$cl_cs_nbdams==4,],family=Gamma(link=log))
md105<-gam(d~s(annee)+s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers[ers$totalnumber>0&ers$cl_cs_nbdams==5,],family=Gamma(link=log))
#pas de comparaison possible avec AIC car pas le même nombre d'opérations
x11();par(mfrow=c(2,5));plot.gam(md105,se=T,ask=FALSE)


#Modéles sélectionnés présence/absence
mpa10<-gam(totalnumber!=0~s(annee)+s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers,family=binomial())
mpa11<-gam(totalnumber!=0~s(annee)+s(elev_mean,2)+s(distance_sea,2)+s(temp_mean,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2)+s(cs_height,2),data=ers,family=binomial())
mpa12<-gam(totalnumber!=0~s(annee)+s(elev_mean,2)+s(distance_sea,2)+s(temp_mean,2)+s(p_up_hetagr_24,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2)+s(cs_nbdams,2),data=ers,family=binomial())
mpa13<-gam(totalnumber!=0~s(annee)+s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2),data=ers,family=binomial())
mpa14<-gam(totalnumber!=0~s(annee)+s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2),data=ers,family=binomial())
mpa15<-gam(totalnumber!=0~s(temp_mean,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers,family=binomial())
mpa16<-gam(totalnumber!=0~s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers,family=binomial())
mpa17<-gam(totalnumber!=0~s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers,family=binomial())
mpa18<-gam(totalnumber!=0~s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_hetagr_24,2)+s(p_up_pasture_23,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2),data=ers,family=binomial())
mpa19<-gam(totalnumber!=0~s(cs_nbdams,2),data=ers,family=binomial())
md71<-gam(totalnumber!=0~s(annee)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_pasture_23)+s(p_up_natural_32_33),data=ers,family=binomial())
md72<-gam(totalnumber!=0~s(annee)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_pasture_23)+s(p_up_natural_32_33)+s(p_up_hetagr_24,2)+s(p_up_arable_21)+s(p_up_forest_31),data=ers,family=binomial())
md73<-gam(totalnumber!=0~s(annee)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_pasture_23)+s(p_up_hetagr_24,2)+s(p_up_arable_21)+s(p_up_forest_31),data=ers,family=binomial())

AIC(mpa10,mpa12,mpa13,mpa14,mpa15,mpa16,mpa17,mpa18,mpa19,md71,md72,md73)
x11();par(mfrow=c(2,5));plot.gam(md72,se=T,ask=FALSE)
require(PresenceAbsence)
require(car)
mpa<-mpa10
mpa<-md73


confusion_matrix<-cmx(data.frame(plotID=rownames(ers),observed=ers$totalnumber!=0,
				predicted=predict(mpa,newdata=ers,type="response")))
Kappa(confusion_matrix)



#Régression linéaire multiple
var<-ers[,c("annee","elev_mean","alt_gradie","slope_mean","rain_mean","relative_distance","work","distance_sea","temp_mean",
				"distance_source","p_up_hetagr_24","p_up_pasture_23","p_up_arable_21","p_up_forest_31","cs_nbdams")]
par(mfrow=c(3,5))
#Histogramme des variables
for(i in 1:length(var)){hist(scale(var[,i]),main=names(var)[i])}
#Boxplot des variables
for(i in 1:length(var)){boxplot(scale(var[,i]),main=names(var)[i])}
layout(1) #supprime le fractionnement
#Nuage de points deux à deux
pairs(var)


lm1<-lm(d~annee+distance_sea+temp_mean+elev_mean+p_up_arable_21+p_up_pasture_23+p_up_forest_31+p_up_art_11_13+cs_height,data=ers[ers$totalnumber>0,],)
lm2<-lm(d~annee+distance_sea+temp_mean+elev_mean+p_up_arable_21+p_up_pasture_23+p_up_forest_31+p_up_art_11_13+cs_height,data=ers[ers$totalnumber>0,],)
lm3<-lm(d~annee+distance_sea+temp_mean+elev_mean+p_up_natural_32_33+p_up_pasture_23,data=ers[ers$totalnumber>0,],)
lm4<-lm(d~annee+distance_sea+temp_mean+elev_mean,data=ers[ers$totalnumber>0,],)
lm5<-lm(d~annee+distance_sea+temp_mean+elev_mean+uga,data=ers[ers$totalnumber>0,],)
lm6<-lm(d~annee+distance_sea+temp_mean+elev_mean+cs_height+cs_nbdams+p_up_pasture_23+p_up_arable_21+p_up_natural_32_33,data=ers[ers$totalnumber>0,],)
lm7<-lm(d~annee+distance_sea+temp_mean+elev_mean+cs_height+cs_nbdams+p_up_pasture_23+p_up_natural_32_33,data=ers[ers$totalnumber>0,],)
lm8<-lm(d~annee+elev_mean+distance_sea+temp_mean+distance_source+p_up_hetagr_24+p_up_pasture_23+p_up_arable_21+p_up_forest_31+cs_nbdams,data=ers[ers$totalnumber>0,],)
lm9<-lm(d~annee+elev_mean+work+temp_mean+distance_source+p_up_hetagr_24+p_up_pasture_23+p_up_arable_21+p_up_forest_31+cs_nbdams,data=ers[ers$totalnumber>0,],)
lm10<-lm(d~annee+temp_mean+elev_mean+distance_sea+cs_nbdams+p_up_hetagr_24+p_up_pasture_23+p_up_arable_21+p_up_forest_31,data=ers[ers$totalnumber>0,],)
lm11<-lm(d~annee+elev_mean+distance_sea+temp_mean+p_up_hetagr_24+p_up_pasture_23+p_up_arable_21+p_up_forest_31+cs_height,data=ers[ers$totalnumber>0,],)
lm12<-lm(d~annee+elev_mean+distance_sea+temp_mean+p_up_hetagr_24+p_up_arable_21+p_up_forest_31+cs_nbdams,data=ers[ers$totalnumber>0,],)
lm13<-lm(d~annee+temp_mean+elev_mean+distance_sea+cs_nbdams+p_up_hetagr_24+p_up_pasture_23+p_up_arable_21,data=ers[ers$totalnumber>0,],)
lm14<-lm(d~annee+temp_mean+elev_mean+distance_sea+cs_nbdams+p_up_hetagr_24+p_up_pasture_23,data=ers[ers$totalnumber>0,],)
lm15<-lm(d~annee+temp_mean+elev_mean+distance_sea+as.factor(cl_cs_nbdams)+p_up_hetagr_24+p_up_pasture_23,data=ers[ers$totalnumber>0,],)
lm16<-lm(d~annee+temp_mean+distance_sea+cs_nbdams+p_up_hetagr_24+p_up_pasture_23+p_up_arable_21+p_up_forest_31,data=ers[ers$totalnumber>0,],)
lm71<-lm(d~annee+elev_mean+distance_sea+cs_nbdams+p_up_pasture_23+p_up_natural_32_33,data=ers[ers$totalnumber>0,],)
lm72<-lm(d~annee+elev_mean+distance_sea+cs_nbdams+p_up_pasture_23+p_up_natural_32_33+p_up_hetagr_24+p_up_arable_21+p_up_forest_31,data=ers[ers$totalnumber>0,],)
lm73<-lm(d~annee+elev_mean+distance_sea+cs_nbdams+p_up_pasture_23+p_up_hetagr_24+p_up_arable_21+p_up_forest_31,data=ers[ers$totalnumber>0,],)
AIC(lm1,lm2,lm3,lm4,lm5,lm6,lm7,lm8,lm9,lm10,lm11,lm12,lm13,lm14,lm16,lm71,lm72,lm73,md1,md2,md3,md4,md5,md6,md7,md8,md9,md10,md11,md12,md13,md14,md15,md71,md72,md73)

#résidus régression -- vérification de la normalité
res<-residuals(lm1)
qqnorm(reg,datax=TRUE,ylab="quantiles observés",xlab="quantiles théoriques")
#Graphique des résidus
par(mfrow=c(3,5))
for(i in 1:length(var)){plot(var[,i],res,ylab="Résidus",xlab=names(var)[i]);abline(h=0)}
layout(1)





########Etude cas Bretagne 
m1<-gam(d~s(annee)+s(relative_distance,2)+s(temp_mean,2)+s(alt_gradie,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_hetagr_24,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb2<-gam(d~s(annee)+s(relative_distance,2)+s(temp_mean,2)+s(alt_gradie,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_hetagr_24,2)+s(cs_nbdams,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb3<-gam(d~s(annee)+s(relative_distance,2)+s(temp_mean,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_hetagr_24,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb4<-gam(d~s(annee)+s(relative_distance,2)+s(alt_gradie,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_hetagr_24,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb5<-gam(d~s(annee)+s(distance_source,2)+s(alt_gradie,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_hetagr_24,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb6<-gam(d~s(annee)+s(distance_source,2)+s(temp_mean,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_hetagr_24,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb7<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_hetagr_24,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb8<-gam(d~s(annee)+s(distance_sea,2)+s(alt_gradie,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_hetagr_24,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

mb71<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_hetagr_24,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb72<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(p_up_arable_21,2)+s(p_up_forest_31,2)+s(p_hetagr_24,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb73<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(p_up_forest_31,2)+s(p_hetagr_24,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb74<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(p_hetagr_24,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb75<-gam(d~s(annee)+s(distance_sea,2)+s(temp_mean,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

mb721<-gam(d~s(annee)+s(distance_sea)+s(temp_mean)+s(p_up_arable_21)+s(p_up_forest_31)+s(p_hetagr_24),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb722<-gam(d~s(annee)+s(distance_sea)+s(temp_mean)+s(p_up_arable_21)+s(p_up_forest_31)+s(p_hetagr_24)+s(cs_nbdams),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb723<-gam(d~s(annee)+s(distance_sea)+s(temp_mean)+s(p_up_arable_21)+s(p_up_forest_31)+s(p_hetagr_24),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mb724<-gam(d~s(annee)+s(distance_sea)+s(elev_mean)+s(p_up_arable_21)+s(p_up_forest_31)+s(p_hetagr_24),data=ers[ers$totalnumber>0,],family=Gamma(link=log))


AIC(mb1,mb2,mb3,mb4,mb5,mb6,mb7,mb8,mb71,mb72,mb73,mb74,mb75,mb721,mb722,mb723,mb724)
x11()
par(mfrow=c(2,4))
plot.gam(mb722,se=T)
gamcheck(mb722)
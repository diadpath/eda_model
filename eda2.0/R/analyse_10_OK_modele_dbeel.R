# Analyse : Presence/absence and Density model
# on ERS dataset
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#******************************************************************************
# TO RUN for models
source("EDACCM/init.r")
secteur<-select.list(c("Anglian","Basque","Brittany","Crepe","Ireland","Rhone","Western","Meuse"),multiple=FALSE)

load(file=paste(datawd,"/dataEDAccm/ccm",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers_full",secteur,".RData",sep=""))
if(secteur!="Crepe"){
Suivi2<-tapply(ers$N,ers$wso1_id,sum)
Suivi2<-data.frame(wso1_id=names(Suivi2),Suivi2=Suivi2)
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
#Deletion of operations with mean temperature <0
ers<-ers[!ers$temp_mean<0,]
#test with deletion of temperature < 4
#ers<-ers[ers$temp_mean>4,]
#Columns to know the wso1_id and wso_id integrated into ERS for models
ccm$ersdata[ccm$wso1_id%in%ers$wso1_id]<-2
ccm$ersdata[is.na(ccm$ersdata)]<-1
}

if(secteur=="Ireland"){
source("EDACCM/analyse_22_data_extraction_clc.R")
ers<-analyse_2_geology(data=ers)
#ers_full<-analyse_2_geology(data=ers_full)
ccm<-analyse_2_geology(ccm)
}

#Lancement pour créer le jeu de calibration/validation analyse_10_modele_calibration
#ers<-ers[!ers$wso1_id==107361,] #pb avec non_calc_surf >100
#ers<-ers[!ers$wso1_id%in%c(116462,107433,110910,115983,118373),] #pb avec distance source voir boxplot
#ers<-ers[!ers$wso1_id%in%c(109871,113152),]

#ers<-ers[!ers$wso1_id%in%c(116462),] #distance_source>100 
#ers<-ers[!ers$wso1_id%in%c(115772),]
#,115772 et d>70
##############################################################################################
# GAMAIC
#Density model (non null density) gamma(link=log)
#install.packages('hier.part')
#library(hier.part)
require(hier.part)
#detach(name=package:mgcv)
library(gam)  
# detach(mgcv)
source("EDAcommun/prg/outils/effet.R") 
source("EDAcommun/prg/outils/aide_modele.R") 

#4 effects  (with the script f_modele2)
source("EDAcommun/prg/outils/f_modele2.R") 


#Selection of the variables in the model with 11 groups from CLC

# FRANCE - BRITTANY & RHONE
ugaList<-levels(as.factor(ers$uga))
if (ugaList=="Brittany"){
	effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),c("s(elev_mean,3)","s(alt_gradie,3)","s(slope_mean,3)","s(temp_mean,3)","s(rain_mean,3)",
					"s(slope_mean,3)+s(alt_gradie,3)","s(slope_mean,3)+s(elev_mean,3)","s(slope_mean,3)+s(temp_mean,3)",
					"s(rain_mean,3)+s(elev_mean,3)","s(rain_mean,3)+s(temp_mean,3)"),
			c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(distance_source,3)+s(distance_sea,3)",
					"s(cs_nbdams,3)",
					"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)","s(distance_sea,3)+s(cs_nbdams,3)"),
			c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)","s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
					"s(p_up_urban,3)+s(p_up_agricultural,3)","s(p_up_urban,3)+s(p_up_no_impact,3)",
					"s(p_urban,3)+s(p_agricultural,3)","s(p_urban,3)+s(p_unimpact,3)"))
}

if (ugaList=="Rhone"){
	effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),c("s(elev_mean,3)","s(alt_gradie,3)","s(slope_mean,3)","s(temp_mean,3)","s(rain_mean,3)",
					"s(alt_gradie,3)+s(rain_mean,3)",
					"s(slope_mean,3)+s(rain_mean,3)"),
			c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(distance_source,3)+s(distance_sea,3)",
					"s(cs_nbdams,3)",
					"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)","s(distance_sea,3)+s(cs_nbdams,3)"),
			c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)","s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
					"s(p_up_urban,3)+s(p_up_agricultural,3)","s(p_up_urban,3)+s(p_up_no_impact,3)",
					"s(p_urban,3)+s(p_agricultural,3)"))
}

#ANGLIAN
if (secteur=="Anglian"){
effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),c("s(elev_mean,3)","s(alt_gradie,3)","s(slope_mean,3)","s(temp_mean,3)","s(rain_mean,3)",
				"s(elev_mean,3)+s(rain_mean,3)",
				"s(alt_gradie,3)+s(elev_mean,3)","s(alt_gradie,3)+s(slope_mean,3)","s(alt_gradie,3)+s(temp_mean,3)","s(alt_gradie,3)+s(rain_mean,3)",
				"s(slope_mean,3)+s(rain_mean,3)","s(slope_mean,3)+s(temp_mean,3)",
				"s(rain_mean,3)+s(temp_mean,3)"),
		c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(distance_source,3)+s(distance_sea,3)"),
		c("s(p_up_agricultural,3)","s(p_up_no_impact,3)","s(p_up_urban,3)","s(p_urban,3)","s(p_unimpact,3)","s(p_agricultural,3)",
				"s(p_up_no_impact,3)+s(p_up_urban,3)","s(p_unimpact,3)+s(p_urban,3)"))
}


# BASQUE
if (secteur=="Basque"){
	effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),
			c("s(elev_mean,3)","s(slope_mean,3)","s(temp_mean,3)","s(rain_mean,3)"),
			c("s(relative_distance,3)","s(distance_sea,3)","s(distance_source,3)","s(distance_source,3)+s(distance_sea,3)",
				"s(cs_nbdams,3)","s(cs_score,3)",
				"s(relative_distance,3)+s(cs_nbdams,3)","s(distance_sea,3)+s(cs_nbdams,3)","s(distance_source,3)+s(cs_nbdams,3)",
				"s(relative_distance,3)+s(cs_score,3)","s(distance_sea,3)+s(cs_score,3)","s(distance_source,3)+s(cs_score,3)",
				"s(alt_gradie,3)","s(alt_gradie,3)+s(cs_nbdams,3)","s(alt_gradie,3)+s(distance_sea,3)","s(alt_gradie,3)+s(cs_score,3)"),
		c("s(p_up_no_impact,3)","s(p_up_urban,3)"))
}

# WESTERN
if (secteur=="Western"){
	effet=list(c("s(annee,3)","s(annee,3)+s(month,3)"),
		c("s(elev_mean,3)","s(alt_gradie,3)","s(slope_mean,3)","s(temp_mean,3)","s(rain_mean,3)",
				"s(slope_mean,3)+s(rain_mean,3)","s(slope_mean,3)+s(alt_gradie,3)"),
		c("s(relative_distance,3)","s(distance_source,3)","s(distance_sea,3)","s(distance_source,3)+s(distance_sea,3)"),
		c("s(p_unimpact,3)","s(p_agricultural,3)","s(p_up_agricultural,3)","s(p_up_no_impact,3)"))
}
# IRELAND
if (secteur=="Ireland"){
	ers$annee<-as.factor(ers$annee)
	effet=list(c("annee","month","annee+month"),
			c("emu_name_short"),
			c("s(elev_mean,3)","s(alt_gradie,3)","s(slope_mean,3)","s(temp_mean,3)","s(rain_mean,3)",
			  "s(p_non_calc_surf,3)","s(p_very_calc_surf,3)","s(p_mod_calc_surf,3)","s(pcalc,3)",
			  "s(alt_gradie,3)+s(slope_mean,3)",
			  "s(p_non_calc_surf,3)+s(elev_mean,3)","s(p_non_calc_surf,3)+s(alt_gradie,3)","s(p_non_calc_surf,3)+s(rain_mean,3)",
			  "s(p_non_calc_surf,3)+s(temp_mean,3)",
			  "s(p_mod_calc_surf,3)+s(elev_mean,3)","s(p_mod_calc_surf,3)+s(alt_gradie,3)","s(p_mod_calc_surf,3)+s(slope_mean,3)",
			  "s(p_mod_calc_surf,3)+s(temp_mean,3)","s(p_mod_calc_surf,3)+s(rain_mean,3)",
			  "s(p_very_calc_surf,3)+s(elev_mean,3)","s(p_very_calc_surf,3)+s(alt_gradie,3)","s(p_very_calc_surf,3)+s(slope_mean,3)",
			  "s(p_very_calc_surf,3)+s(temp_mean,3)","s(p_very_calc_surf,3)+s(rain_mean,3)"),
			c("s(relative_distance,3)","s(distance_sea,3)"),
			c("s(p_unimpact,3)","s(p_agricultural,3)","s(p_up_agricultural,3)","s(p_up_no_impact,3)"))
}

# Meuse
if (secteur=="Meuse"){
	ers$annee<-as.numeric(as.character(ers$annee))
	effet=list(c("s(annee,3)","month","s(annee,3)+month"),
			c("s(elev_mean,3)","s(temp_mean,3)",
					"s(temp_mean,3)"),
			c("s(distance_sea,3)", "s(cs_nbdams,3)", "s(cs_height,3)","s(distance_sea,3)+s(slope_mean,3)","s(cs_nbdams,3)+s(slope_mean,3)","s(cs_height,3)+s(slope_mean,3)",
					"s(distance_sea,3)+s(c_area,3)","s(cs_nbdams,3)+s(c_area,3)","s(cs_height,3)+s(c_area,3)"), 
			c("s(relative_distance,3)", "s(distance_source,3)","s(shree,3)","s(scheid,3)", "s(strahler,3)"),
			c("s(p_unimpact,3)","s(p_agricultural,3)","s(p_up_agricultural,3)","s(p_up_no_impact,3)"))

}
# colnames(ers)
# dim(ers)

# CREPE
if (secteur=="Crepe"){
	effet=list(c("s(annee,3)"),
			c("s(relative_distance,3)","s(distance_source,3)","s(distance_sea,3)","s(cs_nbdams,3)","s(up_area,3)",
					"s(distance_source,3)+s(distance_sea,3)","s(distance_source,3)+s(cs_nbdams,3)",
					"s(up_area,3)+s(cs_nbdams,3)","s(up_area,3)+s(distance_sea,3)"))
}

# CREPE without relative_distance
if (secteur=="Crepe"){
	effet=list(c("s(annee,3)"),
			c("s(distance_source,3)","s(distance_sea,3)","s(cs_nbdams,3)","s(up_area,3)",
					"s(distance_source,3)+s(distance_sea,3)","s(distance_source,3)+s(cs_nbdams,3)",
					"s(up_area,3)+s(cs_nbdams,3)","s(up_area,3)+s(distance_sea,3)"))
}
source("EDAcommun/prg/outils/effet.R") 
source("EDAcommun/prg/outils/f_modele2.R")  
source("EDAcommun/prg/outils/aide_modele.R") 

ers[924,97]<-0
#ersinit<-ers
#ers<-ersinit
#To enlarge the windows and see everything increase the width
options(width=80)
#Density (non null) model (logarithm link, gamma distribution)
modele<-f_modele2(effet,y="d")
length(modele) #Number of model to test # 11200 pour Meuse
select<-ers$d>0  #selection of non null density 
result=gamaic(modele,poids=NULL,data=ers[select,],family=Gamma(link=log))
print.aic.glm(resultat=result,nb_model=10,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)
save(result,file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_md_allmodel.RData",sep=""))
#Ireland 1080
#pb with modele 3222
#ers[917,97]<-0  j avais un inf...
result=gamaic(d ~ s(annee,3),poids=NULL,data=ers[select,],family=Gamma(link=log))

mod<-gam(d~NULL,data=ers[ers$d>0,],family=Gamma(link=log))

#Best density model for France (s=4) md210, md198


#Presence/absence model (logit link, binomiale distribution) 
modele1<-f_modele2(effet,y="d!=0")
result1=gamaic(modele1,poids=NULL,data=ers,family=binomial())

print.aic.glm(resultat=result1,nb_model=10,delta.aic=100,kappa=FALSE,nb_digit_aic=1)
print(summary(as.factor(ers$uga))) 
save(result1,file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_mpa_allmodel.RData",sep=""))

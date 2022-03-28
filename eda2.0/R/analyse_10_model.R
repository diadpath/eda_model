# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#Possible de comparer que des modèles où la réponses est la même, sous la même forme
#Pas possible de comparer directement des modèles relatifs à deux lois de distribution différentes
#Il est nécessaires que les modèles soient emboités
#Pas possible de comparer y~x  et y~log(x)    ou y~x  et  log(y)~ x


#...................................................................................................
#Modelisation
library(hier.part)
library(gam)
source("EDAcommun/prg/outils/effet.R") 
source("EDAcommun/prg/outils/aide_modele.R") 

#detach("package:gam")
library(mgcv)
require(PresenceAbsence)
m_glm_0<-glm(n150!=0~annee+distance_sea+temp_mean+elev_mean+cs_nbdams+pasture_23+arable_21+
				work+cs_height,data=ers,family=binomial())
AIC(m_glm_0)
m_gam_0<-gam(n150!=0~s(annee)+s(distance_sea,k=3)+s(temp_mean,k=3)+s(elev_mean,k=3)+
				s(work)+s(cs_height),data=ers,family=poisson())
AIC(m_gam_0)
plot(fitted(m_gam_0),residuals(m_gam_0))

m_gam_0<-gam(totalnumber!=0~s(distance_sea,k=3)+s(elev_mean,k=3),data=ers,family=binomial())
modele_150_gam_0=gam(effectif!=0 ~s(distance_mer,k=3)+s(relative_distance,k=3)+s(surface_station,k=3)+as.factor(bassin)+s(bio01,k=3),data=jeu_selection,family=binomial(),maxit=300)  

AIC(m_gam_0)
m_gam_0<-gam(totalnumber!=0~s(temp_mean,k=3)+s(elev_mean,k=3),data=ers,family=binomial())
AIC(m_gam_0)

modele=f_modele_bis(effet1=c(
				"s(annee)","s(distance_source)","s(temp_mean)",
				"s(arable_21)","s(pasture_23)","s(hetagr_24)","s(forest_31)"
				),
		effet2=c("s(elev_mean)","s(slope_mean)","s(rain_mean)","s(distance_sea)","s(work)","s(cs_height)","s(cs_nbdams)"),
		y="totalnumber")
# Erreur dans f_modele_bis(effet1 = c("s(annee)", "s(rain_mean)"), "s(distance_source)",  : 
#   argument(s) inutilisé(s) ("s(distance_source)")

select<-ers$totalnumber!=0  #sélection des effectifs non nuls

result=gamaic(modele,poids=NULL,data=ers[select,],family=binomial()) 



library(mgcv)
set.seed(0) 

#Modèle pour les valeurs positives - utilisation de la loi gamma
glm_dens<-glm(totalnumber>0~annee+nbdams+elev_mean,data=ers[ers$totalnumber>0,],family=Gamma)
summary(glm_dens)
anova(glm_dens,test="Chisq")
windows()
par(mfcol=c(2,2))
plot(glm_dens)

#Alternative avec un modèle Gaussien sur les données positives log-transformées
glm_denspos<-glm(log(totalnumber>0)~annee+nbdams+ef_wetted_area+elev_mean+as.factor(op_cd_objectifpeche),data=ers[ers$totalnumber>0,],family=poisson)
summary(glm_dens)
anova(glm_dens,test="Chisq")
windows()
par(mfcol=c(2,2))
plot(glm_dens)


#Prèsence absence

m_glm<-glm(cbind(n150,totalnumber)~annee,data=ers,family=binomial)
m2_glm<-glm(cbind(n150_300,totalnumber)~annee,data=ers,family=binomial)
year<-data.frame(annee=seq(from=min(ers$annee),to=max(ers$annee),by=1))
p1<-predict(m_glm,newdata=year,type="link",se=TRUE)
p1
p2<-predict(m2_glm,newdata=year,type="link",se=TRUE)
###plot(year$annee,p1$fit)   #pb
lines(year$annee,p2$fit,col="green")

##############################################################################################
# GAMAIC
#Modéle de densité (non nulles) gamma(link=log)
library(hier.part)
library(gam)  #detach("package:mgcv")
source("EDAcommun/prg/outils/effet.R") 
source("EDAcommun/prg/outils/aide_modele.R") 

#Variables prises en compte issues de l'ACP6 (cf. Analyse_6_acp_afc)
summary(ers[,c("annee","distance_sea","cs_nbdams","cs_height","work","relative_distance",
"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","p_art_11_13","p_arable_21",
"p_pasture_23","p_hetagr_24","p_forest_31","p_natural_32_33","p_up_arable_21",
"p_up_pasture_23","p_up_hetagr_24","p_up_forest_31","p_up_natural_32_33",
"totalnumber","n150","n150_300","n300_450","n450_600","n600","uga")])

#Suppression 3 pêches où relative_distance =NA (à vérifier)
ers[is.na(ers$relative_distance),c("gid","st_id","relative_distance","distance_sea","distance_source")]
stgid=c('263526','277078','238463')
ers$relative_distance[ers$gid %in% stgid]<-0


#Variables pouvant entrer dans le modèle :
#"annee","distance_sea","cs_nbdams","cs_height","work","relative_distance",
#"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","p_art_11_13","p_arable_21",
#"p_pasture_23","p_hetagr_24","p_forest_31","p_natural_32_33","p_up_arable_21",
#"p_up_pasture_23","p_up_hetagr_24","p_up_forest_31","p_up_natural_32_33"


ers$pa<-rep(1,dim(ers)[1])
ers$pa[ers$totalnumber==0]<-0

ers$densite<-ers$totalnumber/ers$op_surfaceechantillon
ers$dn150<-ers$n150/ers$op_surfaceechantillon
ers$dn150_300<-ers$n150_300/ers$op_surfaceechantillon
ers$dn300_450<-ers$n300_450/ers$op_surfaceechantillon
ers$dn450_600<-ers$n450_600/ers$op_surfaceechantillon
ers$dn600<-ers$n600/ers$op_surfaceechantillon

plot(ers$totalnumber~ers$op_surfaceechantillon)
plot(ers$densite~ers$op_surfaceechantillon)  #réponse non linéaire
plot(ers$densite~ers$annee)
plot(loess.smooth(ers$annee,ers$densite,span=0.15),type="l")
lo1<-loess(ers$densite~ers$annee,span=0.75)
predict(lo1,data.frame(annee=min(ers$annee):max(ers$annee)),se=T)
predict(lo1,data.frame(annee=min(ers$annee):max(ers$annee)),se=T)

x11();plot(ers$annee,ers$densite,ylim=c(0,0.002));lines(loess.smooth(ers$annee,ers$densite),type='l',col='red')

library(ggplot2)
x11()
ggplot(ers, aes(y = densite, x = annee)) + geom_point()
#On ajoute une courbe de regression avec les espaces d'erreur.
ggplot(ers, aes(y = densite, x = annee)) + geom_point() + stat_smooth(fill = alpha("blue", 0.2),colour = "darkblue", size = 2)

x11()
ggplot(ers, aes(y = totalnumber, x = annee)) + geom_point()
ggplot(ers, aes(y = totalnumber, x = annee)) + geom_point() + stat_smooth(fill = alpha("blue", 0.2),colour = "darkblue", size = 2)

x11();scatter.smooth(ers$annee,ers$totalnumber)
boxplot(ers$densite~ers$annee)
x11()
hist(log(10000*ers$densite[ers$totalnumber>0]),breaks=20)


summary(ers$densite[ers$totalnumber>0])
summary(ers[ers$totalnumber>700,])

ers$densite<-log(ers$densite)
ers1

#4 effets  (avec script f_modele2)
source("EDAcommun/prg/outils/f_modele2.R") 

#Suppression du point 06380307
ers1<-ers[!ers$st_id=="06380307",]
ers<-ers1
#totalnumber
effet=list(c("elev_mean","alt_gradie","slope_mean","rain_mean"),
		c("relative_distance","work","distance_sea"),
		"temp_mean","distance_source","p_up_hetagr_24","p_up_pasture_23","p_up_arable_21","p_up_forest_31","cs_nbdams")
effet=list(c("s(elev_mean)","s(alt_gradie)","s(slope_mean)","s(rain_mean)"),
		c("s(relative_distance)","s(work)","s(distance_sea)"),
		"s(temp_mean)","s(distance_source)","s(p_up_hetagr_24)","s(p_up_pasture_23)","s(p_up_arable_21)","s(p_up_forest_31)","s(cs_nbdams)")

summary(ers[,c("densite","elev_mean","alt_gradie","slope_mean","rain_mean","relative_distance","work","distance_sea",
				"temp_mean","distance_source","p_up_art_11_13","p_up_pasture_23","p_up_arable_21","p_up_forest_31","cs_nbdams")])
#Données négatives dans temp_mean --> pb dans les modèles

modele<-f_modele2(effet,y="d")

#totalnumber
modele=f_modele_bis(effet1=c("s(annee)","s(distance_sea)","s(temp_mean)","s(elev_mean)","s(up_catchment_area)",
				"s(p_up_arable_21)","s(p_up_pasture_23)","s(p_up_forest_31)","s(p_up_art_11_13)"),
		effet2=c("s(cs_height)","s(cs_nbdams)"),
		y="densite")
modele=f_modele_bis(effet1=c("s(annee)","s(distance_sea,2)","s(temp_mean,2)","s(elev_mean,2)","s(up_catchment_area,2)",
				"s(p_up_arable_21,2)","s(p_up_pasture_23,2)","s(p_up_forest_31,2)","s(p_up_art_11_13,2)"),
		effet2=c("s(cs_height,2)","s(cs_nbdams,2)"),
		y="densite")		
select<-ers$totalnumber>0  #sélection des effectifs non nuls
modele[[9]]<-"densite ~ s(elev_mean)+s(relative_distance)"

result=gamaic(modele,poids=NULL,data=ers[select,],family=Gamma(link=log))
print.aic.glm(resultat=result,nb_model=10,delta.aic=TRUE,kappa=FALSE,
		nb_digit_aic=1)
save(result,file=paste(datawd,"/dataEDAccm/result.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/result.RData",sep=""))



for(i in 1:length(modele)){
	print(modele[[i]])
	print(gam(modele[[i]],data=ers[ers$totalnumber > 0,],family=Gamma(link=log)))
    print(AIC(gam(modele[[i]],data=ers[select,],family=Gamma(link=log))))
}


mod1_densite<-gam(densite~s(annee)+s(distance_sea)+s(temp_mean)+s(elev_mean)+s(p_up_arable_21)+s(p_up_pasture_23)+s(p_up_forest_31)+ s(p_up_art_11_13)+s(cs_nbdams),data=ers[ers$totalnumber>0,],family=Gamma(link="log"))
mod2_densite<-gam(densite~s(annee)+s(distance_sea)+s(temp_mean)+s(elev_mean)+s(p_up_arable_21)+s(p_up_pasture_23)+s(p_up_forest_31)+ s(p_up_art_11_13)+s(cs_nbdams),data=ers[ers$totalnumber>0,],family=gaussian(link="log"))
mod2_densite<-gam(densite~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+ s(p_up_art_11_13,2)+s(cs_nbdams,2),data=ers[ers$totalnumber>0,],family=Gamma(link="log"))

mod1_densite<-gam(densite~s(annee)+s(distance_sea)+s(temp_mean)+s(elev_mean)+s(p_up_arable_21)+s(p_up_pasture_23)+s(p_up_forest_31)+ s(p_up_art_11_13)+s(cs_height)+s(up_catchment_area),data=ers[ers$totalnumber>0,],family=gaussian(link="log"))

mod2_densite<-gam(dn150_300~s(annee)+s(distance_sea)+s(temp_mean)+s(elev_mean)+s(p_up_arable_21)+s(p_up_pasture_23)+s(p_up_forest_31)+ s(p_up_art_11_13)+s(cs_height),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod3_densite<-gam(dn300_450~s(annee)+s(distance_sea)+s(temp_mean)+s(elev_mean)+s(p_up_arable_21)+s(p_up_pasture_23)+s(p_up_forest_31)+ s(p_up_art_11_13)+s(cs_height),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod4_densite<-gam(dn450_600~s(annee)+s(distance_sea)+s(temp_mean)+s(elev_mean)+s(p_up_arable_21)+s(p_up_pasture_23)+s(p_up_forest_31)+ s(p_up_art_11_13)+s(cs_height),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mod5_densite<-gam(dn600~s(annee)+s(distance_sea)+s(temp_mean)+s(elev_mean)+s(p_up_arable_21)+s(p_up_pasture_23)+s(p_up_forest_31)+ s(p_up_art_11_13)+s(cs_height),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

mod1b_densite<-gam(totalnumber~s(annee)+s(op_surfaceechantillon)+s(distance_sea)+s(temp_mean)+s(elev_mean)+s(p_up_arable_21)+s(p_up_pasture_23)+s(p_up_forest_31)+ s(p_up_art_11_13)+s(cs_height),data=ers[ers$totalnumber>0,],family=gaussian(link=log))


mod1_densite<-gam(totalnumber~s(annee)+s(distance_sea,2)+s(temp_mean,2)+s(elev_mean,2)+s(p_up_arable_21,2)+s(p_up_pasture_23,2)+s(p_up_forest_31,2)+s(p_up_art_11_13,2)+s(cs_height,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Fonction pour l'analyse du modèle
gamcheck<-function(mod1_densite){
x11();par(mfrow=c(2,5));plot.gam(mod1_densite,se=T,ask=FALSE)
x11();par(mfrow=c(2,4));plot(mod1_densite,residuals=T)
x11();test_distribution(mod1_densite,graph=1)
x11();test_distribution(mod1_densite,graph=2)
x11();plot(fitted(mod1_densite),residuals(mod1_densite))
x11();hist(residuals(mod1_densite))
x11();plot(mod1_densite$data$densite,residuals(mod1_densite))
x11();plot(mod1_densite$data$densite,residuals(mod1_densite))
x11();plot(mod2_densite$data$densite,mod2_densite$data$densite-fitted(mod2_densite))
x11();plot(mod1_densite$data$densite,mod1_densite$data$densite-fitted(mod1_densite))
cor.test(mod1_densite$data$densite,mod1_densite$data$densite-fitted(mod1_densite),method="spearman",exact=TRUE)


x11();plot(mod1_densite$data$densite,fitted(mod1_densite))
x11();plot(mod1_densite$data$totalnumber,fitted(mod1_densite))

#AIC
aic=AIC(mod1_densite)
aic
#Pourcentage de déviance
df=mod1_densite$df.residual
#DévianceExpliquée=1-DévianceRésiduelle/DévianceNulle
#Le degré de concordance entre les observations et les valeurs ajustées par le modèle (Pearce & Ferrier 2000) est mesuré
#Plus un modèle explique convenablement les variations de la réponse et plus la proportion de déviance expliquée est proche de 1.
pdev=1-(deviance(mod1_densite)/mod1_densite$null.deviance)
print(c("pdev",pdev))
}

gamcheck(mod1b_densite)

plot(ers$elev_mean,ers$distance_sea)
x11()
plot(ers$temp_mean,ers$distance_sea)

x11();gam.check(mod1_densite)
anova(mod1_densite)

mod3_densite<-gam(totalnumber~annee+ef_wetted_area+slope_mean,data=ers[ers$totalnumber>0,],family=Gamma(link=log))
step(mod3_densite,direction="backward",trace=T)

summary(mod1_densite)

plot(mod1_densite,residuals=F,se=T,ask=T)
plot(resid(mod1_densite))
hist(resid(mod1_densite))



#n150
modele=f_modele_bis(effet1,effet2),y="n150")

select<-ers$n150>0  #sélection des effectifs non nuls

resultn150=gamaic(modele,poids=NULL,data=ers[select,],family=Gamma(link=log)) 
paicn150<-print.aic.glm(resultat=resultn150,nb_model=10,delta.aic=NULL,kappa=FALSE,
		nb_digit_aic=1)

#n150_300
modele=f_modele_bis(effet1=c(
				"s(annee)","s(distance_sea)","s(temp_mean)"
		),
		effet2=c("s(elev_mean)","s(rain_mean)","s(cs_height)","s(cs_nbdams)",
				"s(p_arable_21)","s(p_pasture_23)","s(p_hetagr_24)","s(p_forest_31)",
				"s(p_up_arable_21)","s(p_up_pasture_23)","s(p_up_hetagr_24)","s(p_up_forest_31)"
		),
		y="n150_300")

select<-ers$n150_300>0  #sélection des effectifs non nuls

resultn150_300=gamaic(modele,poids=NULL,data=ers[select,],family=Gamma(link=log)) 
paicn150_300<-print.aic.glm(resultat=resultn150_300,nb_model=10,delta.aic=NULL,kappa=FALSE,
		nb_digit_aic=1)


#n300_450
modele=f_modele_bis(effet1=c(
				"s(annee)","s(distance_sea)","s(temp_mean)"
		),
		effet2=c("s(elev_mean)","s(rain_mean)","s(cs_height)","s(cs_nbdams)",
				"s(p_arable_21)","s(p_pasture_23)","s(p_hetagr_24)","s(p_forest_31)",
				"s(p_up_arable_21)","s(p_up_pasture_23)","s(p_up_hetagr_24)","s(p_up_forest_31)"
		),
		y="n300_450")

select<-ers$n300_450>0  #sélection des effectifs non nuls

resultn300_450=gamaic(modele,poids=NULL,data=ers[select,],family=Gamma(link=log)) 
paicn300_450<-print.aic.glm(resultat=resultn300_450,nb_model=10,delta.aic=NULL,kappa=FALSE,
		nb_digit_aic=1)

#n450_600
#
modele=f_modele_bis(effet1=c(
				"s(annee)","s(distance_sea)","s(temp_mean)"
		),
		effet2=c("s(elev_mean)","s(rain_mean)","s(cs_height)","s(cs_nbdams)",
				"s(p_arable_21)","s(p_pasture_23)","s(p_hetagr_24)","s(p_forest_31)",
				"s(p_up_arable_21)","s(p_up_pasture_23)","s(p_up_hetagr_24)","s(p_up_forest_31)"
		),
		y="n450_600")

select<-ers$n450_600>0  #sélection des effectifs non nuls

resultn450_600=gamaic(modele,poids=NULL,data=ers[select,],family=Gamma(link=log)) 
paicn450_600<-print.aic.glm(resultat=resultn450_600,nb_model=10,delta.aic=NULL,kappa=FALSE,
		nb_digit_aic=1)


#n600 
#s(annee) + s(distance_sea) + s(temp_mean) + s(p_up_hetagr_24) 4916.5
modele=f_modele_bis(effet1=c(
				"s(annee)","s(distance_sea)","s(temp_mean)"
		),
		effet2=c("s(elev_mean)","s(rain_mean)","s(cs_height)","s(cs_nbdams)",
				"s(p_arable_21)","s(p_pasture_23)","s(p_hetagr_24)","s(p_forest_31)",
				"s(p_up_arable_21)","s(p_up_pasture_23)","s(p_up_hetagr_24)","s(p_up_forest_31)"
		),
		y="n600")

select<-ers$n600>0  #sélection des effectifs non nuls

resultn600=gamaic(modele,poids=NULL,data=ers[select,],family=Gamma(link=log)) 
paicn600<-print.aic.glm(resultat=resultn600,nb_model=10,delta.aic=NULL,kappa=FALSE,
		nb_digit_aic=1)




#############################  A VOIR ##########################################
library(gam)  #detach("package:mgcv")
select<-ers$totalnumber>0  #sélection des effectifs non nuls
gam.scope = list(
		~ 1+annee,
		~ 1+temp_mean + s(temp_mean,2)+ s(temp_mean,3),
		~ 1+distance_sea+s(distance_sea,2)+s(distance_sea,3),
		~ 1+elev_mean,
		~ 1+cs_nbdams+s(cs_nbdams,2)+s(cs_nbdams,3),
		~ 1+p_arable_21+s(p_arable_21,2),
		~ 1+p_pasture_23+s(p_pasture_23,2),
		~ 1+p_forest_31+s(p_forest_31,2)
		)
		
		+s(elev_mean,2)+s(elev_mean,3)
		~ 1+cs_height+s(cs_height,2)+s(cs_height,3),
fit0 = gam(totalnumber~ 1, data=ers[select,], family = Gamma(link=log))
fit = step.gam(fit0, scope = gam.scope,
		direction = "both", trace = TRUE)
#Erreur : impossible d'allouer un vecteur de taille 205.0 Mo

#Meilleur modèle : totalnumber ~ annee + s(distance_source,2)+s(rain_mean,3)+
#			s(temp_mean,3)+s(elev_mean,3)+s(cs_height,3)+s(cs_nbdams,3)+s(distance_sea,3) 
m_gam_0<-gam(totalnumber~1+annee+s(distance_source,2)+s(rain_mean,3)+s(temp_mean)+s(elev_mean,3)+
				s(cs_height,3)+s(cs_nbdams,3)+s(distance_sea,3),data=ers[select,],family=Gamma(link=log))
AIC(m_gam_0)
summary(m_gam_0)
gam.control(m_gam_0)
pred = predict(fit, newdata = test, type = "response")


#Modèle OK
library(mgcv)   #detach("package:gam")
set.seed(0)

m_gam_0<-gam(totalnumber~annee+s(distance_source)+s(rain_mean)+s(temp_mean)+s(elev_mean)+
				s(cs_height)+s(cs_nbdams)+s(distance_sea),data=ers[select,],family=Gamma(link=log))
m_gam<-function(m_gam){
	print("summary-model")
	print(summary(m_gam))
	print("AIC")
	print(AIC(m_gam))
	x11()
	plot(m_gam)
	x11()
	gam.check(m_gam)
}

m_gam(m_gam_0)

m_gam_1<-gam(totalnumber~annee+s(distance_source)+s(temp_mean)+s(elev_mean)+
				s(cs_height)+s(cs_nbdams)+s(distance_sea),data=ers[select,],family=Gamma(link=log))
m_gam_2<-gam(totalnumber~annee+s(distance_source)+s(temp_mean)+s(elev_mean)+
				s(cs_height)+s(cs_nbdams)+s(distance_sea),data=ers[select,],family=Gamma(link=log))
m_gam_3<-gam(totalnumber~annee+s(distance_source)+s(temp_mean)+s(elev_mean)+
				s(cs_nbdams)+s(distance_sea),data=ers[select,],family=Gamma(link=log))
AIC(m_gam_0,m_gam_1,m_gam_2,m_gam_3)



library(gam) #detach("package:mgcv")  #pour avoir modèle avec s=2,3...
m_gam_1<-gam(totalnumber~annee+s(distance_source,2)+s(rain_mean)+s(temp_mean)+s(elev_mean)+
				s(cs_height)+s(cs_nbdams)+s(distance_sea),data=ers[select,],family=Gamma(link=log))

m_gam(m_gam_0)




m_gam_1<-gam(totalnumber~1+annee+s(distance_source)+s(rain_mean)+s(temp_mean)+s(elev_mean)+s(cs_height)+s(cs_nbdams)+s(arable_21)+s(hetagr_24)+s(forest_31),data=ers[select,],family=Gamma(link=log))
summary(m_gam_1)
plot(m_gam_1)
AIC(m_gam_1)

m_gam_2<-gam(totalnumber~1+annee+s(distance_source)+s(rain_mean)+s(temp_mean)+s(elev_mean)+s(cs_height)+s(cs_nbdams)+s(arable_21)+s(hetagr_24),data=ers[select,],family=Gamma(link=log))
summary(m_gam_2)
plot(m_gam_2)
AIC(m_gam_2)

m_gam_3<-gam(totalnumber~1+annee+s(distance_source)+s(rain_mean)+s(temp_mean)+s(elev_mean)+s(cs_height)+s(cs_nbdams)+s(hetagr_24),data=ers[select,],family=Gamma(link=log))
summary(m_gam_3)
plot(m_gam_3)
AIC(m_gam_3)

m_gam_4<-gam(totalnumber~1+annee+s(distance_source)+s(rain_mean)+s(temp_mean)+s(elev_mean),data=ers[select,],family=Gamma(link=log))
summary(m_gam_4)
plot(m_gam_4)
AIC(m_gam_4)


AIC(m_gam_0,m_gam_1,m_gam_2,m_gam_3,m_gam_4)







modele<-function(Var,dat){
a<-dat$Var
print(a)
}

mod1_densite<-gam(Var~s(annee)+s(distance_source,2)+s(cs_nbdams,2),data=ers[ers$dat>0&!(is.na(ers$distance_source)),],family=Gamma(link=log))
}
x11();plot.gam(mod1_densite,se=T,ask=TRUE)
x11();par(mfrow=c(2,2));plot(mod1_densite,all.terms=T,se=T)
x11();plot(mod1_densite,residuals=T)
x11();test_distribution(mod1_densite,graph=1)
x11();test_distribution(mod1_densite,graph=2)
x11();plot(fitted(mod1_densite),residuals(mod1_densite))

anova(mod1_densite)



#Modèle complet avec un lien logarithme et une distribution quasipoissonnienne
#variable à expliquer surdispersée (variance supérieure à la moyenne)
var(ers$totalnumber)  #estimation non biaisée de la variance avec (n-1)
mean(ers$totalnumber)

#Quasi-poisson
library(mgcv)
set.seed(0) 
M_eff_complet<-gam(totalnumber~s(annee)+s(op_surfaceechantillon)+s(distance_sea)+s(temp_mean)+s(alt_gradie)+s(rain_mean),data=ers,family=quasipoisson(link=log))
M_eff1<-gam(totalnumber~s(annee)+s(distance_sea)+s(temp_mean)+s(alt_gradie)+s(rain_mean),data=ers,family=quasipoisson(link=log))
M_eff2<-gam(totalnumber~s(annee)+s(distance_sea)+s(temp_mean)+s(alt_gradie),data=ers,family=quasipoisson(link=log))

c_hat<-summary(M_eff_complet)$dispersion
QAIC<-function(model.candidat,c_hat){
	k<-length(model.candidat$coefficients)+1
	(model.candidat$deviance/c_hat)+2*k
}
QAIC(M_eff_complet,c_hat)
QAIC(M_eff1,c_hat)
QAIC(M_eff2,c_hat)


summary(M_eff_complet)
plot(M_eff_complet,pages=1,residuals=TRUE)  ## show partial residuals
x11()
plot(M_eff_complet,pages=1,seWithMean=TRUE) ## `with intercept' CIs

M_eff_rain<-gam(totalnumber~s(annee)+s(op_surfaceechantillon)+s(distance_sea)+s(winter)+s(alt_gradie),data=ers,family=quasipoisson(link=log))
QAIC(M_eff_rain,c_hat)

M_eff_rain<-gam(totalnumber~s(annee)+s(op_surfaceechantillon)+s(distance_sea)+s(winter)+s(alt_gradie),data=ers,family=quasipoisson(link=log))
summary(M_eff_rain)
QAIC(M_eff_rain,c_hat)
x11()
plot(M_eff_rain,residuals=TRUE)  ## show partial residuals
x11()
plot(M_eff_rain,pages=1,seWithMean=TRUE) ## `with intercept' CIs

#Calcul du coeeficient de dispersion
summary(M_eff_complet)$dispersion
#Observation du graph des résidus (pour l'observations de structures)
x11()
plot(resid(M_eff_complet))
#Effet partiel des différents facteurs
x11()
plot.gam(M_eff_complet)

#Modèle de présence-absence d'anguilles jaunes avec un lien logit et une distribution binomiale
ers$PrsAbs<-ifelse(ers$totalnumber>0,1,0)
mod_prsabs1<-gam(PrsAbs~s(annee)+s(op_surfaceechantillon)+s(distance_sea)+s(winter)+s(alt_gradie)+s(ef_wetted_area),data=ers,family=binomial(link=logit))
summary(mod_prsabs1)
plot(mod_prsabs1)

regn150 <- glm(cbind(n150,totalnumber)~annee,data=ers,family=binomial)
regn150_300 <- glm(cbind(n150_300,totalnumber)~annee,data=ers,family=binomial)
regn300_450 <- glm(cbind(n300_450,totalnumber)~annee,data=ers,family=binomial)
regn450_600 <- glm(cbind(n450_600,totalnumber)~annee,data=ers,family=binomial)
regn600 <- glm(cbind(n600,totalnumber)~annee,data=ers,family=binomial)

summary(regn150)
shapiro.test(regn150$res)
hist(regn150$res)
anova(regn150, test = "Chi")
predn150 <- predict(regn150, type = "response")

plot(ers$annee,glm(cbind(ers$n150,ers$totalnumber)~ers$annee,family=binomial(link=logit))$fit,ylim=c(0,1))
lines(ers$annee,glm(cbind(ers$n150_300,ers$totalnumber)~ers$annee,family=binomial(link=logit))$fit)

ANNEE<-min(ers$annee):max(ers$annee)
year <- data.frame(year=ANNEE)
plot(ANNEE,predict.glm(glm(cbind(ers$n150,ers$totalnumber)~ers$annee,family=binomial(link=logit)),
				se=T,newdata = year, type='response')$fit,col='black',type='l',cex=0.65,
		lwd=2)

g150<-cbind(ers$n150,ers$totalnumber)
plot(ANNEE,predict.glm(glm(g150~ers$annee,family=binomial(link=logit)),
				se=T,newdata = year, type='response')$fit,col='black',type='l',cex=0.65,
		lwd=2)

plot(ANNEE,predict(glm(~ers$annee,family=binomial),newdata = year, type='link')$fit,col='black',type='l',cex=0.65,
		lwd=2)
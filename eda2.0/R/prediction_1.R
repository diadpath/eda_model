# Prédictions issues du modèle delta-gamma
# avec importation des prédictions dans la table ccm21.resultmodel
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin, Cédric Briand
###############################################################################
source("EDACCM/init.r")
secteur<-select.list(c("France","Basque","Western","Anglian","Crepe"),multiple=FALSE)
source("EDAcommun/prg/outils/effet.R") 
source("EDAcommun/prg/outils/aide_modele.R") 
source("EDAcommun/prg/outils/f_modele2.R") 
source("EDACCM/prediction_functions.R")
library(gam)
library(stringr)
#**********************************************************#
#     Downloading all the necessary data                   #
#**********************************************************#

load(file=paste(datawd,"/dataEDAccm/ccm",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers",secteur,".RData",sep=""))
# result
soussecteur<-select.list(c("Brittany","Rhone","Basque","Anglian","Western"),multiple=FALSE)
if (soussecteur%in%c("Brittany","Rhone")){
ers<-ers[ers$uga==soussecteur,]
secteur<-soussecteur
}
load(file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_md_allmodel.RData",sep=""))
#Gamma Model -density (result)
md0<-print.aic.glm(resultat=result,nb_model=1,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)[1,1]
form_md<-as.formula(str_c("d~",md0))
#Delta Model - presence-absence (result1)
load(file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_mpa_allmodel.RData",sep=""))
mpa0<-print.aic.glm(resultat=result1,nb_model=1,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)[1,1]
form_mpa<-as.formula(str_c("d!=0~",mpa0))

md<-gam(form_md,data=ers[ers$d>0,],family=Gamma(link=log))
mpa<-gam(form_mpa,data=ers,family=binomial())

summary(md)
summary(mpa)

save(md, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"_","md.Rdata"))
save(mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"_","mpa.Rdata"))


################
# PREDICTIONS
################
form_md
ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=2010,month=6)$pred.set,type='response')
form_mpa
ccm$pred_pa<-predict(mpa,fn_pred.set(mpa,ccm,2010,6)$pred.set,type='response')
################
# COURBES DE REPONSE ET DONNEES BIEN IMPRIMEES (voir prediction_functions)
################
# ajuster les mfrow
#mod<-md
#gamchek in source("EDACCM/prediction_functions.R")
require(PresenceAbsence)
gamcheck(density_model=md)
graphics.off()
gamcheck2(mpa,threshold=0.6)	



#**********************************************************#
#     Downloading the data CCM                             #
#**********************************************************#
load(file=paste(datawd,"/dataEDAccm/ccm.RData",sep=""))
ccm<-ccm@data
ccm$distance_source[is.na(ccm$distance_source)]<-0
ccm$relative_distance[is.na(ccm$relative_distance)]<-0
load(file=paste(datawd,"/dataEDAccm/ers_full3.RData",sep=""))

#Variable unimpact
#ccm$p_unimpact<-ccm$p_no_impact+ccm$p_wet  intégrée dans analyse_22
save(ccm, file=str_c(datawd,"/dataEDAccm/predictions/ccmdata2.Rdata"))
save(ers, file=str_c(datawd,"/dataEDAccm/predictions/ers.Rdata"))

#source("EDACCM/analyse_21_data_extraction.R")
source("EDACCM/analyse_22_data_extraction_clc.R")

#mod=mpa174  #mod=mduga102
fn_pred.set<-function(mod,data=ccm,annee=2010){
	the_terms<-labels(terms(mod))
	the_terms<-gsub(pattern="s[(]",replacement="",x=the_terms)
	the_terms<-gsub(pattern="[)]",replacement="",x=the_terms)
	the_terms<-gsub(pattern=" ",replacement="",x=the_terms)
	the_terms<-gsub(pattern="[,][[:digit:]]",replacement="",x=the_terms)
	the_terms<-gsub(pattern="as.factor[(]",replacement="",x=the_terms)  #pour le cas des modèles avec intéraction UGA
	the_terms<-the_terms[the_terms!="annee"]
	pred.set<-data[,the_terms]
	pred.set<-cbind("annee"=annee,pred.set)
	return(pred.set)
}
# pour essai pred.set<-fn_pred.set(md198)
# head(pred.set)

detach("package:mgcv")
library(gam)
library(stringr)
#md198<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
#mpa174<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
#save(md198, file=str_c(datawd,"/dataEDAccm/predictions/md198.Rdata"))
#save(mpa174, file=str_c(datawd,"/dataEDAccm/predictions/mpa174.Rdata"))
#load(file=paste(datawd,"/dataEDAccm/predictions/md198.RData",sep=""))
#load(file=paste(datawd,"/dataEDAccm/predictions/mpa174.RData",sep=""))
#ccm$pred_d<-predict(md198,fn_pred.set(md198,ccm,2005),type='response')
#ccm$pred_pa<-predict(mpa174,fn_pred.set(mpa174,ccm,2005),type='response')

md210<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
mpa219<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())
save(md210, file=str_c(datawd,"/dataEDAccm/predictions/md210.Rdata"))
save(mpa219, file=str_c(datawd,"/dataEDAccm/predictions/mpa219.Rdata"))
load(file=paste(datawd,"/dataEDAccm/predictions/md210.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/predictions/mpa219.RData",sep=""))
md<-md210
mpa<-mpa219

detach("package:gam")
library(mgcv)
md210uga<-gam(d~s(annee,by=as.factor(fUGA),bs="cr")+
				s(elev_mean,bs="cr")+s(distance_sea,bs="cr")+s(p_up_no_impact,bs="cr")+s(p_up_urban,bs="cr")+
				s(cs_nbdams,by=as.factor(fUGA),bs="cr")
		,data=ers[ers$totalnumber>0,],family=Gamma(link=log))
save(md210uga, file=str_c(datawd,"/dataEDAccm/predictions/md210uga.Rdata"))
load(file=paste(datawd,"/dataEDAccm/predictions/md210uga.RData",sep=""))
mpa219uga<-gam(totalnumber!=0~s(annee,by=as.factor(fUGA),bs="cr")+
				s(elev_mean,bs="cr")+s(distance_sea,bs="cr")+s(distance_source,bs="cr")+
				s(cs_nbdams,by=as.factor(fUGA),bs="cr")+
				s(p_up_agricultural,bs="cr")+s(p_up_urban,bs="cr"),data=ers,family=binomial())
save(mpa219uga, file=str_c(datawd,"/dataEDAccm/predictions/mpa219uga.Rdata"))
load(file=paste(datawd,"/dataEDAccm/predictions/mpa219uga.RData",sep=""))
#Fonction fn_pred.set revue pour le model avec interaction UGA ok
md<-md210uga
mpa<-mpa219uga

#md=md210 mpa=mpa219 : Modèle france res_mod_id=1
#md=md210uga mpa=mpa219uga : Modèle france par uga res_mod_id=2
ccm$pred_d<-predict(md,fn_pred.set(md,ccm,2010),type='response')
ccm$pred_pa<-predict(mpa,fn_pred.set(mpa,ccm,2010),type='response')
# ccm21.resultmodel table de résultats des modèles
# ccm21.model_mod table de description des modèles
model_mod<-new("BaseEda",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="model_mod",
		prkey="mod_id")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")

#model_mod<-loaddb(model_mod)
# Pour insérer les données attention de rajouter "'"
model_mod@data<-data.frame("mod_name"="'Francemd210mpa219'",
		"mod_date"="'30/05/2011'",
		"mod_description"="'Modèle France avec md210 et mpa219'",
		"mod_location"="'France'")
insert_into(model_mod,rescolumns)
# ccm21.model_mod table de description des modèles
resultmodel<-new("BaseEda",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="resultmodel",
		prkey="res_id")
rescolumns<-c("res_wso1_id" ,
		"res_riversegmentgid" ,		
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(ccm[,c("wso1_id","gid","pred_d")],"res_mod_id"=1)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

ccm$pred_d_pa<-ccm$pred_d*ccm$pred_pa

#Modèle global france toutes uga confondues
NbYear<-length(min(ers$annee):max(ers$annee)+1)
ModelFrance<-array(0,c(dim(ccm)[1],NbYear))
for(year in min(ers$annee):max(ers$annee)){
	ccm$pred_d<-predict(md,fn_pred.set(md,ccm,year),type='response')
	ccm$pred_pa<-predict(mpa,fn_pred.set(mpa,ccm,year),type='response')
	ccm$pred_d_pa<-ccm$pred_d*ccm$pred_pa
	ModelFrance[,year-min(ers$annee)+1]<-ccm$pred_d_pa
}

ModelFrCCM<-cbind(ccm,ModelFrance)
save(ModelFrCCM,file=paste(datawd,"/dataEDAccm/predictions/ModelFranceCCMmpa219md210.RData",sep=""))

#Model par UGA
mduga102<-gam(d~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log),na=na.gam.replace)
mpauga186<-gam(totalnumber!=0~s(annee,3)+s(UGA1,3)+s(UGA2,3)+s(UGA3,3)+s(UGA4,3)+s(UGA5,3)+s(UGA6,3)+s(UGA9,3)+s(UGA10,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)
modessai<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial(),na=na.gam.replace)
save(mduga102, file=str_c(datawd,"/dataEDAccm/predictions/mduga102.Rdata"))
save(mpauga186, file=str_c(datawd,"/dataEDAccm/predictions/mpauga186.Rdata"))

valpardef<-2008
NbYear<-length(min(ers$annee):max(ers$annee)+1)
ModelFranceUGA<-array(0,c(dim(ccm)[1],NbYear))
for(year in min(ers$annee):max(ers$annee)){
	ccm$UGA1<-ifelse(ccm$uga=="Adour",year,valpardef)
	ccm$UGA2<-ifelse(ccm$uga=="ArtoisPicardie",year,valpardef)
	ccm$UGA3<-ifelse(ccm$uga=="Bretagne",year,valpardef)
	ccm$UGA4<-ifelse(ccm$uga=="Corse",year,valpardef)
	ccm$UGA5<-ifelse(ccm$uga=="Garonne",year,valpardef)
	ccm$UGA6<-ifelse(ccm$uga=="Loire",year,valpardef)
	ccm$UGA9<-ifelse(ccm$uga=="RhoneMediterranee",year,valpardef)
	ccm$UGA10<-ifelse(ccm$uga=="SeineNormandie",year,valpardef)
	ccm$UGA11<-ifelse(ccm$uga%in%c("Meuse","Rhin"),year,valpardef)
	ccm$pred_d<-predict(mduga102,fn_pred.set(mduga102,ccm,year),type='response')
	ccm$pred_pa<-predict(mpauga186,fn_pred.set(mpauga186,ccm,year),type='response')
	ccm$pred_d_pa<-ccm$pred_d*ccm$pred_pa
	ModelFranceUGA[,year-min(ers$annee)+1]<-ccm$pred_d_pa
}
ModelFranceUGAOK<-ModelFranceUGA
save(ModelFranceUGAOK,file=paste(datawd,"/dataEDAccm/predictions/ModelFranceUGA.RData",sep=""))

save(ModelFranceUGAOK,file="D:/CelineJouanin/PREDICTION_MODEL_EDA/ModelFranceUGA2.Rdata")
essai<-load("ModelFranceUGA2.Rdata")

# model to calculate width (in m)
load ("lm6.Rdata")

# calculate the surface of each segment (m2)
ccm$surface=predict.lm(lm6, newdata=ccm)   * ccm$length
rm(lm6)


sum(tapply(ccm$surface,ccm$uga, function(X) sum(X,na.rm=TRUE))/1e6    )



#  results of the model used to predict yellow eel density (ind/100m2)
# based on delta gamma GAM model
load("md198.Rdata")
load("mpa174.Rdata")

res=data.frame( year = 1984:2008, Adour=NA ,ArtoisPicardie=NA, Bretagne=NA, Corse=NA,
		Garonne=NA, Loire=NA, Meuse=NA, Rhin=NA,   RhoneMediterranee=NA, 
		SeineNormandie=NA  )

# prediction
ModelFrance<-array(0,c(dim(ccm)[1],length(res$year)))
ccmExtractMd = fn_pred.set(md198,data=ccm,annee=2005)
ccmExtractMd$cs_nbdams = 0;
ccmExtractMd$p_up_agricultural = 0
ccmExtractMd$p_up_urban = 0
ccmExtractMpa = fn_pred.set(mpa174,data=ccm,annee=2005)
ccmExtractMpa$cs_nbdams=0
ccmExtractMpa$p_unimpact=1
ccmExtractMpa$p_urban =0

for(year in res$year){
	print(year)
	ccmExtractMd$annee=year
	ccmExtractMpa$annee=year
	ccm$pred_d<-predict(md198,ccmExtractMd,type='response')
	ccm$pred_pa<-predict(mpa174,ccmExtractMpa,type='response')
	ccm$pred_d_pa<-ccm$pred_d*ccm$pred_pa
	ModelFrance[,year-min(res$year)+1]<-ccm$pred_d_pa
}            


ModelFrance2=ModelFrance      
# 
load("ModelFranceUGA.Rdata")
head(ModelFranceUGA)  
ModelFrance= ModelFranceUGA  

# graph of eel stock abundance evolution


for (uga in ugaList) {
	sel = ccm$uga==uga & !is.na(ccm$uga)
	
	for (i in (1:length(res$year))){
		res[i,uga]=sum(ModelFrance[sel, i] * ccm[sel,"surface"] /100,  
				na.rm = TRUE  )
	} 
}
res


matplot(res[,'year'], res[, ugaList]/1e6, type='l', 
		xlab='year', ylab='yellow eel stock (10^6 ind)', col = c(1:9), ylim=c(0,2.2))
legend( 1998, 2.2, ugaList, lty = 1:5,col = c(1:9))


plot(res[,'year'], rowSums(res[,ugaList])/1e6, type='l',
		xlab='year', ylab='total yellow eel stock (10^6 ind)')
## model formula used
mpaFormula = as.formula(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+
				s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3))


mdFormula = as.formula( d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)
				+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3))

ers$UGAselect<-rep(NA,dim(ers)[1])
ers$UGAselect[ers$uga=="Adour"&ers$annee>=1994]<-"Adour"
ers$UGAselect[ers$uga=="ArtoisPicardie"&ers$annee>=2005]<-"ArtoisPicardie"
ers$UGAselect[ers$uga=="Bretagne"&ers$annee>=1984]<-"Bretagne"
ers$UGAselect[ers$uga=="Corse"&ers$annee>=2003]<-"Corse"
ers$UGAselect[ers$uga=="Garonne"&ers$annee>=1994]<-"Garonne"
ers$UGAselect[ers$uga=="Loire"&ers$annee>=1994]<-"Loire"
ers$UGAselect[ers$uga=="Meuse"&ers$annee>=2005]<-"Meuse"
ers$UGAselect[ers$uga=="Rhin"&ers$annee>=2005]<-"Rhin"
ers$UGAselect[ers$uga=="RhoneMediterranee"&ers$annee>=1995]<-"RhoneMediterranee"
ers$UGAselect[ers$uga=="SeineNormandie"&ers$annee>=1988]<-"SeineNormandie"

summary(as.factor(ers$UGAselect))

ugaList = levels(as.factor(ers$UGAselect))
#remove Meuse et Rhin
ugaList= ugaList[c(1:6,9:10)] 

## response curve   for presence absence
graphics.off()
for (i in 1:length(ugaList)) {
	mpa=gam(mpaFormula,
			data=ers, subset=UGAselect==ugaList[i],
			family=binomial())
	
	x11()
	par(mfrow=c(2,3))
	plot(mpa, se=FALSE, main=NULL)
	title(main=ugaList[i],outer=TRUE,line=-2)
	
}
mpa=gam(mpaFormula,
		data=ers,family=binomial())

x11()
par(mfrow=c(2,3))
plot(mpa, se=TRUE, main="France")

## response curve   for density
for (i in 1:length(ugaList)) {
	md<-gam(mdFormula,
			data=ers[ers$totalnumber>0,], subset=UGAselect==ugaList[i],
			family=Gamma(link=log))
	
	x11()
	par(mfrow=c(2,3))
	plot(md, se=TRUE, main=NULL)
	title(main=ugaList[i],outer=TRUE,line=-2)
	
}
md<-gam(mdFormula,
		data=ers[ers$totalnumber>0,], 
		family=Gamma(link=log))

x11()
par(mfrow=c(2,3))
plot(md, se=TRUE, main="France")


fn_pred.set<-function(mod,data=ccm,annee=2005){
	the_terms<-labels(terms(mod))
	the_terms<-gsub(pattern="s[(]",replacement="",x=the_terms)
	the_terms<-gsub(pattern="[)]",replacement="",x=the_terms)
	the_terms<-gsub(pattern=" ",replacement="",x=the_terms)
	the_terms<-gsub(pattern="[,][[:digit:]]",replacement="",x=the_terms)	
	the_terms<-the_terms[the_terms!="annee"]
	pred.set<-data[,the_terms]
	pred.set<-cbind("annee"=annee,pred.set)
	return(pred.set)
}
load(file=paste(datawd,"/dataEDAccm/predictions/mpa174.RData",sep=""))

#Sélectionner les tronçons de la CCM où les prédictes des présence/absence sont >=0.5
load(file=paste(datawd,"/dataEDAccm/predictions/ModelFrance.RData",sep=""))
ModelFrance

#Courbes de réponse combinées
#Création de la fonction f_ccmdata pour obtenir une table dataccm pour les prédicions pour chaque UGA
#Permet de créer une data frame avec les valeurs moyennes pour chaque variable si on prend l'année de 1984:2008
#et pour une année donnée, une variable choisie continue, la moyenne pour chaque autre variable
#selectionne année soit année de 1984:2005 soit valpardef<-2008

extract<-c("uga","elev_mean","distance_sea","cs_nbdams","p_agricultural","p_up_agricultural","p_urban","p_up_urban","p_unimpact","p_up_no_impact")
extract<-function(mod){
	the_terms<-labels(terms(mod))
	the_terms<-gsub(pattern="s[(]",replacement="",x=the_terms)
	the_terms<-gsub(pattern="[)]",replacement="",x=the_terms)
	the_terms<-gsub(pattern=" ",replacement="",x=the_terms)
	the_terms<-gsub(pattern="[,][[:digit:]]",replacement="",x=the_terms)
	the_terms<-gsub(pattern="as.factor[(]",replacement="",x=the_terms)  #pour le cas des modèles avec intéraction UGA
	the_terms<-the_terms[the_terms!="annee"]
}
#Variable<-"elev_mean"  #elev_mean, 3 distance_sea, 4 cs_nbdams,... voir dans extract
#annee<-2005
#annee<-1984:2008
#UGA="Loire"
#dimseq<-25
#Variable<-"p_urban"
f_ccmdata<-function(annee,UGA,Variable=2,dimseq=NULL){
	ccmextr<-ccm[ModelFrance[,annee-1984+1]>=0.5,extract]
	rdim<-length(min(annee):max(annee))  #pour connaitre la dimension de la dataframe
	if(rdim==1){  #pour une année unique fixé
		annee<-rep(annee,dimseq)    #dimseq en paramètre dans la fonction utile je pense pour sortir les graphiques qui vont bien 
		dimdata<-1:dimseq         #dimseq est utilisé dans la fonction "seq"
	}else{
		annee<-annee  #pour une série chronologique 1984:2008
		dimdata<-1:rdim  #nb d'année dans la série
	}
	dataccm<-data.frame(dim=dimdata,annee=annee,uga=NA,elev_mean=NA,distance_sea=NA,cs_nbdams=NA,p_agricultural=NA,p_up_agricultural=NA,p_urban=NA,p_up_urban=NA,p_unimpact=NA)
	if(rdim>1){  #série chronologique
		dataccm$elev_mean<-rep(mean(ccmextr$elev_mean[ccmextr$uga==UGA],na.rm=TRUE),rdim)  #répete rdim fois la moyenne pour chaque variable
		dataccm$alt_gradie<-rep(mean(ccmextr$alt_gradie[ccmextr$uga==UGA],na.rm=TRUE),rdim)
		dataccm$temp_mean<-rep(mean(ccmextr$temp_mean[ccmextr$uga==UGA],na.rm=TRUE),rdim)
		dataccm$distance_sea<-rep(mean(ccmextr$distance_sea[ccmextr$uga==UGA],na.rm=TRUE),rdim)
		dataccm$relative_distance<-rep(mean(ccmextr$relative_distance[ccmextr$uga==UGA],na.rm=TRUE),rdim)
		dataccm$cs_nbdams<-rep(mean(ccmextr$cs_nbdams[ccmextr$uga==UGA],na.rm=TRUE),rdim)
		dataccm$p_urban<-rep(mean(ccmextr$p_urban[ccmextr$uga==UGA],na.rm=TRUE),rdim)
		dataccm$p_up_urban<-rep(mean(ccmextr$p_up_urban[ccmextr$uga==UGA],na.rm=TRUE),rdim)
		dataccm$p_agricultural<-rep(mean(ccmextr$p_agricultural[ccmextr$uga==UGA],na.rm=TRUE),rdim)
		dataccm$p_up_agricultural<-rep(mean(ccmextr$p_up_agricultural[ccmextr$uga==UGA],na.rm=TRUE),rdim)
		dataccm$p_unimpact<-rep(mean(ccmextr$p_unimpact[ccmextr$uga==UGA],na.rm=TRUE),rdim)
		dataccm$p_up_no_impact<-rep(mean(ccmextr$p_up_no_impact[ccmextr$uga==UGA],na.rm=TRUE),rdim)
		dataccm$uga<-rep(UGA,rdim)
	}
	if(rdim==1){ #année unique
		Varia<-1:dim(ccmextr)[2]
		for(i in c(which(c(Varia!=which(extract==Variable)&Varia!=1)))){
	    dataccm[,i+2]<-rep(mean(ccmextr[ccmextr$uga==UGA,i],na.rm=TRUE),dimseq)
		}
		dataccm$uga<-rep(UGA,dimseq)
		dataccm[,which(extract==Variable)+2]<-seq(min(ccmextr[ccmextr$uga==UGA,Variable],na.rm=T),max(ccmextr[ccmextr$uga==UGA,Variable],na.rm=T),length.out=dimseq)
	}
return(dataccm)
}

ugaList<-levels(as.factor(ers$uga))[c(1:6,9:10)] 
#remove Meuse et Rhin

md<-md210
mpa<-mpa219
for (i in ugaList) {  #uga
	for(j in extract[-1]){  #variables
dataccm<-f_ccmdata(annee=2008,UGA=i,Variable=j,dimseq=25)
#md198<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
#mpa174<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
dataccm$pred_d<-predict.gam(md,fn_pred.set(md,dataccm,2008),type='response')
dataccm$pred_pa<-predict(mpa,fn_pred.set(mpa,dataccm,2008),type='response')
dataccm$pred_d_pa<-dataccm$pred_d*dataccm$pred_pa
print(dataccm)
x11()
plot(pred_d~dataccm[,j],type="l",ylim=c(min(pred_d),max(pred_d)),data=dataccm,las=1,axes=FALSE,col="blue",main=paste(i,j,sep="\n"),ylab="")
axis(1)
axis(2,las=1,cex.axis=0.65,col="blue",col.axis="blue",hadj=0.5,line=2)
par(new=T)
plot(pred_pa~dataccm[,j],col="green",type="l",ylim=c(min(pred_pa),max(pred_pa)),data=dataccm,las=1,axes=F,ylab="")
axis(2,las=1,cex.axis=0.65,col="green",col.axis="green",hadj=0.65)
par(new=T)
plot(pred_d_pa~dataccm[,j],col="red",type="l",ylim=c(min(pred_d_pa),max(pred_d_pa)),data=dataccm,las=1,axes=F,ylab="")
axis(4,las=1,cex.axis=0.65,col="red",col.axis="red")
legend("topright",c("pred_d","pred_pa","pred_d_pa"),lty=c(1,1,1),col=c("blue","green","red"),bty="n",merge=T,cex=0.7)
}
}
#se.fit=TRUE

table(apply(ers[,c("p_urban","p_agricultural","p_no_impact","p_wet")],1,sum))
apply(head(ers[,c("p_up_urban","p_up_agricultural","p_up_no_impact")]),1,sum)
table(apply(ers[,c("p_up_urban","p_up_agricultural","p_up_no_impact")],1,sum))
apply(ers[,c("p_art_11_13","p_art_14","p_arable_21","p_permcrop_22","p_pasture_23","p_hetagr_24","p_forest_31","p_natural_32_33","p_wetlands_4","p_inwat_51")],1,sum)
table(apply(ccm[,c("p_art_11_13","p_art_14","p_arable_21","p_permcrop_22","p_pasture_23","p_hetagr_24","p_forest_31","p_natural_32_33","p_wetlands_4","p_inwat_51")],1,sum))
ers<-ersini
ndata<-dim(ers)[1]
Sp<-rep(0,ndata)
for(i in 1:ndata){
Sp[i]<-sum(ers$p_urban[i],ers$p_agricultural[i],ers$p_no_impact[i],ers$p_wet[i])
}
ers$Sp<-Sp


ndata<-dim(ccm)[1]
Sp<-rep(0,ndata)
for(i in 1:ndata){
	Sp[i]<-sum(ccm$p_urban[i],ccm$p_agricultural[i],ccm$p_no_impact[i],ccm$p_wet[i])
}
ccm$Sp<-Sp
Suivi<-tapply(ers[,c("p_urban","p_agricultural","p_no_impact","p_wet")],ers$gid)
Suivi<-data.frame(gid=row.names(Suivi),Suivi=Suivi)
ersB<-merge(ers,Suivi,all.x=T)

ccmB<-ccm[ccm$uga=="Bretagne",]
dim(ccmB)

ccmB<-ccm[ccm$uga%in%"Bretagne",]
dim(ccmB)


ndata<-dim(ccm)[1]
Sclc<-rep(0,ndata)
for(i in 1:ndata){
	Sclc[i]<-sum(ccm[i,c("art_11_13","art_14","arable_21","permcrop_22","pasture_23","hetagr_24","forest_31","natural_32_33","wetlands_4","inwat_51","marwat_52")])
}
ccm$Sclc<-Sclc
sum(ccm[,c("art_11_13","art_14","arable_21","permcrop_22",,"pasture_23","hetagr_24","forest_31","natural_32_33","wetlands_4","inwat_51","marwat_52")],1,sum)
ccm[ccm$diffsurf<0.95&ccm$uga%in%"Bretagne",c("wso1_id","Sclc","catchment_area","diffsurf","area","Sp")]

x11()
par(mfrow=c(4,3)) 
sapply(ugaList, 
		function(x) plot(elev_mean~I((cum_len_sea+shape_leng/2)/1000) , 
		data=ccm, subset=(uga %in% x), main =x,
		xlim=c(0,10), ylim=c(0,100),
		pch=20) )


# Prediction_1_dbeel.R 
# Prédictions issues du modèle delta-gamma
# avec importation des prédictions dans la table ccm21.resultmodel
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin, Cédric Briand
###############################################################################
source("EDACCM/init.r")
secteur<-select.list(c("France","Adour","Artois-Picardie","Bretagne","Corse","Garonne","Loire","Meuse","Rhin","Rhone-Mediterranee","Seine-Normandie"),multiple=FALSE)
source("EDAcommun/prg/outils/effet.R") 
source("EDAcommun/prg/outils/aide_modele.R") 
source("EDAcommun/prg/outils/f_modele2.R") 
source("EDARHT/prediction_functions.R")
library(gam)
library(stringr)
library(ggplot2)
library(car)


#**********************************************************#
#     Downloading all the necessary data                   #
#**********************************************************#

load(file=paste(datawd,"/dataEDArht/rht_",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDArht/ers_",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDArht/ers_full_",secteur,".RData",sep=""))
rht<-analyse_cl_dsea(rht)
ers<-analyse_cl_dsea(ers)

ers<-ers[!ers$st_id%in%c("05331142","04290066",'06380208','06840051'),]
ers<-ers[!ers$id_drain=="300036",]

#ersdata=2 pour données dans ERS  -ersdata=2 pas dans ERS 
rht$ersdata[rht$id_drain%in%ers$id_drain]<-2
rht$ersdata[is.na(rht$ersdata)]<-1

#Gamma Model -density (result)
load(file=paste(datawd,"/dataEDArht/predictions/",secteur,"_md_allmodel12.RData",sep=""))
#load(file=paste(datawd,"/dataEDArht/predictions/",secteur,"_md_allmodeljanv.RData",sep=""))
#load(file=paste(datawd,"/dataEDArht/predictions/",secteur,"_md_allmodel12_prospection.RData",sep=""))
md0<-print.aic.glm(resultat=result,nb_model=5,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)[1,1]

form_md<-as.formula(str_c("d~",md0))
md<-gam(form_md,data=ers[ers$d>0,],family=Gamma(link=log))
AIC(md)
save(form_md, file=str_c(datawd,"/dataEDArht/predictions/",secteur,"_form_md.Rdata"))
load(file=str_c(datawd,"/dataEDArht/predictions/",secteur,"_form_md.Rdata"))
save(md, file=str_c(datawd,"/dataEDArht/predictions/",secteur,"_md.Rdata"))
load(file=str_c(datawd,"/dataEDArht/predictions/",secteur,"_md.Rdata"))

#Delta Model - presence-absence (result1)
load(file=paste(datawd,"/dataEDArht/predictions/",secteur,"_mpa_allmodel12.RData",sep=""))
#load(file=paste(datawd,"/dataEDArht/predictions/",secteur,"_mpa_allmodeljanv.RData",sep=""))
#load(file=paste(datawd,"/dataEDArht/predictions/",secteur,"_mpa_allmodel12_prospection.RData",sep=""))

mpa0<-print.aic.glm(resultat=result1,nb_model=5,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)[1,1]

form_mpa<-as.formula(str_c("d!=0~",mpa0))
mpa<-gam(form_mpa,data=ers,family=binomial())

save(form_mpa, file=str_c(datawd,"/dataEDArht/predictions/",secteur,"_form_mpa.Rdata"))
load(file=str_c(datawd,"/dataEDArht/predictions/",secteur,"_form_mpa.Rdata"))
save(mpa, file=str_c(datawd,"/dataEDArht/predictions/",secteur,"_mpa.Rdata"))
load(file=str_c(datawd,"/dataEDArht/predictions/",secteur,"_mpa.Rdata"))

#load(file=str_c(datawd,"/dataEDArht/predictions/",secteur,"md.Rdata"))
#load( file=str_c(datawd,"/dataEDArht/predictions/",secteur,"mpa.Rdata"))
#10 meilleurs modèles
#Delta model -Presence-absence
print.aic.glm(resultat=result1,nb_model=5,delta.aic=20000,kappa=FALSE,nb_digit_aic=1)
#Gamma model -Density
print.aic.glm(resultat=result,nb_model=5,delta.aic=20000,kappa=FALSE,nb_digit_aic=1)


#Surface en eau
largeur<-read.table(file=str_c(datawd,"/dataEDArht/RHT_export.txt"), header = TRUE, sep = ";")
ers$largeur<-largeur[match(ers$id_drain,largeur$id_drain),"L"]
ers$largeur[is.na(ers$largeur)]<-exp(2.122-0.076*sqrt(ers$slope[is.na(ers$largeur)]))*ers$module[is.na(ers$largeur)]^0.475
ers$largeur[is.na(ers$largeur)]<-median(ers$largeur,na.rm=T)
ers$riverarea<-ers$largeur*ers$length
ers$riverareakm<-ers$riverarea/10^6  #km

rht$largeur<-largeur[match(rht$id_drain,largeur$id_drain),"L"]
rht$largeur[is.na(rht$largeur)]<-exp(2.122-0.076*sqrt(rht$slope[is.na(rht$largeur)]))*rht$module[is.na(rht$largeur)]^0.475
rht$largeur[is.na(rht$largeur)]<-median(rht$largeur,na.rm=T)
rht$riverarea<-rht$largeur*rht$length
rht$riverareakm<-rht$riverarea/10^6  #km

#Modèle de présence-absence la variable ef_wetted_area est fixée à 600 m² (mediane)
summary(ers$ef_wetted_area[!duplicated(ers$st_id)])
rht$ef_wetted_area<-600  #m²
################
# PREDICTIONS
################
#Prediction for Basque, Brittany, Rhone, Western
if(secteur%in%c("France")){
	rht<-rht[!rht$uga%in%c("foreign"),]
	#rht<-rht[!rht$uga%in%c("Meuse"),]
	rht<-rht[!is.na(rht$tjuil_moy),]
	rht<-rht[!is.na(rht$up_catchment_area),]
	rht<-rht[!is.na(rht$p_up_no_impact),]
	rht<-rht[!is.na(rht$cs_nbdams),]
	# rht$cs_nbdams<-0 # cedric 2013
	rht<-rht[!is.na(rht$distance_sea),]
	rht<-rht[!is.na(rht$distance_source),]
	rht<-rht[!is.na(rht$p_agricultural),]
	rht<-rht[!is.na(rht$p_urban),]
	rht<-rht[!is.na(rht$p_up_urban),]
	rht<-rht[!is.na(rht$elev_mean),]
	#	ers$annee<-as.factor(ers$annee)
#	ers$month<-as.factor(ers$month)
#	rht$uga<-as.factor(rht$uga)
#	ers$uga<-as.factor(ers$uga)
#	rht$facade<-as.factor(rht$facade)
#	ers$facade<-as.factor(ers$facade)
#	levels(ers$annee) <-md$xlevels$"as.factor(annee)" 
#	levels(ers$uga) <-md$xlevels$"as.factor(uga)"
#	levels(ers$annee) <-mpa$xlevels$"as.factor(annee)" 
#	levels(ers$uga) <-mpa$xlevels$"as.factor(uga)" 
	
	
	form_md
	rht$pred_d<-predict(md,fn_pred.set(mod=md,data=rht,annee=2009,month=9)$pred.set,type='response')
	form_mpa
	rht$pred_mpa<-predict(mpa,fn_pred.set(mpa,rht,2009,9)$pred.set,type='response')
	rht$mdxmpa<-rht$pred_d*rht$pred_mpa
	rht$abondance<-rht$mdxmpa/100*rht$riverarea
	 # cedric 2013
	# rht$pred<-rht$abondance
	# save(rht,file=paste(datawd,"/dataEDArht/rht_",secteur,"pred_ss_barrage.RData",sep=""))
	#ers<-ers[!ers$uga%in%c("Meuse"),]
	ers$pred_d<-predict(md,fn_pred.set(mod=md,data=ers,annee=2009,month=9)$pred.set,type='response')
	form_mpa
	ers$pred_mpa<-predict(mpa,fn_pred.set(mpa,ers,2009,9)$pred.set,type='response')
	ers$mdxmpa<-ers$pred_d*ers$pred_mpa
	ers$abondance<-ers$mdxmpa/100*ers$riverarea
}

# ci dessous choisir non pour ne pas écrire dans la base

rht$d075[rht$cs_nbdams<=75]<-1
rht$d075[rht$cs_nbdams>75]<-2

ers$d075[ers$cs_nbdams<=75]<-1
ers$d075[ers$cs_nbdams>75]<-2
tapply(ers$abondance,ers$d075,sum)
tapply(rht$abondance,rht$d075,sum)


#/////////////////////////////////////////////////////////////////////////////#
#Prédiction du modèle pour chaque année
#Modèle global par secteur
# récupérer les largeurs de cours d'eau avant !!!!

years<-min(ers$annee):max(ers$annee)
NbYear<-length(years)
ModelYear<-array(0,c(dim(rht)[1],NbYear))
ModelYearS<-array(0,c(dim(rht)[1],NbYear))


for(i in 1:NbYear){
	year<-years[i]
	rht$pred_d<-predict(md,fn_pred.set(mod=md,data=rht,annee=year,month=9)$pred.set,type='response')
	rht$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=rht,annee=year,month=9)$pred.set,type='response')
	rht$pred_d_pa<-rht$pred_d*rht$pred_pa
	ModelYear[,i]<-rht$pred_d_pa
	ModelYearS[,i]<-rht$pred_d_pa/100*rht$riverarea
}

save(ModelYear,file=paste(datawd,"/dataEDArht/predictions/ModelYear",secteur,".RData",sep=""))
save(ModelYearS,file=paste(datawd,"/dataEDArht/predictions/ModelYearS",secteur,".RData",sep=""))

load(file=paste(datawd,"/dataEDArht/predictions/ModelYear",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDArht/predictions/ModelYearS",secteur,".RData",sep=""))

ModelYearRHT<-cbind(rht,ModelYear)
save(ModelYearRHT,file=paste(datawd,"/dataEDArht/predictions/ModelYearRHT",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDArht/predictions/ModelYearRHT",secteur,".RData",sep=""))

ModelYearRHTS<-cbind(rht,ModelYearS)
save(ModelYearRHTS,file=paste(datawd,"/dataEDArht/predictions/ModelYearRHTS",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDArht/predictions/ModelYearRHTS",secteur,".RData",sep=""))

#Pour le mois
months<-min(ers$month):max(ers$month)
NbMonth<-length(months)
ModelMonthS<-array(0,c(dim(rht)[1],NbMonth))
ModelMonth<-array(0,c(dim(rht)[1],NbMonth))

for(i in 1:NbMonth){
	months<-min(ers$month):max(ers$month)
	months<-months[i]
	rht$pred_d<-predict(md,fn_pred.set(mod=md,data=rht,annee=2009,month=months)$pred.set,type='response')
	rht$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=rht,annee=2009,month=months)$pred.set,type='response')
	rht$pred_d_pa<-rht$pred_d*rht$pred_pa
	ModelMonth[,i]<-rht$pred_d_pa
	ModelMonthS[,i]<-rht$pred_d_pa*rht$riverarea
}
save(ModelMonth,file=paste(datawd,"/dataEDArht/predictions/ModelMonth2009",secteur,".RData",sep=""))
ModelMonthRHT<-cbind(rht,ModelMonth)
save(ModelMonthRHT,file=paste(datawd,"/dataEDArht/predictions/ModelMonth2009RHT",secteur,".RData",sep=""))

#Surface en eau totale UGA en km²
ugaList<-levels(as.factor(rht$uga))
for(UGA in ugaList){
	print(c(UGA,sum(ModelYearRHTS$riverarea[ModelYearRHTS$uga%in%UGA],na.rm=T)/10^6))
}
#Surface en eau France en km²
sum(ModelYearRHTS$riverarea,na.rm=T)/10^6

#Nombre moyen (densité) d'anguilles jaunes par 100m²
ugaList<-levels(as.factor(rht$uga))
for(UGA in ugaList){
	Nyellow100<-round(100*colSums(ModelYearS[ModelYearRHTS$uga%in%UGA,],na.rm=T)[c((dim(ModelYearS)[2]-3):(dim(ModelYearS)[2]))]/sum(ModelYearRHTS$riverarea[ModelYearRHTS$uga%in%UGA],na.rm=T),3)
	print(c(UGA,Nyellow100))
}

years<-min(ers$annee):max(ers$annee)
NbYear<-length(years)
Nyellow100<-array(0,c(length(ugaList)+1,NbYear),dimnames=list(c(ugaList,"France"),years))
for(UGA in ugaList){
	Nuga<-1:length(ugaList)
	i<-Nuga[ugaList%in%UGA]
Nyellow100[i,]<-round(100*colSums(ModelYearS[ModelYearRHTS$uga%in%UGA,],na.rm=T)/sum(ModelYearRHTS$riverarea[ModelYearRHTS$uga%in%UGA],na.rm=T),3)
}

#Nombre moyen d'anguilles argentées par 100m²
for(UGA in ugaList){
	Nsilver100<-round(100*0.05*colSums(ModelYearS[ModelYearRHTS$uga%in%UGA,],na.rm=T)[c((dim(ModelYearS)[2]-3):(dim(ModelYearS)[2]))]/sum(ModelYearRHTS$riverarea[ModelYearRHTS$uga%in%UGA],na.rm=T),3)
	print(c(UGA,Nsilver100))
}

Nsilver100<-array(0,c(length(ugaList)+1,NbYear),dimnames=list(c(ugaList,"France"),years))
for(UGA in ugaList){
	Nuga<-1:length(ugaList)
	i<-Nuga[ugaList%in%UGA]
	Nsilver100[i,]<-round(100*0.05*colSums(ModelYearS[ModelYearRHTS$uga%in%UGA,],na.rm=T)/sum(ModelYearRHTS$riverarea[ModelYearRHTS$uga%in%UGA],na.rm=T),3)
}

#France
Nyellow100[length(ugaList)+1,]<-round(100*colSums(ModelYearS,na.rm=T)/sum(ModelYearRHTS$riverarea,na.rm=T),3)
Nsilver100[length(ugaList)+1,]<-round(100*0.05*colSums(ModelYearS,na.rm=T)/sum(ModelYearRHTS$riverarea,na.rm=T),3)
write.table(Nsilver100,file=paste(datawd,"/dataEDArht/predictions/Nsilver100",secteur,".xls",sep=""),sep=",",row.names=T,col.names=T)
write.table(Nyellow100,file=paste(datawd,"/dataEDArht/predictions/Nyellow100",secteur,".xls",sep=""),sep=",",row.names=T)

PlotYS<-function(data,nom){
	x11(100,50);par(mar=c(3.2,4.5,1,1))
	col1<-c("coral","darkgray","darkgreen","blue","cyan","green","orange","black","pink","darkmagenta","red")
	matplot(t(data),type='l',axes=F,frame=T,ylab="",lty=1,
		col=col1)
	axis(1,1:NbYear,dimnames(data)[[2]],las=2)
	axis(2,las=2)
	title(ylab=iconv(nom,"UTF8"))
	legend("topright", dimnames(data)[[1]], lty=1, cex=0.8, col=col1)
}

PlotYS(Nyellow100,nom="Nb ang jaunes/100m²")
PlotYS(Nsilver100,nom="Nb ang argentées/100m²")



#Nyellow Nombre total d'anguilles jaunes
Nyellow<-array(0,c(length(ugaList)+1,NbYear),dimnames=list(c(ugaList,"France"),years))
for(UGA in ugaList){
	Nuga<-1:length(ugaList)
	i<-Nuga[ugaList%in%UGA]
	Nyellow[i,]<-round(colSums(ModelYearS[ModelYearRHTS$uga%in%UGA,],na.rm=T))
}
Nyellow[length(ugaList)+1,]<-round(colSums(ModelYearS,na.rm=T))

#Nsilver Nombre total d'anguilles argentées
Nsilver<-array(0,c(length(ugaList)+1,NbYear),dimnames=list(c(ugaList,"France"),years))
for(UGA in ugaList){
	Nuga<-1:length(ugaList)
	i<-Nuga[ugaList%in%UGA]
	Nsilver[i,]<-round(0.05*colSums(ModelYearS[ModelYearRHTS$uga%in%UGA,],na.rm=T))
}
Nsilver[length(ugaList)+1,]<-round(0.05*colSums(ModelYearS,na.rm=T))

write.table(Nsilver,file=paste(datawd,"/dataEDArht/predictions/Nsilver",secteur,".xls",sep=""),sep=",",row.names=T)
write.table(Nyellow,file=paste(datawd,"/dataEDArht/predictions/Nyellow",secteur,".xls",sep=""),sep=",",row.names=T)

PlotYS(Nyellow,nom="Nb total ang jaunes")
PlotYS(Nsilver,nom="Nb total ang argentées")

#Séries chronologiques Mortalité anthropiques
Yan<-read.table(file=paste(datawd,"/dataEDArht/Mortalite.csv",sep=""),sep=";",h=TRUE)
lmYan<-lm(Yyellow_silver_t~Yglass_t,data=Yan)
Yan$Yyellow_silver_t[Yan$annee>2007]<-round(Yan$Yglass_t[Yan$annee>2007]*lmYan[[1]][2]+lmYan[[1]][1])

#Parametres <- edit(as.data.frame(NULL))
load(file=paste(datawd,"/dataEDArht/Parametres.RData",sep=""))
Param<- edit(as.data.frame(Param))
save(Param,file=paste(datawd,"/dataEDArht/Parametres.RData",sep=""))

Param<-Param[1,c("Wglass","Wyellow","Wsilver","Lifespan","Lyellow")]
#.................................
#     Bcurrent par UGA pour 2006 à 2009
#for(UGA in ugaList){
#	Bcurrent<-round(colSums(ModelYearS[ModelYearRHTS$uga%in%UGA,])[c((dim(ModelYearS)[2]-3):(dim(ModelYearS)[2]))]*0.05*Param$Wsilver[Param$UGA%in%UGA]-Param$Ysilver[Param$UGA%in%UGA])
#	print(c(UGA,Bcurrent))
#}

#Bcurrent France
Wsilver<-0.8
Bcurrent<-array(0,c(NbYear,3),dimnames=list(years,c("DeltaGammaS","DeltaGammaSpwsilver","Bcurrent")))
	Bcurrent[,"DeltaGammaS"]<-round(colSums(ModelYearS))
	Bcurrent[,"DeltaGammaSpwsilver"]<-round(colSums(ModelYearS)*0.05*Wsilver)
	Bcurrent[,"Bcurrent"]<-Bcurrent[,"DeltaGammaSpwsilver"]-Yan$Yyellow_silver_t[Yan$annee%in%as.numeric(row.names(Bcurrent))]*10^3 #pas les mortalités anthropiques
write.table(Bcurrent,file=paste(datawd,"/dataEDArht/predictions/Bcurrent",secteur,".xls",sep=""),sep=",",row.names=T)
	
	
#.................................
#     Bcurrent par UGA pour l'ensemble de la période 1984-2009
NbUGA<-length(levels(as.factor(rht$uga)))
years<-min(ers$annee):max(ers$annee)
NbYear<-length(years)
BcurrentUGA<-array(0,c(NbUGA,NbYear))
Nb<-1:NbUGA
for(j in 1:NbUGA){
	for(i in 1:NbYear)
 BcurrentUGA[j,i]<-round(sum(ModelYearS[ModelYearRHTS$uga%in%ugaList[j],i])*0.05*Param$Wsilver[Param$UGA%in%ugaList[j]]-Param$Ysilver[Param$UGA%in%ugaList[j]])
}
#Bcurrent France pour l'ensemble de la période 1984-2009
Bcurrent<-colSums(Bcurrent)
#Graphique pour Bcurrent
x11(width=7.5,height=5);
par(mar=c(2.5,4.8,1,1))
plot(Bcurrent,col="blue",type="l",xaxt="n",las=2,lwd=2)
points(Bcurrent,type="p",las=1,cex=0.8,pch="+",col="darkblue")
axis(1, at=1:dim(ModelYearS)[2],labels = as.character(min(ers$annee):max(ers$annee),cex.lab=0.65))


#.....................................#
#               Bbest
years<-min(ers$annee):max(ers$annee)
NbYear<-length(years)

rht0<-rht
model_var_md<-fn_pred.set(mod=md,data=rht0)$the_terms
model_var_mpa<-fn_pred.set(mod=mpa,data=rht0)$the_terms
model_var<-unique(c(model_var_md,model_var_mpa))
fnsetdefault<-function(var,default,dmv){
	if (var%in%colnames(dmv)) dmv[,var]<-default
	dmv
}
	rht0<-fnsetdefault("cs_nbdams",0,rht0)
	rht0<-fnsetdefault("p_up_agricultural",0,rht0) #
	rht0<-fnsetdefault("p_up_urban",0.3,rht0)	
	rht0<-fnsetdefault("p_up_no_impact",1,rht0) #
	rht0<-fnsetdefault("p_agricultural",0,rht0)
	rht0<-fnsetdefault("p_urban",0.4,rht0)	
	rht0<-fnsetdefault("p_no_impact",1,rht0)

ModelYear0S<-array(0,c(dim(rht0)[1],NbYear))

for(i in 1:length(years)){
	year<-years[i]
	rht0$pred_d<-predict(md,fn_pred.set(mod=md,data=rht0,annee=year)$pred.set,type='response')
	rht0$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=rht0,annee=year)$pred.set,type='response')
	rht0$pred_d_pa<-rht0$pred_d*rht0$pred_pa
	ModelYear0S[,i]<-rht0$pred_d_pa/100*rht$riverarea
}
ModelYearRHT0S<-cbind(rht,ModelYear0S)
save(ModelYearRHT0S,file=paste(datawd,"/dataEDArht/predictions/ModelYearRHT0S",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDArht/predictions/ModelYearRHT0S",secteur,".RData",sep=""))

year<-years[i]
rht0$pred_d<-predict(md,fn_pred.set(mod=md,data=rht0,annee=year)$pred.set,type='response')
rht0$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=rht0,annee=year)$pred.set,type='response')
rht0$pred_d_pa<-rht0$pred_d*rht0$pred_pa
rht0$pred_abondance<-rht0$pred_d_pa/100*rht0$riverarea

#Bbest pour 2006 à 2009
#Param$Yglass[Param$UGA%in%UGA]/Param$Wglass[Param$UGA%in%UGA]*exp(-M*Param$Lifespan[Param$UGA%in%UGA])
#for(UGA in ugaList){
#	Bbest<-round(colSums(ModelYear0S[ModelYearRHT0S$uga%in%UGA,],na.rm=T)[c((dim(ModelYear0S)[2]-3):(dim(ModelYear0S)[2]))]*0.05*Param$Wsilver[Param$UGA%in%UGA]+
#		Param$Yglass[Param$UGA%in%UGA]*(Param$Wsilver[Param$UGA%in%UGA]/Param$Wglass[Param$UGA%in%UGA])*0.2*exp(-M*Param$Lifespan[Param$UGA%in%UGA])+
#		Param$Yyellow[Param$UGA%in%UGA]*(Param$Wsilver[Param$UGA%in%UGA]/Param$Wyellow[Param$UGA%in%UGA])*exp(-M*(Param$Lifespan[Param$UGA%in%UGA]-Param$Lyellow[Param$UGA%in%UGA])))
#	print(c(UGA,Bbest))
#}
M<-0.1386
Wsilver<-0.8
Wyellow<-0.125
Wglass<-0.00033
Lifespan<-12
Lyellow<-6

Bbest<-array(0,c(NbYear,3),dimnames=list(years,c("DeltaGammaS","DeltaGammaSpwsilver","Bbest")))
Bbest[,"DeltaGammaS"]<-round(colSums(ModelYear0S))
Bbest[,"DeltaGammaSpwsilver"]<-round(colSums(ModelYear0S)*0.05*Wsilver)
Bbest[,"Bbest"]<-round(Bbest[,"DeltaGammaSpwsilver"]+
		Yan$Yglass_t[Yan$annee%in%c(as.numeric(row.names(Bbest))-Lifespan)]*10^3*(Wsilver/Wglass)*0.2*exp(-M*Lifespan)+
		Yan$Yyellow_silver_t[Yan$annee%in%c(as.numeric(row.names(Bbest))-Lifespan+Lyellow)]*10^3*(Wsilver/Wyellow)*exp(-M*(Lifespan-Lyellow)))
write.table(Bbest,file=paste(datawd,"/dataEDArht/predictions/Bbest",secteur,".xls",sep=""),sep=",",row.names=T)

Bbest<-round(colSums(ModelYear0S,na.rm=T)*0.05*Wsilver+
		Yglass*(Wsilver/Wglass)*0.2*exp(-M*Lifespan)+
		Yyellow*(Wsilver/Wyellow)*exp(-M*(Lifespan-Lyellow)))
	
Result<-as.data.frame(cbind(years,colSums(ModelYearS,na.rm=T),colSums(ModelYear0S,na.rm=T)))
colnames(Result)<-c("years","ModelYearS","ModelYear0S")
write.table(Result,file=paste(datawd,"/dataEDArht/predictions/Result",secteur,".txt",sep=""))
#.....................................#
#Bpristine
for(UGA in ugaList){
	Bbest<-round(colSums(ModelYear0S[ModelYearRHT0S$uga%in%UGA,],na.rm=T)*0.05*Param$Wsilver[Param$UGA%in%UGA]+
				Param$Yglass[Param$UGA%in%UGA]*(Param$Wsilver[Param$UGA%in%UGA]/Param$Wglass[Param$UGA%in%UGA])*0.2*exp(-M*Param$Lifespan[Param$UGA%in%UGA])+
				Param$Yyellow[Param$UGA%in%UGA]*(Param$Wsilver[Param$UGA%in%UGA]/Param$Wyellow[Param$UGA%in%UGA])*exp(-M*(Param$Lifespan[Param$UGA%in%UGA]-Param$Lyellow[Param$UGA%in%UGA])))
   print(c(UGA,Bbest))
}
#A FINIR
#NbUGA<-length(levels(as.factor(rht$uga)))
#years<-min(ers$annee):max(ers$annee)
#NbYear<-length(years)
#BbestUGA<-array(0,c(NbUGA,NbYear))
#Nb<-1:NbUGA
#for(j in 1:NbUGA){
#	for(i in 1:NbYear)
#		Bbest[j,i]<-round(sum(ModelYearS[ModelYearRHTS$uga%in%ugaList[j],i])*0.05*Param$Wsilver[Param$UGA%in%ugaList[j]]-Param$Ysilver[Param$UGA%in%ugaList[j]])
#}
##Bbest France pour l'ensemble de la période 1984-2009
#Bbest<-colSums(Bbest)

B0<-max(Bbest[,"Bbest"],na.rm=T)
B0<-max(Bcurrent[,"Bcurrent"],na.rm=T)/0.4

x11();
plot(Bbest[,"Bbest"],type="l",col="red",ylim=c(0,max(Bbest[,"Bbest"],na.rm=T)))
points(Bcurrent[,"Bcurrent"],type="l",col="blue")

#.....................................#
#Graphiques pour Bbest
x11(width=7.5,height=5);
par(mar=c(2.5,4,1,1))
plot(Bbest,col="blue",type="l",xaxt="n",las=2,lwd=2)
points(Bbest,type="p",las=1,cex=0.8,pch="+",col="darkblue")
axis(1, at=1:dim(ModelYearS)[2],labels = as.character(min(ers$annee):max(ers$annee),cex.lab=0.65))






plot(colSums(ModelYearS),type="l",cex=0.8,xaxt="n",ylab="Number of yellow eel",las=3)
points(colSums(ModelYearS),type="p",las=1,cex=0.8,pch="+")
axis(1, at=1:dim(ModelYearS)[2],labels = min(ers$annee):max(ers$annee),cex.lab=0.65)
x11()
barplot(colSums(ModelYearS))

barplot(colSums(ModelYearS)*0.05,add=TRUE,col="blue")

#Total number of Silver eel per year
x11(width=7.5,height=5);
par(mar=c(2.5,4,1,1))
plot(colSums(ModelYearS)*0.05,col="blue",type="l",ylab="Number of silver eel",xaxt="n",xlab="",las=2)
points(colSums(ModelYearS)*0.05,type="p",las=1,cex=0.8,pch="+",col="darkblue")
axis(1, at=1:dim(ModelYearS)[2],labels = as.character(min(ers$annee):max(ers$annee),cex.lab=0.65))
#Number of yellow eel per 100m²
x11(width=7.5,height=5);
par(mar=c(2.5,4,1,1))
plot(100*colSums(ModelYearS)/sum(rht$riverarea),type="l",col="black",ylab=iconv("Nb of Yellow eel per 100m²","UTF8"))
#Number of silver eel per 100 m²
x11()
plot(100*colSums(ModelYearS)*0.05/sum(rht$riverarea),type="l",col="blue",ylab=iconv("Nb of Silver eel per 100m²","UTF8"))
N_yellow_eel<-colSums(ModelYearS)
save(N_yellow_eel, file=paste(datawd,"/dataEDArht/predictions/Nyelloweel",secteur,".RData",sep=""))

if (secteur!="Crepe") {
	#Bcurrent pour l'année 2010 avec wsilver constant
	Bcurrent<-colSums(ModelYearS)[dim(ModelYearS)[2]]*0.05*wsilver-ysilver
	print(Bcurrent)
}


x11();
plot(B0,col="blue",type="l",ylab="Bpristine (B0) in kg",xaxt="n")
points(B0,type="p",las=1,cex=0.8,pch="+",col="darkblue")
axis(1, at=1:dim(ModelYear0S)[2],labels = as.character(years,cex.lab=0.65))

#Bcurrent, Bbest, Bo sur le même graphique
x11(width=7.5,height=5);
par(mar=c(2.5,4.5,1,1))
plot(Bcurrent,col="red",type="l",ylab="Bcurrent, Bbest, Bpristine (B0) in kg",xaxt="n",ylim=c(0,max(Bbest,na.rm=T)),yaxs="i",lwd=2)
points(Bcurrent,type="p",las=1,cex=0.8,pch="+",col="red")
points(Bbest,type="l",las=1,cex=0.8,col="blue",lwd=2)
points(Bbest,type="p",las=1,cex=0.8,pch="+",col="blue")
points(B0,type="l",las=1,cex=0.8,col="black",lwd=2)
points(B0,type="p",las=1,cex=0.8,pch="+",col="black")
axis(1, at=1:length(51:max(ers$annee)),labels = as.character(51:max(ers$annee)),cex.lab=0.65)
legend(locator(1),c("Bcurrent","Bbest","Bpristine"),col=c("red","blue","black"),lwd=c(2,2,2))

x11()
plot(Bcurrent/B0[1])
#Bcurrent, Bpristine
x11();
plot(Bcurrent,col="blue",type="l",ylab="Bcurrent in kg",xaxt="n",ylim=c(min(Bcurrent,na.rm=T),max(Bcurrent,na.rm=T)))
points(Bcurrent,type="p",las=1,cex=0.8,pch="+",col="darkblue")
axis(1, at=1:length(51:max(ers$annee)),labels = as.character(51:max(ers$annee)),cex.lab=0.65)


x11();
plot(B0,col="blue",type="l",ylab="Bcurrent, Bbest, Bpristine (B0) in kg",xaxt="n",ylim=c(min(B0,na.rm=T),max(B0,na.rm=T)))
points(B0,type="p",las=1,cex=0.8,pch="+",col="darkblue")
points(B0test,type="l",las=1,cex=0.8,col="green")
points(B0test,type="p",las=1,cex=0.8,pch="+",col="green")
#.............................................................................#


#Bcurrent/Bpristine
x11(width=7.5,height=5);
par(mar=c(2.5,4.5,1,1))
plot(Bcurrent/B0[1],col="red",type="l",ylab="Bcurrent/Bpristine",xaxt="n",ylim=c(0,max(Bcurrent15/B015,na.rm=T)),yaxs="i",lwd=2)
points(Bcurrent/B0[1],type="p",las=1,cex=0.8,pch="+",col="red")
axis(1, at=1:length(51:max(ers$annee)),labels = as.character(51:max(ers$annee)),cex.lab=0.65)
legend(locator(1),c("5%","10%","15%"),col=c("red","blue","black"),lwd=c(2,2,2))

write.table(B0,"B0_kg_5perc.txt")
write.table(Bbest,"Bbest_kg_5perc.txt")
write.table(Bcurrent,"Bcurrent_kg_5perc.txt")


#/////////////////////////////////////////////////////////////////////////////#
# COURBES DE REPONSE ET DONNEES BIEN IMPRIMEES (voir prediction_functions)
#.............................................................................#
# ajuster les mfrow
#mod<-md
require(PresenceAbsence)
source("EDARHT/prediction_functions.R")

#presence-absence model
#Threshold :Basque=0.5, Brittany=0.68
if(secteur=="France"){ threshold=0.5 }
if(secteur=="Brittany"){ threshold=0.68 }
if(secteur=="Rhone"){ threshold=0.4 }

gamcheck2(mod=mpa,threshold=threshold)	

#density model
gamcheck(density_model=md)
graphics.off()


#Durbin-Watson pour tester l'autocorrélation des résidus.#dwtest library(lmtest) 
# d = 2 indicates no autocorrelation. The value of d always lies between 0 and 4. If the Durbin–Watson statistic is substantially less than 2, there is evidence of positive serial correlation. As a rough rule of thumb, if Durbin–Watson is less than 1.0, there may be cause for alarm.
durbinWatsonTest(residuals(mpa))
durbinWatsonTest(residuals(md))

#résultat graphique pour l'autocorrelation partielle des résidus
#acf autocorrelation function and pacf partial autocorrelation function
acf(residuals(mpa))
acf(residuals(md))
pacf(residuals(mpa))
pacf(residuals(md))
#.............................................................................#


#/////////////////////////////////////////////////////////////////////////////#
# COURBES DE REPONSE POUR LE MODELE COMBINE
#.............................................................................#
#Response curve for each emu in different script R files.
# don't run script below unless you are aware that you will have to restart
#source(file=paste("EDARHT/predict_1_dbeel_Response_curve_",secteur,".R",sep=""))

# LAURENT 26 juin
#Response curve for each emu in different script R files -- yellow/silver eel production.
source(file=paste("EDARHT/predict_1_dbeel_Response_curve_Silver_eel_",secteur,".R",sep=""))
# MAPS
#lancer main_rht_predict_dbeel.R
#.............................................................................#


#/////////////////////////////////////////////////////////////////////////////#
# ECRITURE DU MODELE DANS LA BASE
#.............................................................................#
# help command with the data base
#delete from rht.resultmodel;
#delete from rht.model_mod;
#alter sequence  rht.model_mod_mod_id_seq restart with 1;

# rht.resultmodel table de résultats des modèles
# rht.model_mod table de description des modèles
#voir dans :
#source(file=paste("EDARHT/predict_1_dbeel_writing_model_rht.R",sep=""))
#.............................................................................#

#Graphiques courbes réponses modèle combiné
#function_classe.R


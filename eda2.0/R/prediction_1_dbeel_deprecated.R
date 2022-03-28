# Prediction_1_dbeel.R 
# Prédictions for delta-gamma model
# and importing predictions into the table ccm21.resultmodel
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin, Cédric Briand
###############################################################################

source("EDACCM/init.r")
secteur<-select.list(c("France","Basque","Anglian","Western","Crepe","Ireland","Meuse"),multiple=FALSE,title="Select the country / EMU")
source("EDAcommun/prg/outils/effet.R") 
source("EDAcommun/prg/outils/aide_modele.R") 
source("EDAcommun/prg/outils/f_modele2.R") 
source("EDACCM/prediction_functions.R")
library(gam)
library(stringr)
library(ggplot2)
library(car)


#**********************************************************#
#     Downloading all the necessary data                   #
#**********************************************************#

load(file=paste(datawd,"/dataEDAccm/ccm",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers_full",secteur,".RData",sep=""))

if (secteur=="France"){
	soussecteur<-select.list(c("Brittany","Rhone"),multiple=FALSE,title="Select the EMU")
#Dataset for France EMU (Brittany or Rhone)
	if (soussecteur%in%c("Brittany","Rhone")){
		ers<-ers[ers$uga==soussecteur,]
		ers$gid2<-ers$gid
		ers$op_id<-ers$gid2
		secteur<-soussecteur
		ccm<-ccm[ccm$uga==soussecteur,]
		ccm<-ccm[!ccm$wso1_id%in%ccm[is.na(ccm$p_pasture_23),"wso1_id"],]
	}
}

#Gamma Model -density (result)
load(file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_md_allmodel.RData",sep=""))
md0<-print.aic.glm(resultat=result,nb_model=1,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)[1,1]
md0
form_md<-as.formula(str_c("d~",md0))
form_md
md<-gam(form_md,data=ers[ers$d>0,],family=Gamma(link=log))
md

#Delta Model - presence-absence (result1)
load(file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_mpa_allmodel.RData",sep=""))
mpa0<-print.aic.glm(resultat=result1,nb_model=1,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)[1,1]
mpa0
form_mpa<-as.formula(str_c("d!=0~",mpa0))
form_mpa
mpa<-gam(form_mpa,data=ers,family=binomial())
mpa

#load(file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_md.Rdata"))
#load( file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_mpa.Rdata"))

save(form_md, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_md.Rdata"))
save(form_mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_mpa.Rdata"))
#load(file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_md.Rdata"))
#load(file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_mpa.Rdata"))

save(md, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"md.Rdata"))
save(mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"mpa.Rdata"))
# load(file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"md.Rdata"))
#load( file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"mpa.Rdata"))
#10 meilleurs modèles
#Delta model -Presence-absence
print.aic.glm(resultat=result1,nb_model=10,delta.aic=20000,kappa=FALSE,nb_digit_aic=1)
#Gamma model -Density
print.aic.glm(resultat=result,nb_model=10,delta.aic=20000,kappa=FALSE,nb_digit_aic=1)
################
# PREDICTIONS
################
#Prediction for Basque, Brittany, Rhone, Western
if(!secteur%in%c("Crepe","Anglian")){
	#ccm<-ccm@data
	form_md
	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=2010,month=6)$pred.set,type='response')
	form_mpa
	ccm$pred_mpa<-predict(mpa,fn_pred.set(mpa,ccm,2010,6)$pred.set,type='response')
	ccm$mdxmpa<-ccm$pred_d*ccm$pred_mpa
	
	ers$pred_d<-predict(md,fn_pred.set(mod=md,data=ers,annee=2010,month=6)$pred.set,type='response')
	form_mpa
	ers$pred_mpa<-predict(mpa,fn_pred.set(mpa,ers,2010,6)$pred.set,type='response')
	ers$mdxmpa<-ers$pred_d*ers$pred_mpa
}else if(secteur=="Western"){
	#ccm<-ccm@data
	form_md
	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=2010,month=9)$pred.set,type='response')
	form_mpa
	ccm$pred_mpa<-predict(mpa,fn_pred.set(mpa,ccm,2010,9)$pred.set,type='response')
	ccm$mdxmpa<-ccm$pred_d*ccm$pred_mpa
	
	ers$pred_d<-predict(md,fn_pred.set(mod=md,data=ers,annee=2010,month=9)$pred.set,type='response')
	form_mpa
	ers$pred_mpa<-predict(mpa,fn_pred.set(mpa,ers,2010,9)$pred.set,type='response')
	ers$mdxmpa<-ers$pred_d*ers$pred_mpa
}else if(secteur=="Ireland"){
	#ccm<-ccm@data
	form_md
	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=2010,month=9)$pred.set,type='response')
	form_mpa
	ccm$pred_mpa<-predict(mpa,fn_pred.set(mpa,ccm,2010,9)$pred.set,type='response')
	ccm$mdxmpa<-ccm$pred_d*ccm$pred_mpa
	
	ers$pred_d<-predict(md,fn_pred.set(mod=md,data=ers,annee=2010,month=9)$pred.set,type='response')
	form_mpa
	ers$pred_mpa<-predict(mpa,fn_pred.set(mpa,ers,2010,9)$pred.set,type='response')
	ers$mdxmpa<-ers$pred_d*ers$pred_mpa
}else if(secteur=="Meuse"){


	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=2010,month=9)$pred.set,type='response')
	ccm$pred_mpa<-predict(mpa,fn_pred.set(mpa,ccm,2010,9)$pred.set,type='response')
	ccm$mdxmpa<-ccm$pred_d*ccm$pred_mpa
	
	ers$pred_d<-predict(md,fn_pred.set(mod=md,data=ers,annee=2010,month=9)$pred.set,type='response')
	ers$pred_mpa<-predict(mpa,fn_pred.set(mpa,ers,2010,9)$pred.set,type='response')
	ers$mdxmpa<-ers$pred_d*ers$pred_mpa
}


#Prediction for Crepe
if(secteur=="Crepe"){
	#annee 100
	#on a selectionné pour ERS que les années >50
	form_md
	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=100)$pred.set,type='response')
	form_mpa
	ccm$pred_mpa<-predict(mpa,fn_pred.set(mpa,ccm,100)$pred.set,type='response')
	ccm$mdxmpa<-ccm$pred_d*ccm$pred_mpa
}
#Prediction for Anglian
if(secteur=="Anglian"){
	form_md
	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=2010,month=6)$pred.set,type='response')
	#form_mpa
	#ccm$pred_mpa<-rep(1,1212)
	ccm$mdxmpa<-ccm$pred_d
}

# ci dessous choisir non pour ne pas écrire dans la base

source(file=paste("EDACCM/prediction_riverwidth_",secteur,".R",sep=""))
# Don't run this directly but check the input parameters into the script
#source("prediction_riverwidth_writedatabase_Brittany.R")
#source("prediction_riverwidth_writedatabase_Rhone.R") 
#source("prediction_riverwidth_writedatabase_Basque.R")
#source("prediction_riverwidth_writedatabase_Crepe.R")
#source("prediction_riverwidth_writedatabase_Western.R") # Cedric DONE
#source("prediction_riverwidth_writedatabase_Anglian.R") 
#source("prediction_riverwidth_writedatabase_Meuse.R")


#/////////////////////////////////////////////////////////////////////////////#
#Prediction of the model for each year
#and each EMU
#You need to know the river width before !!!!

if(secteur!="Crepe"){
	years<-1980:2010
	NbYear<-length(years)
	ModelYear<-array(0,c(dim(ccm)[1],NbYear)) 
	# prediction for densities per river segment (lines) and year(columns)
	ModelYearS<-array(0,c(dim(ccm)[1],NbYear)) 
	# this is the calculation for the surface (S), so it will give us abundances per wso1 and year
}
# Note that these matrix are empty until we calculate and insert the density and abundance data on it

if(secteur=="Anglian"){
	years<-1981:2010
	NbYear<-length(years)
	ModelYear<-array(0,c(dim(ccm)[1],NbYear))
	ModelYearS<-array(0,c(dim(ccm)[1],NbYear))
}
if(secteur=="Crepe"){
	years<-min(ers$annee):max(ers$annee)   # year : [51-149]
	NbYear<-length(min(ers$annee):max(ers$annee)+1)
	ModelYear<-array(0,c(dim(ccm)[1],NbYear))
	ModelYearS<-array(0,c(dim(ccm)[1],NbYear))
}
# Now we will calculate the densities and abundances to fill into the previously defined matrix
for(i in 1:NbYear){
	year<-years[i]
	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=year)$pred.set,type='response')
	if (secteur !="Anglian"){
		ccm$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=ccm,annee=year)$pred.set,type='response')
	} else 	ccm$pred_pa<-1
	ccm$pred_d_pa<-ccm$pred_d*ccm$pred_pa
	ModelYear[,i]<-ccm$pred_d_pa
	if(secteur=="Crepe"){
		ModelYearS[,i]<-ccm$pred_d_pa*ccm$riverareakm
	} else {
		if(secteur%in%c("Anglian","Basque","Brittany","Rhone","Western")){
			ModelYearS[,i]<-ccm$pred_d_pa/100*ccm$riverarea  # per 100m2
		}
	}
}

ModelYearCCM<-cbind(ccm,ModelYear) # to know to which wso correspong the above calculated data
save(ModelYearCCM,file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCM",secteur,".RData",sep=""))
ModelYearCCMS<-cbind(ccm,ModelYearS)
save(ModelYearCCMS,file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCMS",secteur,".RData",sep=""))
# correction par Cédric fin août pour récupérer les valeurs correctes
# load(str_c(datawd,"/dataEDAccm/predictions/ModelYearCCMCrepe.Rdata"))
# load(str_c(datawd,"/dataEDAccm/predictions/ModelYearCCMSCrepe.Rdata"))
# ModelYear<-ModelYearCCM[,as.character(1:71)]
#ModelYearS<-ModelYearCCMS[,as.character(1:71)]
#ModelYear<-ModelYear/10^4# *100/10^6 # le 100 n'avait rien à faire là, et c'est des km
#ModelYearS<-ModelYearS/10^4
#Total number of Yellow eel per year
par(las=1)
x11()
#par("mar"=c(5.1,4.1,4.1,2.1))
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
plot(100*colSums(ModelYearS)/sum(ccm$riverarea),type="l",col="black",ylab=iconv("Nb of Yellow eel per 100m²","UTF8"))
#Number of silver eel per 100 m²
x11()
plot(100*colSums(ModelYearS)*0.05/sum(ccm$riverarea),type="l",col="blue",ylab=iconv("Nb of Silver eel per 100m²","UTF8"))
N_yellow_eel<-colSums(ModelYearS)
save(N_yellow_eel, file=paste(datawd,"/dataEDAccm/predictions/Nyelloweel",secteur,".RData",sep=""))

if (secteur!="Crepe") {
	#Bcurrent for the year 2010 with wsilver as a fix value . We can calculate it from the model, but it's the only parameter we can calculate
	# because to calculate Bbest and Bpristine from Bcurrent it's necessary to know the anthropogenic mortalities for yellow and silver eel. 
	Bcurrent<-colSums(ModelYearS)[dim(ModelYearS)[2]]*0.05*wsilver-ysilver
	print(Bcurrent)
}

if (secteur=="Crepe") {
	#Bcurrent for each year with a variable wsilver 
	Bcurrent<-colSums(ModelYearS)*0.05*WsilverAllYear[52:length(YsilverAllYear)]-(YsilverAllYear[52:length(YsilverAllYear)])
	x11(width=7.5,height=5);
	par(mar=c(2.5,4,1,1))
	plot(Bcurrent,col="blue",type="l",ylab="Bcurrent in kg",xaxt="n",las=2,lwd=2)
	points(Bcurrent,type="p",las=1,cex=0.8,pch="+",col="darkblue")
	axis(1, at=1:dim(ModelYearS)[2],labels = as.character(min(ers$annee):max(ers$annee),cex.lab=0.65))
	
	Bcurrent10<-colSums(ModelYearS)*0.10*WsilverAllYear[52:length(YsilverAllYear)]-(YsilverAllYear[52:length(YsilverAllYear)])
	Bcurrent15<-colSums(ModelYearS)*0.15*WsilverAllYear[52:length(YsilverAllYear)]-(YsilverAllYear[52:length(YsilverAllYear)])
	x11(width=7.5,height=5);
	par(mar=c(2.5,4,1,1))
	plot(Bcurrent,col="blue",type="l",ylab="Bcurrent in kg",xaxt="n",las=2,lwd=2,ylim=c(0,max(Bcurrent15)))
	points(Bcurrent,type="p",las=1,cex=0.8,pch="+",col="darkblue")
	points(Bcurrent10,col="black",type="l",lwd=2)
	points(Bcurrent10,type="p",las=1,cex=0.8,pch="+",col="black")
	points(Bcurrent15,col="darkgreen",type="l",lwd=2)
	points(Bcurrent15,type="p",las=1,cex=0.8,pch="+",col="darkgreen")
	axis(1, at=1:dim(ModelYearS)[2],labels = as.character(min(ers$annee):max(ers$annee),cex.lab=0.65))
	legend(locator(1),c("15%","10%","5%"),col=c("darkgreen","black","darkblue"),lwd=c(2,2,2))
}


#/////////////////////////////////////////////////////////////////////////////#
# Prediction for Bbest and B0
###############################################################################
if (secteur=="Crepe") {
#only   wsilver et tauminuslambdayellow ( version Cédric)
	t<-100  #value considered for the predictions of the delta-gamma model
	M<-0.1386
	load(file=paste(datawd,"/dataEDAccm/biology_Crepe.RData",sep="")) #biology
	load(file=paste(datawd,"/dataEDAccm/fishing_Crepe.RData",sep="")) #fishing
	load(file=paste(datawd,"/dataEDAccm/halieutic_Crepe.RData",sep=""))  #halieutic
#Mean weight of silver eel ??
	#Glass undifferencied, Silver : female & male
	biology$Wbio<-biology$catchInKg/biology$catchInNumber
	wsilver<-mean(biology$Wbio[biology$metier=="SILVER"],na.rm=T)   #kg
	wyellow<-mean(biology$Wbio[biology$metier=="YELLOW"],na.rm=T)   #kg
	wglass<-mean(biology$Wbio[biology$metier=="GLASS"],na.rm=T)     #kg
	
	WsilverAllYear<-tapply(biology$Wbio[biology$metier=="SILVER"],biology$year[biology$metier=="SILVER"],mean)
	WyellowAllYear<-tapply(biology$Wbio[biology$metier=="YELLOW"],biology$year[biology$metier=="YELLOW"],mean)
	WglassAllYear<-tapply(biology$Wbio[biology$metier=="GLASS"],biology$year[biology$metier=="GLASS"],mean)
	
#wsilver =NA year 0 and 1
#wglass=NA year 102
	WsilverAllYear<-c(wsilver,wsilver,WsilverAllYear)
	WglassAllYear<-c(WglassAllYear[1:101],wglass,WglassAllYear[102:length(WglassAllYear)])
#Mean age of Yellow eel
	Lyellow<-mean(biology$age[biology$metier=="YELLOW"])
	LyellowAllYear<-tapply(biology$age[biology$metier=="YELLOW"],biology$year[biology$metier=="YELLOW"],mean)
#Mean age of Silver eel
	Lsilver<-mean(biology$age[biology$metier=="SILVER"])
	LsilverAllYear<-tapply(biology$age[biology$metier=="SILVER"],biology$year[biology$metier=="SILVER"],mean)
	
#Lifespan ??
	Lifespan<-mean(biology$age[biology$metier=="SILVER"])
	
	YglassTemps<-t-Lifespan
	YellowTemps<-t-Lifespan+Lyellow
#Yglass
	YglassAllYear<-tapply(halieutic$catch.kg[halieutic$metier=="GLASS"],halieutic$year[halieutic$metier=="GLASS"],sum)  #kg
	yglass<-YglassAllYear[t+1-Lifespan] #kg (t+1 car les années de halieutic$catch commence à 0)
#Yyellow
	YyellowAllYear<-tapply(halieutic$catch.kg[halieutic$metier=="YELLOW"],halieutic$year[halieutic$metier=="YELLOW"],sum)  #kg
	yyellow<-YyellowAllYear[t+1-Lifespan+Lyellow] #kg
#Ysilver
	YsilverAllYear<-tapply(halieutic$catch.kg[halieutic$metier=="SILVER"],halieutic$year[halieutic$metier=="SILVER"],sum)  #kg
	ysilver<-YsilverAllYear[t+1]  #kg
	
	tauminuslambdayellow<-Lifespan-Lyellow
}

if (secteur=="Anglian") {
	t<-2010
	M<-0.1386
	Lyellow<-10
	Lifespan<-18.8
	YglassTemps<-t-Lifespan
	YellowTemps<-t-Lifespan+Lyellow
	wglass<-0.3*10^-3 #kg
	yglass<-0
	wsilver<-382.8*10^-3  #kg
	yyellow<-13065 # kg # should be t-tau+lambdayellow there I only have 2005
	wyellow<-0.1572  #kg
	ysilver<-194 #kg I use the latest available (ysilver for 2007: 194 kg)
	tauminuslambdayellow<-Lifespan-Lyellow #8.8
}
# 


if(secteur=="Basque"){
	t<-2010
	M<-0.1386
	Lifespan<-4    #Tau T
	Lyellow<-2     #mean age of yellow eel removed by antrhopogenic mortalities
	wglass<-0.33*10^-3  #kg
	wyellow<-17.77*10^-3 #kg
	wsilver<-130.24*10^-3 #kg or 254.6*10^-3 kg (from Diputacion de Gipuzkoa)
	YglassTemps<-t-Lifespan
	YellowTemps<-t-Lifespan+Lyellow
	yglass<-614 #kg in 2010
	yyellow<-NA
	ysilver<-NA
	tauminuslambdayellow<-Lifespan-Lyellow
}

if(secteur=="Western"){
	t<-2010
	M<-0.1386
	Lifespan<-18  #Tau T
	Lyellow<-13    #mean age of yellow eel removed by antrhopogenic mortalities
	wglass<-0.334*10^-3  #In Bevacqua_DemCam_DescriptionApplications see Alan email for report
	wyellow<-178*10^-3 #kg
	wsilver<-mean(c(217,300,647))*10^-3 #kg   217(burrishoole, 300 corrib fishery, 647 mask fishery
	YglassTemps<-t-Lifespan
	YellowTemps<-t-Lifespan+Lyellow
	yglass<-0 #kg
	yyellow<-0 #kg
	ysilver<-0 #kg
	tauminuslambdayellow<-Lifespan-Lyellow
}

if(secteur=="Brittany"){
	t<-2010
	M<-0.1386
	Lifespan<-12  #Tau T
	Lyellow<-4    #mean age of yellow eel removed by antrhopogenic mortalities
	wglass<-0.33*10^-3  #kg
	wyellow<-100*10^-3  #kg
	wsilver<-800*10^-3  #kg
	t<-2010
	YglassTemps<-t-Lifespan
	YellowTemps<-t-Lifespan+Lyellow
	yglass<-(15.3+2)*10^3 #tonnes*10^3-->kg
	yyellow<-1.297*10^3 #kg
	ysilver<-0        #kg
	tauminuslambdayellow<-Lifespan-Lyellow
}

if(secteur=="Rhone"){
	t<-2010
	M<-0.1386
	Lifespan<-4  #Tau T
	Lyellow<-2   #mean age of yellow eel removed by antrhopogenic mortalities
	wglass<-0.33*10^-3 #kg
	wyellow<-0.100  #kg
	wsilver<-0.800  #kg
	YglassTemps<-t-Lifespan
	YellowTemps<-t-Lifespan+Lyellow
	yglass<-0
	yyellow<-0.128*10^3  #kg
	ysilver<-0
	tauminuslambdayellow<-Lifespan-Lyellow
}

if(secteur!="Crepe"){
	years<-min(ers$annee):2010
}
if(secteur=="Crepe"){
	years<-min(ers$annee):max(ers$annee)
}

NbYear<-length(years)

ccm0<-ccm
model_var_md<-fn_pred.set(mod=md,data=ccm0)$the_terms
if  (secteur!="Anglian") {
	model_var_mpa<-fn_pred.set(mod=mpa,data=ccm0)$the_terms
} else model_var_mpa<-NULL
model_var<-unique(c(model_var_md,model_var_mpa))
fnsetdefault<-function(var,default,dmv){
	if (var%in%colnames(dmv)) dmv[,var]<-default
	dmv
}
if(secteur%in%c("Crepe","Brittany","Rhone","Basque")){
	ccm0<-fnsetdefault("cs_score",0,ccm0)
	ccm0<-fnsetdefault("cs_nbdams",0,ccm0)
	ccm0<-fnsetdefault("nbdams",0,ccm0)
	ccm0<-fnsetdefault("cnbdams_dsea",0,ccm0)
	ccm0<-fnsetdefault("p_up_agricultural",0,ccm0) #
	ccm0<-fnsetdefault("p_up_urban",0,ccm0)	
	ccm0<-fnsetdefault("p_up_no_impact",1,ccm0) #
	ccm0<-fnsetdefault("p_agricultural",0,ccm0)
	ccm0<-fnsetdefault("p_urban",0,ccm0)	
	ccm0<-fnsetdefault("p_no_impact",1,ccm0)
}
if(secteur=="Western"){
	ccm0<-fnsetdefault("cs_score",0,ccm0)
	ccm0<-fnsetdefault("cs_nbdams",0,ccm0)
	ccm0<-fnsetdefault("nbdams",0,ccm0)
	ccm0<-fnsetdefault("cnbdams_dsea",0,ccm0)
	#ccm0<-fnsetdefault("p_up_agricultural",0,ccm0) #
	ccm0<-fnsetdefault("p_up_urban",0,ccm0)	
	#ccm0<-fnsetdefault("p_up_no_impact",1,ccm0) #
	ccm0<-fnsetdefault("p_agricultural",0,ccm0)
	ccm0<-fnsetdefault("p_urban",0,ccm0)	
	ccm0<-fnsetdefault("p_no_impact",1,ccm0)
}
if(secteur=="Anglian"){
	ccm0<-fnsetdefault("cs_score",0,ccm0)
	ccm0<-fnsetdefault("cs_nbdams",0,ccm0)
	ccm0<-fnsetdefault("nbdams",0,ccm0)
	ccm0<-fnsetdefault("cnbdams_dsea",0,ccm0)
	ccm0<-fnsetdefault("p_up_agricultural",0,ccm0)
	#ccm0<-fnsetdefault("p_up_urban",0,ccm0)	
	#ccm0<-fnsetdefault("p_up_no_impact",1,ccm0)
	ccm0<-fnsetdefault("p_agricultural",0,ccm0)
	ccm0<-fnsetdefault("p_urban",0,ccm0)	
	ccm0<-fnsetdefault("p_no_impact",1,ccm0)
}

ModelYear0S<-array(0,c(dim(ccm0)[1],NbYear))

for(i in 1:length(years)){
	year<-years[i]
	ccm0$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm0,annee=year)$pred.set,type='response')
	if  (secteur!="Anglian") {
		ccm0$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=ccm0,annee=year)$pred.set,type='response')
		ccm0$pred_d_pa<-ccm0$pred_d*ccm0$pred_pa
	} else {
		ccm0$pred_d_pa<-ccm0$pred_d
	}
	if (secteur=="Crepe") {
		ModelYear0S[,i]<-ccm0$pred_d_pa*ccm$riverareakm
	} else {
		if(secteur%in%c("Anglian","Basque","Brittany","Rhone","Western")){
			ModelYear0S[,i]<-ccm0$pred_d_pa/100*ccm$riverarea	
		}
	}
}


#...........................................................;
#Bbest
if(secteur=="Crepe"){
	tbest<-years
	#Bbest for each year with wsilver, wyellow, wglass variable
	Bbest<-colSums(ModelYear0S)*0.05*WsilverAllYear[tbest]+
			YglassAllYear[round(52:length(YsilverAllYear)-Lifespan)]*(WsilverAllYear[tbest]/WglassAllYear[tbest])*0.04+
			YyellowAllYear[round(round(52:length(YsilverAllYear)-Lifespan)+LyellowAllYear[years])]*(WsilverAllYear[tbest]/WyellowAllYear[tbest])*exp(-M*(Lifespan-LyellowAllYear[years]))
	Bbest10<-colSums(ModelYear0S)*0.10*WsilverAllYear[tbest]+
			YglassAllYear[round(52:length(YsilverAllYear)-Lifespan)]*(WsilverAllYear[tbest]/WglassAllYear[tbest])*0.04+
			YyellowAllYear[round(round(52:length(YsilverAllYear)-Lifespan)+LyellowAllYear[years])]*(WsilverAllYear[tbest]/WyellowAllYear[tbest])*exp(-M*(Lifespan-LyellowAllYear[years]))
	Bbest15<-colSums(ModelYear0S)*0.15*WsilverAllYear[tbest]+
			YglassAllYear[round(52:length(YsilverAllYear)-Lifespan)]*(WsilverAllYear[tbest]/WglassAllYear[tbest])*0.04+
			YyellowAllYear[round(round(52:length(YsilverAllYear)-Lifespan)+LyellowAllYear[years])]*(WsilverAllYear[tbest]/WyellowAllYear[tbest])*exp(-M*(Lifespan-LyellowAllYear[years]))
	
	x11(width=7.5,height=5);
	par(mar=c(3,4,1,1))
	plot(Bbest,col="blue",type="l",ylab="Bbest in kg",xaxt="n",)
	points(Bbest,type="p",las=1,cex=0.8,pch="+",col="darkblue")
	axis(1, at=1:dim(ModelYear0S)[2],labels = as.character(min(ers$annee):max(ers$annee),cex.lab=0.65))
}

if(secteur!="Crepe"){
	Bbest<-colSums(ModelYear0S)*0.05*wsilver+
			yglass*(wsilver/wyellow)*exp(-M*Lifespan)+
			yyellow*(wsilver/wyellow)*exp(-M*(Lifespan-Lyellow))
	print(Bbest[length(Bbest)])
}

#////////////////////////////////////////////////
#Bpristine for Anglian, Basque, Western, Rhone, Brittany
if (secteur=="Anglian") {
	years<-1981:1985 # not enough years there
} else {
	years<-1980:min(ers$annee)
}
if(secteur=="Western"){
	years<-min(ers$annee)
}
NbYear<-length(years)

if(secteur!="Crepe"){
	B0<-mean(Bbest[1:NbYear])
	print(B0)
}


#Bpristine for Crepe
if(secteur=="Crepe"){
#B pritine B0
	t0<-1:23  #for Crepe
#B0 with wsilver, wyellow, wglass
	B0<-mean(Bbest[1:23])
	B010<-mean(Bbest10[1:23])
	B015<-mean(Bbest15[1:23])
	B0<-rep(B0,length(1:23))
	B010<-rep(B010,length(1:23))
	B015<-rep(B015,length(1:23))
}

x11();
plot(B0,col="blue",type="l",ylab="Bpristine (B0) in kg",xaxt="n")
points(B0,type="p",las=1,cex=0.8,pch="+",col="darkblue")
axis(1, at=1:dim(ModelYear0S)[2],labels = as.character(years,cex.lab=0.65))

#Bcurrent, Bbest, Bo on the same graph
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

#Bcurrent, Bbest, Bpristine with a 10% silvering rate
x11(width=7.5,height=5);
par(mar=c(2.5,4.5,1,1))
plot(Bcurrent10,col="red",type="l",ylab="Bcurrent, Bbest, Bpristine (B0) in kg",xaxt="n",ylim=c(0,max(Bbest10,na.rm=T)),yaxs="i",lwd=2)
points(Bcurrent10,type="p",las=1,cex=0.8,pch="+",col="red")
points(Bbest10,type="l",las=1,cex=0.8,col="blue",lwd=2)
points(Bbest10,type="p",las=1,cex=0.8,pch="+",col="blue")
points(B010,type="l",las=1,cex=0.8,col="black",lwd=2)
points(B010,type="p",las=1,cex=0.8,pch="+",col="black")
axis(1, at=1:length(51:max(ers$annee)),labels = as.character(51:max(ers$annee)),cex.lab=0.65)
legend(locator(1),c("Bcurrent","Bbest","Bpristine"),col=c("red","blue","black"),lwd=c(2,2,2))

#Bcurrent, Bbest, Bpristine with a 15% silvering rate
x11(width=7.5,height=5);
par(mar=c(2.5,4.5,1,1))
plot(Bcurrent15,col="red",type="l",ylab="Bcurrent, Bbest, Bpristine (B0) in kg",xaxt="n",ylim=c(0,max(Bbest15,na.rm=T)),yaxs="i",lwd=2)
points(Bcurrent15,type="p",las=1,cex=0.8,pch="+",col="red")
points(Bbest15,type="l",las=1,cex=0.8,col="blue",lwd=2)
points(Bbest15,type="p",las=1,cex=0.8,pch="+",col="blue")
points(B015,type="l",las=1,cex=0.8,col="black",lwd=2)
points(B015,type="p",las=1,cex=0.8,pch="+",col="black")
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
plot(WsilverAllYear,col='red',type="b",pch="+",ylim=c(0,max(WsilverAllYear,na.rm=T)))
points(WglassAllYear,col='black',type="b",pch="+")
points(WyellowAllYear,col='green',type="b",pch="+")
legend(locator(1),c("Wsilver","Wglass","Wyellow"),col=c("red","black","green"),lwd=c(1,1,1))

WsilverAllYear<-tapply(biology$Wbio[biology$metier=="SILVER"],biology$year[biology$metier=="SILVER"],median)
WyellowAllYear<-tapply(biology$Wbio[biology$metier=="YELLOW"],biology$year[biology$metier=="YELLOW"],median)
WglassAllYear<-tapply(biology$Wbio[biology$metier=="GLASS"],biology$year[biology$metier=="GLASS"],median)

x11();
plot(WsilverAllYear,col='red',type="b",pch="+",ylim=c(0,max(WsilverAllYear,na.rm=T)))
points(WglassAllYear,col='black',type="b",pch="+")
points(WyellowAllYear,col='green',type="b",pch="+")
legend(locator(1),c("Wsilver","Wglass","Wyellow"),col=c("red","black","green"),lwd=c(1,1,1))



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
points(Bcurrent10/B010[1],type="l",las=1,cex=0.8,col="blue",lwd=2)
points(Bcurrent10/B010[1],type="p",las=1,cex=0.8,pch="+",col="blue")
points(Bcurrent15/B015[1],type="l",las=1,cex=0.8,col="black",lwd=2)
points(Bcurrent15/B015[1],type="p",las=1,cex=0.8,pch="+",col="black")
axis(1, at=1:length(51:max(ers$annee)),labels = as.character(51:max(ers$annee)),cex.lab=0.65)
legend(locator(1),c("5%","10%","15%"),col=c("red","blue","black"),lwd=c(2,2,2))

write.table(B0,"B0_kg_5perc.txt")
write.table(B010,"B0_kg_10perc.txt")
write.table(B015,"B0_kg_15perc.txt")
write.table(Bbest,"Bbest_kg_5perc.txt")
write.table(Bbest10,"Bbest_kg_10perc.txt")
write.table(Bbest15,"Bbest_kg_15perc.txt")
write.table(Bcurrent,"Bcurrent_kg_5perc.txt")
write.table(Bcurrent10,"Bcurrent_kg_10perc.txt")
write.table(Bcurrent15,"Bcurrent_kg_15perc.txt")


#/////////////////////////////////////////////////////////////////////////////#
# RESPONSE CURVES AND GRAPH OUTPUT (see prediction_functions.R)
#.............................................................................#
# ajust the mfrow
#mod<-md
require(PresenceAbsence)

#presence-absence model
#Change the Threshold
#Threshold :Basque=0.5, Brittany=0.68
if(secteur=="Basque"){ threshold=0.5 }
if(secteur=="Brittany"){ threshold=0.68 }
if(secteur=="Crepe"){ threshold=0.4 }
if(secteur=="Western"){ threshold=0.6 }
if(secteur=="Rhone"){ threshold=0.4 }

gamcheck2(mod=mpa,threshold=threshold)	

#Density model
gamcheck(density_model=md)
graphics.off()


#Durbin-Watson to test the autocorrelation of the residuals.#dwtest library(lmtest) 
# d = 2 indicates no autocorrelation. The value of d always lies between 0 and 4. If the Durbin–Watson statistic is substantially less than 2, there is evidence of positive serial correlation. As a rough rule of thumb, if Durbin–Watson is less than 1.0, there may be cause for alarm.
durbinWatsonTest(residuals(mpa))
durbinWatsonTest(residuals(md))

#Graphical results for partial autocorrelation of residuals
#acf autocorrelation function and pacf partial autocorrelation function
acf(residuals(mpa))
acf(residuals(md))
pacf(residuals(mpa))
pacf(residuals(md))
#.............................................................................#


##############################################
# RESPONSE CURVES FOR THE MODEL DELTA-GAMMA
##############################################
#Response curve for each emu in different script R files.
# don't run script below unless you are aware that you will have to restart
#source(file=paste("EDACCM/predict_1_dbeel_Response_curve_",secteur,".R",sep=""))

# LAURENT 26 juin
#Response curve for each emu in different script R files -- yellow/silver eel production.
source(file=paste("EDACCM/predict_1_dbeel_Response_curve_Silver_eel_",secteur,".R",sep=""))
# MAPS
#lancer main_ccm_predict_dbeel.R
##############################################
# WRITING MODEL RESULTS IN EDA2.0 DATABASE
# model_mod and resulmodel in schema ccm21
##############################################
# help command with the data base
#delete from ccm21.resultmodel;
#delete from ccm21.model_mod;
#alter sequence  ccm21.model_mod_mod_id_seq restart with 1;

# ccm21.resultmodel table de résultats des modèles
# ccm21.model_mod table de description des modèles

#source(file=paste("EDACCM/predict_1_dbeel_writing_model_",secteur,".R",sep=""))
model_mod<-new("BaseEda",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="model_mod",
		prkey="mod_id")
#
#
## ccm21.model_mod table to describe the models
resultmodel<-new("BaseEda",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="resultmodel",
		prkey="res_id")
## ECRITURE DU MODELE DE DENSITE
##model_mod<-loaddb(model_mod)
## To insert the data don't forget to add "'"
#form<-formula(md)
#form<-paste("'",as.character(form)[2],as.character(form)[1],as.character(form)[3],"'")
#model_mod@data<-data.frame("mod_name"="'Basque_best'",
#		"mod_date"="'27/07/2011'",
#		"mod_description"="'best density model for Basque country'",
#		"mod_location"="'Basque'",
#		"mod_formula"=form)
#rescolumns<-c("mod_name","mod_date","mod_description","mod_location","mod_formula")
#insert_into(model_mod,rescolumns)
#
#
## Verify the ID in the table model_mod and change it in res_mod_id !
#
#rescolumns<-c("res_wso1_id" ,
#		"res_riversegmentgid" ,		
#		"res_value",
#		"res_mod_id")
#resultmodel@data<-cbind(ccm[,c("wso1_id","gid","pred_d")],"res_mod_id"=2)
#colnames(resultmodel@data)<-rescolumns
#insert_into(resultmodel,rescolumns)

# WRITING THE PESENCE ABSENCE MODEL
#model_mod<-loaddb(model_mod)
# To insert the data don't forget to add "'"
form<-formula(mpa)
form<-paste("'",as.character(form)[2],as.character(form)[1],as.character(form)[3],"'")
model_mod@data<-data.frame("mod_name"="'Basque MPA  model'",
		"mod_date"="'16/03/2012'",
		"mod_description"="'best model for MPA for BC'",
		"mod_location"="'Basque'",
		"mod_formula"=form
)
rescolumns<-c("mod_name","mod_date","mod_description","mod_location","mod_formula")
insert_into(model_mod,rescolumns)
# Verify the ID in the table model_mod here =12 and change it in res_mod_id !

rescolumns<-c("res_wso1_id" ,
		"res_riversegmentgid" ,		
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(ccm[,c("wso1_id","gid","pred_pa")],"res_mod_id"=12) 
#NOTE: We need to change the number of the model id in the previous code after having checked in PostgreSQL
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

# WRITING THE DENSITY MODEL
#model_mod<-loaddb(model_mod)
# To insert the data don't forget to add "'"
form<-formula(md)
form<-paste("'",as.character(form)[2],as.character(form)[1],as.character(form)[3],"'")
model_mod@data<-data.frame("mod_name"="'Basque MD  model'",
		"mod_date"="'16/03/2012'",
		"mod_description"="'best model for MD for BC'",
		"mod_location"="'Basque'",
		"mod_formula"=form
)
rescolumns<-c("mod_name","mod_date","mod_description","mod_location","mod_formula")
insert_into(model_mod,rescolumns)
# Verify the ID in the table model_mod here =12 and change it in res_mod_id !

rescolumns<-c("res_wso1_id" ,
		"res_riversegmentgid" ,		
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(ccm[,c("wso1_id","gid","pred_d")],"res_mod_id"=12) 
#NOTE: We need to change the number of the model id in the previous code after having checked in PostgreSQL
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)


#BASQUE
# WRITING DELTA-GAMMA MODEL RESULTS
ccm$pred_d_pa<-ccm$pred_d*ccm$pred_pa
model_mod@data<-data.frame("mod_name"="'Basque full model 2010'",
		"mod_date"="'16/03/2012'",
		"mod_description"="'best full model for BC'",
		"mod_location"="'Basque'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
#  Verify the ID in the table model_mod here =15

rescolumns<-c("res_wso1_id" ,
		"res_riversegmentgid" ,		
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(ccm[,c("wso1_id","gid","pred_d_pa")],"res_mod_id"=2)
# NOTE: we also need to check in PostgreSQL and change the model id
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#ANGLIAN
# WRITING DELTA-GAMMA MODEL RESULTS
ccm$pred_d_pa<-ccm$mdxmpa
model_mod@data<-data.frame("mod_name"="'Anglian full model'",
		"mod_date"="'05/03/2012'",
		"mod_description"="'best model for Anglian country'",
		"mod_location"="'Anglian'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
#  Verify the ID in the table model_mod here =3

rescolumns<-c("res_wso1_id" ,
		"res_riversegmentgid" ,		
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(ccm[,c("wso1_id","gid","pred_d_pa")],"res_mod_id"=3)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#WESTERN
# WRITING DELTA-GAMMA MODEL RESULTS
ccm$pred_d_pa<-ccm$mdxmpa
model_mod@data<-data.frame("mod_name"="'Western full model'",
		"mod_date"="'05/03/2012'",
		"mod_description"="'best model for Western country'",
		"mod_location"="'Western'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
#  Verify the ID in the table model_mod here =4

rescolumns<-c("res_wso1_id" ,
		"res_riversegmentgid" ,		
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(ccm[,c("wso1_id","gid","pred_d_pa")],"res_mod_id"=4)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#Brittany
# WRITING DELTA-GAMMA MODEL RESULTS
ccm$pred_d_pa<-ccm$mdxmpa
model_mod@data<-data.frame("mod_name"="'Brittany full model'",
		"mod_date"="'05/03/2012'",
		"mod_description"="'best model for Brittany country'",
		"mod_location"="'Brittany'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
#  Verify the ID in the table model_mod here =5

rescolumns<-c("res_wso1_id" ,
		"res_riversegmentgid" ,		
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(ccm[,c("wso1_id","gid","pred_d_pa")],"res_mod_id"=5)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#Rhone
# WRITING DELTA-GAMMA MODEL RESULTS
ccm$pred_d_pa<-ccm$mdxmpa
model_mod@data<-data.frame("mod_name"="'Rhone full model'",
		"mod_date"="'05/03/2012'",
		"mod_description"="'best model for Rhone country'",
		"mod_location"="'Rhone'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# Verify the ID in the table model_mod here =6

rescolumns<-c("res_wso1_id" ,
		"res_riversegmentgid" ,		
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(ccm[,c("wso1_id","gid","pred_d_pa")],"res_mod_id"=6)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

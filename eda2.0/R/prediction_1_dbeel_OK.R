# Prediction_1_dbeel.R 
# Prédictions for delta-gamma model
# and importing predictions into the table ccm21.resultmodel
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin, Cédric Briand
###############################################################################

source("EDACCM/init.r")
secteur<-select.list(c("Anglian","Basque","Crepe","France","Ireland","Western","Meuse"),multiple=FALSE,title="Select the country / EMU")
source("EDAcommun/prg/outils/effet.R") 
source("EDAcommun/prg/outils/aide_modele.R") 
source("EDAcommun/prg/outils/f_modele2.R") 
source("EDACCM/prediction_functions.R")
# values for parameters
source("EDACCM/prediction_1_dbeel_parm.R")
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
if(secteur=="Ireland")
{
	source("EDACCM/analyse_22_data_extraction_clc.R")
	ers<-analyse_2_geology(data=ers)
#ers_full<-analyse_2_geology(data=ers_full)
	ccm<-analyse_2_geology(ccm)
	ers$annee<-as.factor(ers$annee)
}
if(secteur=="Meuse"){
	ers$annee<-as.numeric(as.character(ers$annee))
}

detach(package:mgcv)
#Gamma Model -density (result)
load(file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_md_allmodel.RData",sep=""))
md0<-print.aic.glm(resultat=result,nb_model=10,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)[1,1]
md0
form_md<-as.formula(str_c("d~",md0))
form_md
# ers[2007,97]<-0 j'ai un vieux inf...
md<-gam(form_md,data=ers[ers$d>0,],family=Gamma(link=log)) 
md

#Delta Model - presence-absence (result1)
load(file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_mpa_allmodel.RData",sep=""))
mpa0<-print.aic.glm(resultat=result1,nb_model=10,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)[1,1]
mpa0
form_mpa<-as.formula(str_c("d!=0~",mpa0))
form_mpa
mpa<-gam(form_mpa,data=ers,family=binomial())
mpa

#colnames(ers)
#load(file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_md.Rdata"))
#load( file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_mpa.Rdata"))

save(form_md, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_md.Rdata"))
save(form_mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_mpa.Rdata"))
load(file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_md.Rdata"))
load(file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_mpa.Rdata"))

save(md, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"md.Rdata"))
save(mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"mpa.Rdata"))

#NOTE AT THAT STAGE FOR IRELAND, WE HAVE RE-FITTED THE MODELS MANUALLY
#USING MGCV

# load(file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"md.Rdata"))
#load( file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"mpa.Rdata"))
#10 best models
#Delta model -Presence-absence
print.aic.glm(resultat=result1,nb_model=10,delta.aic=20000,kappa=FALSE,nb_digit_aic=1)
#Gamma model -Density
print.aic.glm(resultat=result,nb_model=10,delta.aic=20000,kappa=FALSE,nb_digit_aic=1)
################
# PREDICTIONS
################
#Prediction for Basque, Brittany, Rhone, Western
if(secteur%in%c("Baque","Brittany","Rhone","Western")){
	#ccm<-ccm@data
	form_md
	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=2009,month=6)$pred.set,type='response')
	form_mpa
	ccm$pred_mpa<-predict(mpa,fn_pred.set(mpa,ccm,2009,6)$pred.set,type='response')
	ccm$mdxmpa<-ccm$pred_d*ccm$pred_mpa
	
	ers$pred_d<-predict(md,fn_pred.set(mod=md,data=ers,annee=2009,month=6)$pred.set,type='response')
	form_mpa
	ers$pred_mpa<-predict(mpa,fn_pred.set(mpa,ers,2009,6)$pred.set,type='response')
	ers$mdxmpa<-ers$pred_d*ers$pred_mpa
}else if(secteur=="Western"){
	#ccm<-ccm@data
	form_md
	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=2009,month=9)$pred.set,type='response')
	form_mpa
	ccm$pred_mpa<-predict(mpa,fn_pred.set(mpa,ccm,2009,9)$pred.set,type='response')
	ccm$mdxmpa<-ccm$pred_d*ccm$pred_mpa
	
	ers$pred_d<-predict(md,fn_pred.set(mod=md,data=ers,annee=2009,month=9)$pred.set,type='response')
	form_mpa
	ers$pred_mpa<-predict(mpa,fn_pred.set(mpa,ers,2009,9)$pred.set,type='response')
	ers$mdxmpa<-ers$pred_d*ers$pred_mpa
} else if(secteur=="Ireland"){
	form_md
	data_for_pred<-fn_pred.set(mod=md,data=ccm,annee=2009,month=9,anneeasfactor=TRUE)$pred.set
#	data_for_pred$emu_name_short<-as.character(data_for_pred$emu_name_short)
#	data_for_pred$emu_name_short[data_for_pred$emu_name_short=="GB_Neag"]<-"IE_East"
#	data_for_pred$emu_name_short<-as.factor(data_for_pred$emu_name_short)
	ccm$pred_d<-predict(md,data_for_pred,type='response')
	data_for_pred<-fn_pred.set(mod=mpa,data=ccm,annee="2009",month=9,anneeasfactor=TRUE)$pred.set
#	data_for_pred$emu_name_short<-as.character(data_for_pred$emu_name_short)
#	data_for_pred$emu_name_short[data_for_pred$emu_name_short=="GB_Neag"]<-"IE_East"
	data_for_pred$emu_name_short<-as.factor(data_for_pred$emu_name_short)
	ccm$pred_mpa<-predict(mpa,data_for_pred,type='response')
	ccm$mdxmpa<-ccm$pred_d*ccm$pred_mpa
	# FOR the ers, I don't have the same pb with new levels of factors stepping in....
	ers$pred_d<-predict(md,fn_pred.set(mod=md,data=ers,annee=2009,month=9,anneeasfactor=TRUE)$pred.set,type='response')
	ers$pred_mpa<-predict(mpa,fn_pred.set(mpa,ers,2009,9,anneeasfactor=TRUE)$pred.set,type='response')
	ers$mdxmpa<-ers$pred_d*ers$pred_mpa
} else if(secteur=="Crepe"){
	#annee 100
	#on a selectionné pour ERS que les années >50
	form_md
	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=100)$pred.set,type='response')
	form_mpa
	ccm$pred_mpa<-predict(mpa,fn_pred.set(mpa,ccm,100)$pred.set,type='response')
	ccm$mdxmpa<-ccm$pred_d*ccm$pred_mpa
} else if (secteur=="Anglian"){
	form_md
	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=2010,month=6)$pred.set,type='response')
	#form_mpa
	#ccm$pred_mpa<-rep(1,1212)
	ccm$mdxmpa<-ccm$pred_d
} else if (secteur=="Meuse"){	
	form_md
	data_for_pred<-fn_pred.set(mod=md,data=ccm,annee=2009,month=6,anneeasfactor=TRUE)$pred.set
	data_for_pred$annee<-as.numeric(as.character(data_for_pred$annee))
	ccm$pred_d<-predict(md,data_for_pred,type='response')
	data_for_pred<-fn_pred.set(mod=mpa,data=ccm,annee=2009,month=6,anneeasfactor=TRUE)$pred.set
	data_for_pred$annee<-as.numeric(as.character(data_for_pred$annee))
	ccm$pred_mpa<-predict(mpa,data_for_pred,type='response')
	ccm$mdxmpa<-ccm$pred_d*ccm$pred_mpa
	# FOR the ers, I don't have the same pb with new levels of factors stepping in....
	ers$pred_d<-predict(md,fn_pred.set(mod=md,data=ers,annee=2009,month=6)$pred.set,type='response')
	ers$pred_mpa<-predict(mpa,fn_pred.set(mpa,ers,2009,6)$pred.set,type='response')
	ers$mdxmpa<-ers$pred_d*ers$pred_mpa
}
source(file=paste("EDACCM/prediction_riverwidth_",secteur,".R",sep=""))

# below select "no" in order to not write into the base
# don't run this if you are working with irleland, the predictions for riverwidth have been inserted in the database
if (secteur!="Ireland"){
	source(file=paste("EDACCM/prediction_riverwidth_",secteur,".R",sep=""))
}
# Don't run this directly but check the input parameters into the script
#source("prediction_riverwidth_writedatabase_Brittany.R")TTODO ??
#source("prediction_riverwidth_writedatabase_Rhone.R") TTODO ??
#source("prediction_riverwidth_writedatabase_Basque.R")
#source("prediction_riverwidth_writedatabase_Crepe.R")
#source("prediction_riverwidth_writedatabase_Western.R") # Cedric DONE USE ALSO FOR IRELAND
#source("prediction_riverwidth_writedatabase_Anglian.R")  


if(is.factor(ers$annee))
{
	anneeasfactor<-TRUE
	ers$annee<-as.numeric(as.character(ers$annee))
} else anneeasfactor<-FALSE

#/////////////////////////////////////////////////////////////////////////////#
#Prediction of the model for each year
#and each EMU
#You need to know the river width before !!!!

if(secteur!="Crepe"){
	if (is.factor(ers$annee)){
		years<-unique(ers$annee)[order(unique(ers$annee))]
	}
	if(min(ers$annee)<=1980){
		years<-1980:max(ers$annee)
	}else if(min(ers$annee>1980)){
		years<-min(ers$annee):max(ers$annee)
	}
	NbYear<-length(years)
	ModelYear<-array(0,c(dim(ccm)[1],NbYear)) 
	# prediction for densities per river segment (lines) and year(columns)
	ModelYearS<-array(0,c(dim(ccm)[1],NbYear)) 
	# this is the calculation for the surface (S), so it will give us abundances per wso1 and year
}
# Note that these matrix are empty until we calculate and insert the density and abundance data on it
if(secteur=="Ireland"){
	years<-years[-2] # remove 1992
}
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
for (i in 1:NbYear){
	year<-years[i]
	ccm$pred_d<-predict(md,fn_pred.set(mod=md,data=ccm,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
	if (secteur !="Anglian"){
		ccm$pred_pa<-predict(mpa,fn_pred.set(mod=mpa,data=ccm,annee=year,anneeasfactor=anneeasfactor)$pred.set,type='response')
	} else 	ccm$pred_pa<-1
	ccm$pred_d_pa<-ccm$pred_d*ccm$pred_pa
	ModelYear[,i]<-ccm$pred_d_pa
	if(secteur=="Crepe"){
		ModelYearS[,i]<-ccm$pred_d_pa*ccm$riverareakm
	} else {
		if(secteur%in%c("Anglian","Basque","Brittany","Rhone","Western","Ireland","Meuse")){
			ModelYearS[,i]<-ccm$pred_d_pa/100*ccm$riverarea  # per 100m2
		}
	}
}

ModelYearCCM<-cbind(ccm,ModelYear) # to know to which wso correspond the above calculated data
save(ModelYearCCM,file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCM",secteur,".RData",sep=""))
ModelYearCCMS<-cbind(ccm,ModelYearS)
save(ModelYearCCMS,file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCMS",secteur,".RData",sep=""))
# correction par Cédric fin août pour récupérer les valeurs correctes
# load(file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCM",secteur,".RData",sep=""))
# load(file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCMS",secteur,".RData",sep=""))
# ModelYear<-ModelYearCCM[,as.character(1:71)]
#ModelYearS<-ModelYearCCMS[,as.character(1:71)]
#ModelYear<-ModelYear/10^4# *100/10^6 # le 100 n'avait rien à faire là, et c'est des km
#ModelYearS<-ModelYearS/10^4
#Total number of Yellow eel per year
par(las=1)
x11()
#par("mar"=c(5.1,4.1,4.1,2.1))
plot(colSums(ModelYearS,na.rm=TRUE),type="l",cex=0.8,xaxt="n",ylab="Number of yellow eel",xlab="Years",las=3)
points(colSums(ModelYearS,na.rm=TRUE),type="p",las=1,cex=0.8,pch="+")
axis(1, at=1:dim(ModelYearS)[2],labels = as.character(years),cex.lab=0.65)
x11()
barplot(colSums(ModelYearS,na.rm=TRUE))
barplot(colSums(ModelYearS,na.rm=TRUE)*0.05,add=TRUE,col="blue")

#Total number of Silver eel per year
x11(width=7.5,height=5);
par(mar=c(2.5,4,1,1))
plot(colSums(ModelYearS,na.rm=TRUE)*0.05,col="blue",type="l",ylab="Number of silver eel",xaxt="n",xlab="",las=2)
points(colSums(ModelYearS,na.rm=TRUE)*0.05,type="p",las=1,cex=0.8,pch="+",col="darkblue")
axis(1, at=1:dim(ModelYearS,na.rm=TRUE)[2],labels = as.character(min(ers$annee):max(ers$annee),cex.lab=0.65))
#Number of yellow eel per 100m²
x11(width=7.5,height=5);
par(mar=c(2.5,4,1,1))
plot(100*colSums(ModelYearS,na.rm=TRUE)/sum(ccm$riverarea,na.rm=TRUE),type="l",col="black",ylab=iconv("Nb of Yellow eel per 100m²","UTF8"))
#Number of silver eel per 100 m²
x11()
plot(100*colSums(ModelYearS,na.rm=TRUE)*0.05/sum(ccm$riverarea),type="l",col="blue",ylab=iconv("Nb of Silver eel per 100m²","UTF8"))
N_yellow_eel<-colSums(ModelYearS,na.rm=TRUE)
save(N_yellow_eel, file=paste(datawd,"/dataEDAccm/predictions/Nyelloweel",secteur,".RData",sep=""))

# source("EDACCM/prediction_1_dbeel_parm.R")

if (secteur!="Crepe") {
	#Bcurrent for the year 2010 with wsilver as a fix value . We can calculate it from the model, but it's the only parameter we can calculate
	# because to calculate Bbest and Bpristine from Bcurrent it's necessary to know the anthropogenic mortalities for yellow and silver eel. 
	Bcurrent<-colSums(ModelYearS,na.rm=TRUE)[dim(ModelYearS)[2]]*0.05*wsilver-ysilver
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
if(secteur%in%c("Crepe","Brittany","Rhone","Basque","Meuse")){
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
if(secteur%in%c("Western","Ireland")){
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
		if(secteur%in%c("Anglian","Basque","Brittany","Rhone","Western","Ireland","Meuse")){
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
	Bbest<-colSums(ModelYear0S,na.rm=T)*0.05*wsilver+
			yglass*(wsilver/wyellow)*exp(-M*Lifespan)+
			yyellow*(wsilver/wyellow)*exp(-M*(Lifespan-Lyellow))
	print(Bbest[length(Bbest)])
}

#////////////////////////////////////////////////
#Bpristine for Anglian, Basque, Brittany, Ireland, Rhone, Western 
if (secteur=="Anglian") {
	years<-1981:1985 # not enough years there
} else {
	years<-1980:min(ers$annee)
}
if(secteur%in%c("Western","Ireland")){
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

# Détermination de Thershold



#presence-absence model
#Change the Threshold
#Threshold :Basque=0.5, Brittany=0.68
if(secteur=="Basque"){ threshold=0.5 }
if(secteur=="Brittany"){ threshold=0.68 }
if(secteur=="Crepe"){ threshold=0.4 }
if(secteur=="Western"){ threshold=0.6 }
if(secteur=="Ireland"){ threshold=0.6 }
if(secteur=="Rhone"){ threshold=0.4 }
if(secteur=="Meuse"){ 
	threshold=0.4 
	gamcheck2(mod=mpa,threshold=threshold,secteur="Meuse")
}

#Density model
gamcheck(density_model=md)
graphics.off()


#Durbin-Watson to test the autocorrelation of the residuals.#dwtest library(lmtest) 
# d = 2 indicates no autocorrelation. The value of d always lies between 0 and 4. If the Durbin–Watson statistic is substantially less than 2, there is evidence of positive serial correlation. As a rough rule of thumb, if Durbin–Watson is less than 1.0, there may be cause for alarm.
durbinWatsonTest(residuals(mpa))
durbinWatsonTest(residuals(md))

#Graphical results for partial autocorrelation of residuals
#acf autocorrelation function and pacf partial autocorrelation function
x11()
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

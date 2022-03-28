# CalculMortalite.R
#  to describe the script file
# EDA2.1 
# Created 27 avr. 2012
# ONEMA, IAV, IRSTEA
# Author: Celine.Jouanin
###############################################################################

source("EDACCM/init.r")
source("EDARHT/function_PATE.R")
library(RColorBrewer)
load(file=str_c(datawd,"/dataEDArht/baseEdaRHTpate.Rdata"))
tablelength<-round(tapply(baseEdaRHTpate@data$length_km[!is.na(baseEdaRHTpate@data$bv)],baseEdaRHTpate@data$bv[!is.na(baseEdaRHTpate@data$bv)],sum),2)
tablepred<-round(tapply(baseEdaRHTpate@data$pred[!is.na(baseEdaRHTpate@data$bv)],baseEdaRHTpate@data$bv[!is.na(baseEdaRHTpate@data$bv)],sum),2)
baseEdaRHTpate@data$predinit<-baseEdaRHTpate@data$pred
baseEdaRHTpate@data$pred<-(baseEdaRHTpate@data$length_km*tablepred[baseEdaRHTpate@data$bv])/tablelength[baseEdaRHTpate@data$bv]

baseEdaRHTpatedebit<-new("BaseEdaRHTpatedebit",
		baseODBC="baseODBCrht",
		schema="rht",
		table="pate_debit_classe",
		prkey="id_drain",
		zonegeo="France")
baseEdaRHTpatedebit<-loaddb(baseEdaRHTpatedebit)
Qrate<-baseEdaRHTpatedebit@datapatedebit
pate<-baseEdaRHTpate@datapate
MortaliteOuvrage<-calculMortaliteOuvrage(Qmodule=baseEdaRHTpate@datapate$module,
		Qequipement=baseEdaRHTpate@datapate$q_equipement,
		alphai=cbind(Qrate$q75_rht[match(pate$bv,Qrate$bv)],Qrate$q90_rht[match(pate$bv,Qrate$bv)],Qrate$q95_rht[match(pate$bv,Qrate$bv)],Qrate$q975_rht[match(pate$bv,Qrate$bv)],Qrate$q99_rht[match(pate$bv,Qrate$bv)]),
		delta=cbind(c(-2.4,8.7877),c(-2.400580,5.767987),c(-4.558, 7)),
		tau=cbind(min(baseEdaRHTpate@datapate$mortalite70cm)/100,baseEdaRHTpate@datapate$mortalite70cm/100,max(baseEdaRHTpate@datapate$mortalite70cm)/100))
baseEdaRHTpate@datapate$mortalite<-MortaliteOuvrage[,2]
baseEdaRHTpate@datapate$mortalitefavorable<-MortaliteOuvrage[,1]
baseEdaRHTpate@datapate$mortalitedefavorable<-MortaliteOuvrage[,3]

baseEdaRHTpate@datapate$bv[baseEdaRHTpate@datapate$id_drain%in%upstream_iddrain(118663)]<-"GavePau"
baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(118663)]<-"GavePau"
baseEdaRHTpate@data<-baseEdaRHTpate@data[baseEdaRHTpate@data$bv=="GavePau"&!is.na(baseEdaRHTpate@data$bv),]


baseEdaRHTpate@datapate$bv[baseEdaRHTpate@datapate$id_drain%in%upstream_iddrain(118978)]<-"Nive"
baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(118978)]<-"Nive"
baseEdaRHTpate@data<-baseEdaRHTpate@data[baseEdaRHTpate@data$bv=="Nive"&!is.na(baseEdaRHTpate@data$bv),]

t1<-Sys.time()
baseEdaRHTpate<-segment_mortality(baseEdaRHTpate)
print(Sys.time()-t1)



#baseEdaRHTpateini<-baseEdaRHTpate
#baseEdaRHTpate<-baseEdaRHTpateini
#baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(300248)]<-"Bresle1"
#baseEdaRHTpate@data<-baseEdaRHTpate@data[baseEdaRHTpate@data$bv=="Bresle1"&!is.na(baseEdaRHTpate@data$bv),]
#baseEdaRHTpate@datapate<-baseEdaRHTpate@datapate[baseEdaRHTpate@datapate$id_drain%in%baseEdaRHTpate@data$id_drain,]
#baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(300041)]<-"Bresle2"
#baseEdaRHTpate@data<-baseEdaRHTpate@data[baseEdaRHTpate@data$bv=="Bresle1"&!is.na(baseEdaRHTpate@data$bv),]
#baseEdaRHTpate@datapate<-baseEdaRHTpate@datapate[baseEdaRHTpate@datapate$id_drain%in%baseEdaRHTpate@data$id_drain,]
#

x11();map(baseEdaRHTpate,bv="GavePau",id_roe=NULL,typesortie=1)
x11();map(baseEdaRHTpate,bv="GavePau",id_roe=NULL,typesortie=2)
x11();map(baseEdaRHTpate,bv="Nive",id_roe=NULL,typesortie=1)
x11();map(baseEdaRHTpate,bv="Nive",id_roe=NULL,typesortie=2)

#x11();map(baseEdaRHTpate,bv="Adour2",id_roe="ROE33564")
#x11();map(baseEdaRHTpate,bv="Adour2",id_roe=NULL,typesortie=1)
#x11();map(baseEdaRHTpate,bv="Adour2",id_roe=NULL,typesortie=2)
#
#x11();map(baseEdaRHTpate,bv="Bresle1",id_roe="ROE39277")
#x11();map(baseEdaRHTpate,bv="Bresle1",id_roe=NULL,typesortie=1)
#x11();map(baseEdaRHTpate,bv="Bresle1",id_roe=NULL,typesortie=2)
#x11();map(baseEdaRHTpate,bv="Bresle2",id_roe="ROE34300")
#x11();map(baseEdaRHTpate,bv="Bresle2",id_roe="ROE39277")
#x11();map(baseEdaRHTpate,bv="Bresle2",id_roe=NULL,typesortie=1)
#x11();map(baseEdaRHTpate,bv="Bresle2",id_roe=NULL,typesortie=2)


mort<-1-baseEdaRHTpate@data$survie_finale_par_segment
mort[is.na(mort)]<-0
baseEdaRHTpate@data$mortalite_totale<-mort*baseEdaRHTpate@data$pred

baseEdaRHTpate@datapate$idamont<-rep(0,nrow(baseEdaRHTpate@datapate))
for(i in 1:nrow(baseEdaRHTpate@datapate)){
baseEdaRHTpate@datapate$idamont[i]<-upstream_iddrain(baseEdaRHTpate@datapate$id_drain[i])[3]
}
baseEdaRHTpate@datapate$survie_finale<-rep(NA,nrow(baseEdaRHTpate@datapate))
for(i in 1:nrow(baseEdaRHTpate@datapate)){
baseEdaRHTpate@datapate$survie_finale[i]<- baseEdaRHTpate@data[baseEdaRHTpate@data$id_drain%in%baseEdaRHTpate@datapate$idamont[i],"survie_finale_par_segment"]
}
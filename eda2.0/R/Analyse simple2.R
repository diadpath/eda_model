
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################
#Analyse ers

source("EDACCM/init.r")
#load(file=paste(datawd,"/dataEDAccm/ers_full.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers_full3.RData",sep=""))


ers<-ers_full


























#///////
lsm=expand.grid(code_station=unique(rhp$code_station),annee=unique(rhp[rhp$annee>1982,"annee"]))
lsm$p=(predict(modele_n,newdata=lsm,type="response"))
lsm$se=predict(modele,newdata=lsm,type="response",se.fit=TRUE)$se.fit
lsmeans=tapply(exp(lsm$p),lsm$annee,mean)
lsmeans_n=data.frame(cat_annee=names(lsmeans),lsm=as.numeric(lsmeans))





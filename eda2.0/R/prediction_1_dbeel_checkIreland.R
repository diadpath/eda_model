# Prediction_1_dbeel_checkIreland.R 
# draft for checkin the model with mgcv
# you should run the model prediction1_dbeel_OK up till line 80 
# as we are using the results from the previous model
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin, Cédric Briand
###############################################################################

source("EDACCM/init.r")
secteur<-select.list(c("Anglian","Basque","Crepe","France","Ireland","Western"),multiple=FALSE,title="Select the country / EMU")
source("EDAcommun/prg/outils/effet.R") 
source("EDAcommun/prg/outils/aide_modele.R") 
source("EDAcommun/prg/outils/f_modele2.R") 
source("EDACCM/prediction_functions.R")
library(stringr)
library(ggplot2)
library(car)
require(mgcv)

#**********************************************************#
#     Downloading all the necessary data                   #
#**********************************************************#

load(file=paste(datawd,"/dataEDAccm/ccm",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers_full",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_mpa_allmodel.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/predictions/",secteur,"_md_allmodel.RData",sep=""))
ers<-ers[-c(140,422,821)]

#Gamma Model -density (result)
md0<-print.aic.glm(resultat=result,nb_model=1,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)[1,1]
md0<-gsub(", 3","",md0) # this is for mgcv
form_md<-as.formula(str_c("d~",md0))

form_md
#manual edit of the model
form_md<-as.formula("d ~ as.factor(annee) + emu_name_short+ s(p_non_calc_surf) + s(slope_mean) + 
		s(distance_sea) + s(p_agricultural)")
md<-gam(form_md,data=ers[ers$d>0,],family=Gamma(link=log))
anova(md)
AIC(md) #3486
plot(md)
summary(md)
gam.check(md)
x11()
par(mfrow=c(2,2))
qqnorm(residuals(md),pch=19,cex=.3)
qq.gam(md,pch=19,cex=.3)
qq.gam(md,rep=100,level=.9)
qq.gam(md,rep=100,level=1,type="pearson",pch=19,cex=.2)

x11()
E<-resid(md,type="response")
boxplot(E~ers[ers$d>0,"emu_name_short"])


save(md, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"md.Rdata"))
save(form_md, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_md.Rdata"))



# Same for presence absence
#Delta Model - presence-absence (result1)

mpa0<-print.aic.glm(resultat=result1,nb_model=1,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)[1,1]
mpa0<-gsub(", 3","",mpa0) # this is for mgcv

form_mpa<-as.formula(str_c("d!=0~",mpa0))
form_mpa
mpa<-gam(form_mpa,data=ers,family=binomial())
AIC(mpa)# 1828
summary(mpa)
gam.check(mpa)
x11()
par(mfrow=c(2,2))
qqnorm(residuals(mpa),pch=19,cex=.3)
qq.gam(mpa,pch=19,cex=.3)
qq.gam(mpa,rep=100,level=.9)
qq.gam(mpa,rep=100,level=1,type="pearson",pch=19,cex=.2)
save(mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"mpa.Rdata"))
save(form_mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_mpa.Rdata"))

#############################
##messing with model elvira##
#############################

# Same for presence absence
#Delta Model - presence-absence (result1)

mpa0<-print.aic.glm(resultat=result1,nb_model=1,delta.aic=20000,kappa=FALSE,
		nb_digit_aic=1)[1,1]
mpa0<-gsub(", 3","",mpa0) # this is for mgcv

form_mpa<-as.formula(str_c("d!=0~",mpa0))
form_mpa
#manual edit
mpa<-gam(d != 0 ~ s(annee) + emu_name_short + s(p_non_calc_surf) + 
s(elev_mean) + s(distance_sea) + s(p_agricultural),data=ers,family=binomial())
AIC(mpa)# 1828 (with month)(1838 without month)
#deviance explained = 23.1% with mont, 22.7% without
summary(mpa)
gam.check(mpa)
x11()
par(mfrow=c(2,2))
qqnorm(residuals(mpa),pch=19,cex=.3)
qq.gam(mpa,pch=19,cex=.3)
qq.gam(mpa,rep=100,level=.9)
qq.gam(mpa,rep=100,level=1,type="pearson",pch=19,cex=.2)
save(mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"mpa.Rdata"))
save(form_mpa, file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_mpa.Rdata"))

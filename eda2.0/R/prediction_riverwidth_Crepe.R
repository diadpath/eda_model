# River width for Crepe EMU
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

##############################################
# LARGEURS DE COURS D'EAU
##############################################

## see analyse_92_river_width_computation_emu_model.R line 31 for basque country
## loading prediction model for france
#load(file=str_c(datawd,"/dataEDAccm/predictions/riverwidthmodel",".Rdata")) # 




#The width  (in m) of a reach is calculated with the formulae proposed by McGinnity et al. (in prep)
#W=10^0.22734*csa^0.20042*sh^0.25939-1
#Where csa is the cumulative streaming area (in ha) at the downstream part of the reach 
#and sh the Shreve index.

#width km
#length=shape_length km
#up_area km²  --> *100 pour mettre en ha
#shape_leng --> m
ccm$riverwidth<-(10^0.22734)*((ccm$up_area*100)^0.20045)*(ccm$shree^0.25939)-1  #m   # moyenne 18m OK c'est des m
#ccm$riverwidth[ccm$shree==1]<-0.8  #visiblement Patrick n'a pas fixé les width avec les shreve= à 0.8m
ccm$riverarea<-ccm$riverwidth*(1000*ccm$shape_leng) #m*1000*km (reach length is fixed at 1m) -->m² 
ccm$riverareakm<-ccm$riverarea/10^6
sum(ccm$riverareakm)

ccm$riverareakm<-ccm$surface
ccm$riverarea<-ccm$surface*10^6

##Pour vérification avec ccm la somme doit être égale à 40000 (km²)
#sum(max(ccm$up_area[ccm$wso_id=="39825"]),max(ccm$up_area[ccm$wso_id=="39844"]),
#		max(ccm$up_area[ccm$wso_id=="39862"]),max(ccm$up_area[ccm$wso_id=="39865"]),
#		max(ccm$up_area[ccm$wso_id=="39966"]))

#Ci-dessous modèle problèmatique pour valeur élevées de shree et up_area pour la CCM
#ers$lac<-rep(0,dim(ers)[1])
#ers$lac[ers$width==1]<-1
#
##si considère que width est en km (min(width)=6.7m)
#lm1<-lm(log(width)~shree+up_area,data=ers[ers$lac==0,])
#pred.lm1<-exp(predict.lm(lm1,newdata=ers[ers$lac==0,],type="response"))
#cor(pred.lm1,ers$width[ers$lac==0])
#x11();plot(pred.lm1~ers$width[ers$lac==0],xlim=c(0,max(ers$width[ers$lac==0])),ylim=c(0,max(pred.lm1)))
#ers$test[ers$lac==0]<-pred.lm1
#
##Prediction
#pred.ccm<-exp(predict.lm(lm1,newdata=ccm,type="response"))
#ccm$width<-pred.ccm
#ccm$riverarea<-pred.ccm*ccm$shape_leng*10^3   #m * m
#ccm$riverareakm<-ccm$riverarea*10^6   #m²

ccm$nb_eel_per_segment<-ccm$mdxmpa*ccm$riverareakm  # en ang/km² 
print("total number of yellow eel")
print(sum(ccm$nb_eel_per_segment)) # 317903
print("total number of silver eel")
print(sum(ccm$nb_eel_per_segment)*0.05) # 317903
print("total water surface (km²)")
print(sum(ccm$riverareakm)) # water surface area in km2
print("number of silver eel per 100 m²")
#print(100*sum(ccm$nb_eel_per_segment)*0.05/sum(ccm$riverarea)) # 0.33 anguille argentée pour 100 m²
print(100*sum(ccm$nb_eel_per_segment)*0.05/(sum(ccm$riverarea)))
print("number of yellow eel per 100 m²")
#print(100*sum(ccm$nb_eel_per_segment)/sum(ccm$riverarea)))  # 6.6 anguille jaune / 100 m² densite moyenne predite
print(100*sum(ccm$nb_eel_per_segment)/(sum(ccm$riverarea)))

#.....................................................................................
#Comparaison Nbeel Crepe-EDA
#Total number of eel per year for Crepe

load(file=paste(datawd,"/dataEDAccm/electroFishingOmnicient_Crepe.RData",sep=""))
tapply(ccmtest$nbEel,ccmtest$year,sum)
x11();plot(tapply(ccmtest$nbEel,ccmtest$year,sum)[51:149],xaxt="n",type="l",lwd=2)
points(colSums(ModelYearS),col="blue",type="l",lwd=2)
axis(1, at=1:dim(ModelYearS)[2],labels = as.character(min(ers$annee):max(ers$annee),cex.lab=0.65))

x11();plot(colSums(ModelYearS)/tapply(ccmtest$nbEel,ccmtest$year,sum)[51:149],xaxt="n",ylab="Nbeel EDA prediction/Nb eel Crepe",lwd=2)
abline(h=0.5)
axis(1, at=1:dim(ModelYearS)[2],labels = as.character(min(ers$annee):max(ers$annee),cex.lab=0.65))

moy<-mean(colSums(ModelYearS)/tapply(ccmtest$nbEel,ccmtest$year,sum)[51:149])
x11(width=7.5,height=5);
par(mar=c(2.5,4,1,1))
plot(tapply(ccmtest$nbEel,ccmtest$year,sum)[51:149],xaxt="n",lwd=2,type="l",ylab="Ncurrent")
points(colSums(ModelYearS)/moy,col="blue",type="l",lwd=2)
axis(1, at=1:dim(ModelYearS)[2],labels = as.character(min(ers$annee):max(ers$annee),cex.lab=0.65))


ccmtest$id<-paste(ccmtest$wso_id,ccmtest$wso1_id)
ccm$id<-paste(ccm$wso_id,ccm$wso1_id)
ccmtest<-ccmtest[ccmtest$year==100,]
a<-merge(ccm,ccmtest,all.x=T)
a$diff<-a$nbEel-a$nb_eel_per_segment
x11();boxplot(a$diff~as.factor(a$estuary))
x11();boxplot(a$diff~as.factor(a$lake))
x11();boxplot(a$nb_eel_per_segment[as.factor(a$estuary)=="true"],a$nbEel[as.factor(a$estuary)=="true"],names=c("EDA","Crepe"),main="Nb eel in estuary")
x11();boxplot(a$nb_eel_per_segment[as.factor(a$lake)=="true"],a$nbEel[as.factor(a$lake)=="true"],names=c("EDA","Crepe"),main="Nb eel in lake")
x11();boxplot(a$nb_eel_per_segment,a$nbEel,names=c("EDA","Crepe"),main="Nb of eels")
x11();boxplot(a$nb_eel_per_segment[a$lake=="false"&a$estuary=="false"],a$nbEel[a$lake=="false"&a$estuary=="false"],names=c("EDA","Crepe"),main="Nb eel in river stretches")

a$X<-mean(c(a$xDown,a$xUp))
a$Y<-mean(c(a$yDown,a$yUp))

library(sp)

a.xy = a[c("X", "Y")]
coordinates(a.xy) <- ~X+Y
gridded(a) <- TRUE



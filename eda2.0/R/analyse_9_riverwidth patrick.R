# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################

#op_cs_largeurlameeau ~ UGA
x11()
par(mar=c(8.5,2.2,1,1))
boxplot(ers$op_cs_largeurlameeau~ers$uga,las=2)

#up_area ~ UGA
x11()
par(mar=c(8.5,3.5,1,1))
boxplot(ers$up_area~ers$uga,las=2)

#up_area ~ strahler
x11()
par(mar=c(8.5,3.5,1,1))
boxplot(ers$up_area~ers$strahler,las=2)

#up_catchment_area ~ strahler
x11()
par(mar=c(8.5,3.5,1,1))
boxplot(ers$up_catchment_area~ers$strahler,las=2)

#up_area
x11()
boxplot(ccm$up_area,ers$up_area,las=2)

#up_catchment_area ~UGA
x11()
par(mar=c(8.5,2.2,1,1))
boxplot(ers$up_catchment_area~ers$uga,las=2)

load(file=paste(datawd,"/dataEDAccm/ers2.RData",sep=""))
#ers<-simple
#vect=c("catchment_area","art_11_13","art_14","arable_21","permcrop_22","pasture_23","hetagr_24","forest_31","natural_32_33","wetlands_4","inwat_51","marwat_52")
#vectup=paste("up_",vect,sep="")
#for (i in 1:length(vect)){
#	ers[ers$strahler==1,vectup[i]]<-ers[ers$strahler==1,vect[i]]
#}
# data selection
ers0<-subset(ers,(!is.na(ers$op_cs_largeurlameeau)&
					ers$op_cs_largeurlameeau!=0&
					ers$op_cs_largeurlameeau!=999&
					!is.na(ers$up_area)))
					
					
 #########################

 
 
 
 
 # PL models
lmPL1=lm(log(op_cs_largeurlameeau)~ log(up_area), data=ers0,  
   subset=  op_cs_largeurlameeau>1)
summary(lmPL1)
AIC(lmPL1)
plot(lmPL1)
pred<-predict(lmPL1,  interval="prediction")

 # PL models
lmPL2=lm(log(op_cs_largeurlameeau)~ uga+ log(up_area), data=ers0, 
  subset=  op_cs_largeurlameeau>1)
summary(lmPL2)
AIC(lmPL2)
plot(lmPL2) 



# préparation d'un fichier avec les médianes par station
ers0_station=data.frame(st_id=unique(ers0$st_id), 
  st_cs_largeurlameeau=NA , st_up_area =NA, st_uga=ers0[1,'uga'])


for (i in 1:nrow(ers_station)) {
  sel=ers0$st_id==ers_station$st_id[i]
       
  ers0_station[i,'st_cs_largeurlameeau']= median(ers0[sel,'op_cs_largeurlameeau'])
  ers0_station[i,'st_up_area']= median(ers0[sel,'up_area'])
  ers0_station[i,'st_uga']= as.factor(unique(ers0[sel,'uga']))
}

####revu par Céline
ers_station<-ers0_station ### A VOIR !!!
for (i in 1:nrow(ers_station)) {
	sel=ers0$st_id==ers_station$st_id[i]
	
	ers0_station[i,'st_cs_largeurlameeau']= median(ers0[sel,'op_cs_largeurlameeau'])
	ers0_station[i,'st_up_area']= median(ers0[sel,'up_area'])
	ers0_station[i,'st_uga']= unique(ers0[sel,'uga'])
}
save(ers0_station,file=paste(datawd,"/dataEDAccm/ers0_station.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers0_station.RData",sep=""))
#######

#Suppression des points 06840051 et 0547C025
#compte tenu de leur projection sur la CCM ou de problèmes de largeur de lame d'eau sans doute fausse
ers0_station2<-ers0_station[!(ers0_station$st_id %in% c("06840051","0547C025")),]
ers0_station[ers0_station$st_up_area>40000,]

ers0_station<-ers0_station2

## modèle avec intercepts differents par UGA
lmPL3=lm(log(st_cs_largeurlameeau)~  log(st_up_area), 
  data=ers0_station, subset=  st_cs_largeurlameeau>0)
summary(lmPL3)
AIC(lmPL3)
summary(lm(ers0_station$st_cs_lar.
geurlameeau~exp(lmPL3$fitted)))
#plot(lmPL3)
#ypredit<-lmPL3$coefficients[[2]]*log(st_up_catchment_area)+lmPL3$coefficients[[1]]

## modèle avec intercept differents
lmPL4=lm(log(st_cs_largeurlameeau)~ st_uga + log(st_up_area), 
  data=ers0_station, subset=  st_cs_largeurlameeau>0)
summary(lmPL4)
AIC(lmPL4)
#plot(lmPL4) 

## lmPL4 est mieux mais sans nettoyage de la base je prendrais lmPL3 comme premier application

## modele avec racine carrée de la surface
lmPL5=lm(st_cs_largeurlameeau~  sqrt(st_up_area)-1  , 
  data=ers0_station, subset=  st_cs_largeurlameeau>0)
summary(lmPL5)
AIC(lmPL5)
summary(lm(ers0_station$st_cs_largeurlameeau~lmPL5$fitted))


## illustration des resultats
newData4= expand.grid(
  st_up_area =seq(min(ers0_station$st_up_area), 
  max(ers0_station$st_up_area), length.out=100), 
  st_uga = levels(ers0_station$st_uga))
newData4$st_cs_largeurlameeau= exp(predict(lmPL4,newdata=newData4, type=('response')))


newData3= data.frame(
  st_up_area =seq(min(ers0_station$st_up_area), 
  max(ers0_station$st_up_area), length.out=100))
newData3$st_cs_largeurlameeau_lmPL3= exp(predict(lmPL3,newdata=newData3, type=('response')))
newData3$st_cs_largeurlameeau_theo=  predict(lmPL5,newdata=newData3, type=('response'))

xyplot(st_cs_largeurlameeau~st_up_area, groups=st_uga,
  data=newData3, type='l', 
  auto.key = list(x = 0.05, y = 0.95))
## c'est là que cela plante
lines(newData3$st_up_area, newData3$st_cs_largeurlameeau_lmPL3)

###revu par celine
xyplot(log(st_cs_largeurlameeau)~log(st_up_area), groups=st_uga,
		data=ers0_station, type='p', 
		auto.key = list(x = 0.05, y = 0.95))
plot(log(st_cs_largeurlameeau)~log(st_up_area),data=ers0_station)
lines(newData3$st_up_area,newData3$st_cs_largeurlameeau_lmPL3,col="red")
abline(lm(log(ers0_station$st_cs_largeurlameeau)~log(ers0_station$st_up_area)))
abline(lm(log(ers0_station$st_cs_largeurlameeau)~(log(ers0_station$st_up_area)+ers0_station$st_uga)))

x11()
plot(st_cs_largeurlameeau~st_up_area,data=ers0_station)
abline(lm(ers0_station$st_cs_largeurlameeau~ers0_station$st_up_area))


#######

legend(locator(1),c("sans 2 points","avec les points"),lty=c(1,1),col=c("blue","red"),bty="n",merge=T,cex=0.8)

# comparaison modele 
plot(newData3$st_up_catchment_area, newData3$st_cs_largeurlameeau_theo, type='l')
lines(  newData3$st_up_catchment_area, newData3$st_cs_largeurlameeau_lmPL3)
points(ers0_station$st_up_catchment_area, ers0_station$st_cs_largeurlameeau)
## tout est tiré par deux points avec des surfaces tres importantes
#---------------------------------------------------------

par(mfrow=c(4,2))
for  (ugaName in  levels(ers0_station$st_uga))  {
print(ugaName)
thisData= ers0_station[ers0_station$st_uga==ugaName,]
plot(log(st_cs_largeurlameeau)~  log(st_up_catchment_area),
data=thisData,  main=ugaName) 
lines(predict(loess(log(st_cs_largeurlameeau)~  log(st_up_catchment_area),
data=thisData,subset=  st_cs_largeurlameeau>0, span=.75)),
col='red')

}



xyplot( log(st_cs_largeurlameeau)~  log(st_up_catchment_area), groups=st_uga,
  data=ers0_station,     subset=  st_cs_largeurlameeau>0,
  panel = panel.superpose, 
  type = c("p", "smooth"), span=.75)  

ugaName="Garonne"
xyplot( log(op_cs_largeurlameeau)~  log(up_catchment_area), groups=uga,
  data=ers0[ers0$uga==ugaName,], 
  panel = panel.superpose, 
  type = c("p", "smooth"), span=.75,
   main=ugaName)  

   subset=  op_cs_largeurlameeau>0
  ers0[ers0$uga==ugaName,c('st_id','up_catchment_area','op_cs_largeurlameeau')]
  
  
  
  
###################################################################################"
#  aprtir de la c'est plus moi					
					
					
					
					
					
					
					
					
					
					
					
					
					
					
					
# variable tranfo
ers0$sqrt_up_catchment_area=sqrt(ers0$up_catchment_area)
ers0$lsqrt_up_catchment_area=log(sqrt(ers0$up_catchment_area))
ers0$lop_cs_largeurlameeau=log(ers0$op_cs_largeurlameeau)
summary(ers0$op_cs_largeurlameeau)
hist(ers0$op_cs_largeurlameeau)
sum(ers0$op_cs_largeurlameeau==0)
summary(ers0$up_catchment_area)
vue<-ers0[is.na(ers0$up_catchment_area),]
edit(vue)
plot(log(ers0$op_cs_largeurlameeau), log(sqrt(ers0$up_catchment_area)))

# some plots
library(ggplot2)
g<-ggplot(ers0,aes(x=ers0$op_cs_largeurlameeau,y=ers0$sqrt_up_catchment_area))
g1<-g+geom_hex()+scale_y_log() +scale_x_log() 
print(g1)
g2<-g+geom_point(alpha=0.2)
g2+stat_smooth(method=lm)+scale_y_log() +scale_x_log() 

# first model
lm0<-lm(op_cs_largeurlameeau~sqrt_up_catchment_area,data=ers0)	
summary(lm0)
plot(lm0)


# model on log transformed data
lm1<-lm(lop_cs_largeurlameeau~lsqrt_up_catchment_area,data=ers0)	
summary(lm1)
plot(lm1)
pred<-predict(lm1,  interval="prediction")


plot(ers0$sqrt_up_catchment_area,ers0$op_cs_largeurlameeau)
points(ers0$sqrt_up_catchment_area,exp(pred[,2]),col="green")
points(ers0$lsqrt_up_catchment_area,exp(pred[,3]),col="green")

pred<-predict(lm0,  interval="prediction")
plot(ers0$op_cs_largeurlameeau,ers0$sqrt_up_catchment_area)
points(pred[,2],ers0$sqrt_up_catchment_area,col="green")
points(pred[,3],ers0$lsqrt_up_catchment_area,col="green")

library(aplpack)
slider.bootstrap.lm.plot(ers0$lop_cs_largeurlameeau, ers0$lsqrt_up_catchment_area)
library(boot)
#stratist=lm(lop_cs_largeurlameeau~lsqrt_up_catchment_area,data=ers0)	
r<-boot(data=ers0, statistic=function(data=ers0,i){
			statist=lm(lop_cs_largeurlameeau~lsqrt_up_catchment_area,data=ers0[i,])
			coefficients(summary(statist))},
		R=100)
boot.ci(r)		# 95% ci 33.5 => 40

lm3<-lm(op_cs_largeurlameeau~sqrt_up_catchment_area+cum_len,data=ers0)	
summary(lm3)

lm4<-lm(op_cs_largeurlameeau~sqrt_up_catchment_area+cum_len+rain_mean+area_cd,data=ers0)	
summary(lm4)


lm5<-lm(op_cs_largeurlameeau~sqrt_up_catchment_area+cum_len+area_cd,data=ers0)	
summary(lm5)
library(gam)

plot(ers0$cum_len,ers0$op_cs_largeurlameeau)
plot(ers0$slope_mean,ers0$op_cs_largeurlameeau)
plot(log(ers0$op_cs_largeurlameeau),log(ers0$cum_len))
plot(ers0$cum_len,ers0$up_catchment_area)

library(gam)
gam1<-gam(op_cs_largeurlameeau~s(sqrt_up_catchment_area)+s(cum_len)+area_cd+s(slope_mean),family=Gamma(link="log"),data=ers0)
plot(gam1,ask=TRUE)
cor(ers0$sqrt_up_catchment_area,ers0$cum_len)
cor(ers0$sqrt_up_catchment_area,ers0$slope_mean)
cor(ers0$cum_len,ers0$slope_mean)
# Les deux variables sont corrélées, il vaut mieux garger catchment arean l'autre il y a des sauts bizarres

gam2<-gam(op_cs_largeurlameeau~s(sqrt_up_catchment_area)+area_cd+s(slope_mean),family=Gamma(link="log"),data=ers0)
summary(gam2)

gam3<-gam(op_cs_largeurlameeau~s(sqrt_up_catchment_area)+area_cd+s(elev_mean),family=Gamma(link="log"),data=ers0)
summary(gam3)
plot(gam3)
cor(ers0$sqrt_up_catchment_area,ers0$elev_mean)
cor(ers0$sqrt_up_catchment_area,ers0$alt_gradie)

gam4<-gam(op_cs_largeurlameeau~s(sqrt_up_catchment_area)+area_cd+s(alt_gradie),family=Gamma(link="log"),data=ers0)
summary(gam4)
plot(gam4,ask=TRUE)
# donnees sqrt_up_catchment_area <100




# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################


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
					!is.na(ers$up_catchment_area)))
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

boxplot(ers0$op_cs_largeurlameeau~ers0$uga)
boxplot(log(ers0$op_cs_largeurlameeau)~ers0$uga)
euga<-split(log(ers0$op_cs_largeurlameeau),ers0$uga)
summary(euga$Rhin)

ers[ers$st_id=="02080206",c("wso_id","wso1_id")]


# some plots
library(ggplot2)
g<-ggplot(ers0,aes(x=ers0$op_cs_largeurlameeau,y=ers0$sqrt_up_catchment_area))
g1<-g+geom_hex()+scale_y_log() +scale_x_log() 
print(g1)
g2<-g+geom_point(alpha=0.2)
g2+stat_smooth(method=lm)+scale_y_log() +scale_x_log() 
                                                             bfray
# PL models
lmPL1=lm(log(op_cs_largeurlameeau)~ log(up_catchment_area), data=ers0,  
   subset=  op_cs_largeurlameeau>1)
summary(lmPL1)
AIC(lmPL1)
plot(lmPL1)
pred<-predict(lmPL1,  interval="prediction")

 # PL models
lmPL2=lm(log(op_cs_largeurlameeau)~ uga+ log(up_catchment_area), data=ers0, 
  subset=  op_cs_largeurlameeau>1)
summary(lmPL2)
AIC(lmPL2)
plot(lmPL2)

library(lattice)

par(mfrow=c(4,2))
for  (ugaName in  levels(ers0$uga))  {
print(ugaName)
plot(log(op_cs_largeurlameeau)~  log(up_catchment_area),
data=ers0[ers0$uga==ugaName,], subset=  op_cs_largeurlameeau>1, main=ugaName) 
lines(predict(loess(log(op_cs_largeurlameeau)~  log(up_catchment_area),
data=ers0[ers0$uga==ugaName,], subset=  op_cs_largeurlameeau>1,span=.75)),
col='red')
}

xyplot( log(op_cs_largeurlameeau)~  log(up_catchment_area), groups=uga,
  data=ers0,     subset=  op_cs_largeurlameeau>3,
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

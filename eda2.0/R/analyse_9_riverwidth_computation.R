# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#///////////////////////////////////////////////////////////////#
#                        Data Selection                         #
#  shreve>1, annee>1987, methode complete, avril-octobre        #
#...............................................................#

#Remplacement du wso1_id lorsque les stations sont mal projetées
ers_full$wso1_id[ers_full$st_id=="05330018"]<-"407528"
ers_full$wso1_id[ers_full$st_id=="06210010"]<-"359722"
ers_full$wso1_id[ers_full$st_id=="05630038"]<-"393182"
ers_full$wso1_id[ers_full$st_id=="03580002"]<-"359788"
ers_full$wso1_id[ers_full$st_id=="03760112"]<-"332873"

ers0<-subset(ers_full,!is.na(ers_full$op_cs_largeurlameeau)&
				ers_full$op_cs_largeurlameeau!=999&
				!is.na(ers_full$up_area)&
				ers_full$month<11&
				ers_full$month>3&
				ers_full$ef_fishingmethod==843&
				ers_full$annee>1987&
				!is.na(ers_full$uga)&
				ers_full$op_cs_largeurlameeau>1)

# Suppression des stations :
ers0<-ers0[!ers0$st_id%in%c("0547C025","06840051","04430072","06250162","0532B006"),]

#Supression des stations mal projetés (suite aux analyses ci-dessous, reste encore des pb non résolus)
ers0<-ers0[!ers0$st_id%in%c("02540157","02570032","02680142","02550134","02550022","02550134",
				"05310014","062B0036","01800015","01800023","01800120",
				"03080009","03080085","03080190","03910039"),]

#Suppression des outliers pour le calcul de river width
#ou parce qu'il n'y a qu'une seule donnée par uga suivant le rang de strahler
ers0<-ers0[!ers0$st_id%in%c("02680142","02540188","05470067","03500175","02570215","04636678",
				"04560120","04030096","03890167","04430070","05470099","062B0009",
				"04290092","0540A002","02080024","0546C012","05470064","05240101",
				"01800121","01800120","05400121","05400122","05400138","05405010",
				"03020108","03770033","03770095","03890027","03890155"),]

dim(ers0)

#...............................................................#
#                Variable Description                           #
#...............................................................#
# up_area
x11()
boxplot(ccm$up_area,ers0$up_area,las=2)
axis(1,1:2,c("ccm","ers0"))

#op_cs_largeurlameeau ~ UGA  --ERS0
x11()
par(mar=c(8.5,2.5,1,1))
boxplot(ers0$op_cs_largeurlameeau~ers0$uga,las=2)

#up_area ~ UGA --CCM
x11()
par(mar=c(8.5,3.5,1,1))
boxplot(ccm$up_area~ccm$uga,las=2)

#up_area ~ UGA --ERS0
x11()
par(mar=c(8.5,3.5,1,1))
boxplot(ers0$up_area~ers0$uga,las=2)

#up_area ~ strahler
x11()
par(mar=c(2.5,3.5,1,1))
boxplot(ccm$up_area~ccm$strahler,las=1,log="y")
#up_area ~ strahler
x11()
par(mar=c(2.5,3.5,1,1))
boxplot(ers0$up_area~ers0$strahler,las=1,log="y")

#up_area ~ shreve
x11()
par(mar=c(2.5,3.5,1,1))
boxplot(ccm$up_area~ccm$shree,las=1,log="y")
#up_area ~ shreve
x11()
par(mar=c(2.5,3.5,1,1))
boxplot(ers0$up_area~ers0$shree,las=1,log="y")


#width ~ strahler
x11()
par(mar=c(2.5,3.5,1,1))
boxplot(ccm$op_cs_largeurlameeau~ccm$strahler,las=1,log="y")
#up_area ~ strahler
x11()
par(mar=c(2.5,3.5,1,1))
boxplot(ers0$op_cs_largeurlameeau~ers0$strahler,las=1,log="y")

#width ~ shreve
x11()
par(mar=c(2.5,3.5,1,1))
boxplot(ccm$op_cs_largeurlameeau~ccm$shree,las=1,log="y")
#up_area ~ shreve
x11()
par(mar=c(2.5,3.5,1,1))
boxplot(ers0$op_cs_largeurlameeau~ers0$shree,las=1,log="y")

#width~up_area
x11()
par(mar=c(2.5,3.5,1,1))
plot(ers0$op_cs_largeurlameeau~ers0$up_area,las=1,log="y")
x11()
par(mar=c(2.5,3.5,1,1))
plot(ers0$op_cs_largeurlameeau[ers0$up_area<200]~ers0$up_area[ers0$up_area<200],las=1,log="y",ylab="")



#Problème de relevé ou changement de station (pas la même largeur de lame eau pour la station 04490500
# problème règlé
ers0[ers0$wso1_id=="355628",c("annee","month","wso1_id","up_area","op_cs_largeurlameeau","uga","st_id","strahler")]

#visiblement le protocole n'est pas bien standardisé ou il y a eu des problèmes de suivi
#--> Pourquoi ne pas prendre en compte que les stations appartenant au RHP pour le modèle?

#Etude du coefficient de variation de la largeur de la lame d'eau
x11()
hist(ers0$CVlameeau,100)
x11()
hist(ers0$CVlameeau[ers0$CVlameeau<0.3],100)

#Etude du coefficient de variation de la largeur du lit mineur
x11()
hist(ers0$CVlitmin,100)

#...............................................................#
#  Préparation d'un fichier avec les médianes par station
#...............................................................#
ers0_station=data.frame(st_id=unique(ers0$st_id), 
		st_cs_largeurlameeau=NA , st_up_area =NA, st_uga=NA,CVlameeau=NA,shreve=NA)

ers_station<-ers0_station ### A VOIR !!!
for (i in 1:nrow(ers_station)) {
	sel=ers0$st_id==ers_station$st_id[i]
	
	ers0_station[i,'st_cs_largeurlameeau']= median(ers0[sel,'op_cs_largeurlameeau'])
	ers0_station[i,'st_up_area']= median(ers0[sel,'up_area'])
	ers0_station[i,'st_uga']= unique(ers0[sel,'uga'])
	ers0_station[i,'CVlameeau']=unique(ers0[sel,'CVlameeau'])
	ers0_station[i,'shreve']=unique(ers0[sel,'shree'])
	
}
head(ers0_station)
save(ers0_station,file=paste(datawd,"/dataEDAccm/ers0_station.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers0_station.RData",sep=""))

#Intégration du month dans l'analyse de river width
#Pb possibilité d'avoir un month différent pour une même station
maxmonth<-tapply(ers0$month,ers0$st_id,max)
minmonth<-tapply(ers0$month,ers0$st_id,min)
min(maxmonth-minmonth)
max(maxmonth-minmonth) #6 month de différence entre les relevés
#Est-ce que l'on prend aussi l'année en considération ?  --> Oui ! 
ers0$st_idmonth<-paste(ers0$st_id,ers0$month,sep="")
ers1_station=data.frame(st_idmonth=unique(ers0$st_idmonth),
		st_id=NA, st_cs_largeurlameeau=NA , st_up_area =NA, st_uga=NA,CVlameeau=NA,shreve=NA,st_month=NA
		,st_ecoregion=NA)
ers_station<-ers1_station ### A VOIR !!!
for (i in 1:nrow(ers_station)) {
	sel=ers0$st_idmonth==ers_station$st_idmonth[i]
	ers1_station[i,'st_id']=unique(ers0[sel,'st_id'])
	ers1_station[i,'st_cs_largeurlameeau']= median(ers0[sel,'op_cs_largeurlameeau'])
	ers1_station[i,'st_up_area']= median(ers0[sel,'up_area'])
	ers1_station[i,'CVlameeau']=unique(ers0[sel,'CVlameeau'])
	ers1_station[i,'shreve']=unique(ers0[sel,'shree'])
	ers1_station[i,'st_month']=unique(ers0[sel,'month'])
	ers1_station[i,'st_ecoregion']=unique(ers0[sel,'ecoregion'])
}

ers0<-ers0[ers0$uga=="Brittany",]
ers0$st_idmonth<-paste(ers0$st_id,ers0$month,sep="")
ers1_station=data.frame(st_idmonth=unique(ers0$st_idmonth),
		st_id=NA, st_cs_largeurlameeau=NA , st_up_area =NA, CVlameeau=NA,shreve=NA,st_month=NA)

ers_station<-ers1_station ### A VOIR !!!
for (i in 362:nrow(ers_station)) {
	sel=ers0$st_idmonth==ers_station$st_idmonth[i]
	ers1_station[i,'st_id']=unique(ers0[sel,'st_id'])
	ers1_station[i,'st_cs_largeurlameeau']= median(ers0[sel,'op_cs_largeurlameeau'])
	ers1_station[i,'st_up_area']= median(ers0[sel,'up_area'])
	ers1_station[i,'CVlameeau']=unique(ers0[sel,'CVlameeau'])
	ers1_station[i,'shreve']=unique(ers0[sel,'shree'])
	ers1_station[i,'st_month']=unique(ers0[sel,'month'])
}

dim(ers0_station) # 4890    6
dim(ers1_station) # 6205    8


#Maintenant (7/12/2010  dim(ers0_station) : 1085 6) 
ers0_station1<-ers0_station[ers0_station$shreve>=2&!(is.na(ers0_station$shreve)),]
dim(ers0_station1)
ers0_station2<-ers0_station[ers0_station$CVlameeau<=5&!(is.na(ers0_station$CVlameeau)),]
dim(ers0_station2)
ers1_station2<-ers1_station[ers1_station$CVlameeau<=5&!(is.na(ers1_station$CVlameeau)),]
dim(ers1_station2)
ers0_station3<-ers0_station1[ers0_station1$CVlameeau<=5&!(is.na(ers0_station1$CVlameeau)),]
dim(ers0_station3)

save(ers1_station2,file=paste(datawd,"/dataEDAccm/ers1_station2Rhone.RData",sep=""))


#Graphics
for(i in 1:10){
x11();plot(ers0_station$st_cs_largeurlameeau[ers0_station$shreve==i]~ers0_station$st_up_area[ers0_station$shreve==i],main=paste("shreve =",i))}
#points aberrants pour shreve=8,10,2,6

x11();plot(ers0_station$st_cs_largeurlameeau[ers0_station$shreve==2]~ers0_station$st_up_area[ers0_station$shreve==2])
x11();plot(ers0_station$st_cs_largeurlameeau[ers0_station$shreve>1]~ers0_station$st_up_area[ers0_station$shreve>1])
x11();plot(ers0_station$st_cs_largeurlameeau[ers0_station$shreve>2]~ers0_station$st_up_area[ers0_station$shreve>2])

ers0_station2$st_up_area<-ers0_station2$up_area
ers0_station2$st_cs_largeurlameeau<-ers0_station2$op_cs_largeurlameeau
ers0_station2$st_uga<-ers0_station2$uga
ers0_station2$shreve<-ers0_station2$shree

#ers1_station2 pour Rhone
#ers1_station pour Brittany

# Modele 1 : width~catchment_area
lm1<-lm(st_cs_largeurlameeau~st_up_area,data=ers1_station2)

# Modele 2 : log(width)~log(catchment_area)
lm2<-lm(log(st_cs_largeurlameeau)~log(st_up_area),data=ers1_station2)

# Modele 4 : log(width)~log(catchment_area)+ log(shreve index)
lm4<-lm(log(st_cs_largeurlameeau)~log(st_up_area)+log(shreve),data=ers1_station2)
# Modele 71 : log(width)~log(catchment_area)*month+ log(shreve index)
lm71<-lm(log(st_cs_largeurlameeau)~log(st_up_area):st_month+log(shreve),data=ers1_station2)
# Modele 9 : log(width)~log(catchment_area)*uga*month+ log(shreve index)+month 
lm9<-lm(log(st_cs_largeurlameeau)~log(st_up_area)+log(shreve)+st_month,data=ers1_station2)

# Modele 3 : log(width)~log(catchment_area)+ uga
lm3<-lm(log(st_cs_largeurlameeau)~log(st_up_area)+st_uga,data=ers1_station2)

# Modele 5 : log(width)~log(catchment_area)+ log(shreve index) + uga 
lm5<-lm(log(st_cs_largeurlameeau)~log(st_up_area)+log(shreve)+st_uga,data=ers1_station2)

# Modele 6 : log(width)~log(catchment_area)*uga+ log(shreve index)*uga 
lm6<-lm(log(st_cs_largeurlameeau)~log(st_up_area):st_uga+log(shreve):st_uga,data=ers1_station2)
# Modele 6 : log(width)~log(catchment_area)*uga+ log(shreve index)*uga 
lm61<-lm(log(st_cs_largeurlameeau)~log(st_up_area)*st_uga+log(shreve)*st_uga,data=ers1_station2)

# Modele 7 : log(width)~log(catchment_area)*uga*month+ log(shreve index)*uga
lm7<-lm(log(st_cs_largeurlameeau)~log(st_up_area):st_uga:st_month+log(shreve):st_uga,data=ers1_station2)

# Modele 8 : log(width)~log(catchment_area)+ log(shreve index)+offset(month) 
lm8<-lm(log(st_cs_largeurlameeau)~log(st_up_area)+log(shreve),offset=st_month,data=ers1_station2)

AIC(lm1,lm2,lm4,lm71,lm9)

AIC(lm1,lm2,lm3,lm4,lm5,lm6)
AIC(lm7,lm8,lm9)

summary(lm6)
#The model explain (only) 41% of the variation
#autocorrelation spatiale ?

pred.frame<-ers0_station2
pred.frame[,]<-NA
pred.frame$shreve=ers0_station2$shreve
pred.frame$st_up_area=ers0_station2$st_up_area

pred.frame$pred<-predict(object=nls3,newdata=pred.frame,interval="prediction")



x11()
plot(st_cs_largeurlameeau~st_up_area,data=ers0_station2)
x11()
plot(st_cs_largeurlameeau~st_up_area,data=ers0_station2,cex=0.4, ylim=c(0,20),xlim=c(0,150))
x11()
plot(log(st_cs_largeurlameeau)~log(st_up_area),data=ers0_station2,cex=0.4)
abline(lm(log(ers0_station2$st_cs_largeurlameeau)~log(ers0_station2$st_up_area)))
x11()
plot(log(st_cs_largeurlameeau)~log(st_up_area),data=ers0_station2,cex=0.4)
abline(lm(log(ers0_station2$st_cs_largeurlameeau)~log(ers0_station2$st_up_area)+log(ers0_station2$shreve)))

x11()
plot(st_cs_largeurlameeau~st_up_area,data=ers0_station)
abline(lm(ers0_station$st_cs_largeurlameeau~ers0_station$st_up_area))

mod<-lm4
coef(mod)
fitted(mod)
residuals(mod)
predict(mod,interval="confidence")

#drop1 command compares the full model with a model in which the interaction is dropped
#if we have an interaction in the model
drop1(mod)

op<-par(mfrow=c(2,2),mar=c(5,4,1,2))
plot(mod,add.smooth=FALSE,which=1)
hist(resid(mod),xlab="residuals",main="")
plot(log(ers0_station2$st_up_area),resid(mod),xlab="log(up_area)",ylab="Residuals")
par(op)

op<-par(mfrow=c(2,2))
plot(mod,add.smooth=FALSE)
par(op)
#panel D identifies potential and influential observations. 
#Leverage measures whether any observation has extreme values of the explanatory variables


x11()
plot(residuals(mod)~fitted(mod))

x11()
xyplot(log(st_cs_largeurlameeau)~log(st_up_area), groups=st_uga,
		data=ers0_station2, type='p', 
		auto.key = list(x = 0.05, y = 0.95))
x11()
plot(log(st_cs_largeurlameeau)~log(st_up_area),data=ers0_station)
abline(lm(log(ers0_station$st_cs_largeurlameeau)~log(ers0_station$st_up_area)))

x11()
plot(st_cs_largeurlameeau~st_up_area,data=ers0_station[ers0_station$st_cs_largeurlameeau>0,])
abline(lm(ers0_station$st_cs_largeurlameeau~ers0_station$st_up_area))

# Modèle avec intercept differents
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

# Modèle avec intercepts differents par UGA
lmPL3=lm(log(st_cs_largeurlameeau)~  log(st_up_area), 
		data=ers0_station, subset=  st_cs_largeurlameeau>0)
summary(lmPL3)
AIC(lmPL3)
summary(lm(ers0_station$st_cs_largeurlameeau~exp(lmPL3$fitted)))
#plot(lmPL3)
#ypredit<-lmPL3$coefficients[[2]]*log(st_up_catchment_area)+lmPL3$coefficients[[1]]


newData3= data.frame(
		st_up_area =seq(min(ers0_station$st_up_area), 
				max(ers0_station$st_up_area), length.out=100))
newData3$st_cs_largeurlameeau_lmPL3= exp(predict(lmPL3,newdata=newData3, type=('response')))
newData3$st_cs_largeurlameeau_theo=  predict(lmPL3,newdata=newData3, type=('response'))

x11()
xyplot(log(st_cs_largeurlameeau)~log(st_up_area), groups=st_uga,
		data=ers0_station, type='p', 
		auto.key = list(x = 0.05, y = 0.95))
x11()
plot(log(st_cs_largeurlameeau)~log(st_up_area),data=ers0_station)
abline(lm(log(ers0_station$st_cs_largeurlameeau)~log(ers0_station$st_up_area)))

x11()
plot(st_cs_largeurlameeau~st_up_area,data=ers0_station)
abline(lm(ers0_station$st_cs_largeurlameeau~ers0_station$st_up_area))

mod1<-lm(ers0_station$st_cs_largeurlameeau~ers0_station$st_up_area)
coef(mod1)
fitted(mod1)
residuals(mod1)
predict(mod1,interval="confidence")
#test d'indépendance des écarts résiduels - test de Durbin Watson
#test homoscédasticité - test de Breusch-Pagan (ou test de White)
#test de normalité des écarts résiduels - test de shapiro wilk
qqnorm(mod1)
qqplot()
shapiro.test(mod1$res)
#detecting outliers
sort(mod1$res)
x<-model.matrix(mod1)
lev<-hat(x) #leverage=hat values according to Faraway 2002
plot(lev,ylab="leverages",xlab="Case number")
p<-sum(lev)
n<-length(lev)
abline(h=2*p/n)
identify(1:n,lev)
influence.plot <- function(model, scale=10, col=palette()[1:2],
		labels=names(rstud), ...){
	hatval <- hatvalues(model)
	rstud <- rstudent(model)
	cook <- sqrt(cooks.distance(model))
	scale <- scale/max(cook)
	p <- length(coef(model))
	n <- length(rstud)
	cutoff <- sqrt(4/(n - p))
	plot(hatval, rstud, xlab='Hat-Values',
			ylab='Studentized Residuals', type='n', ...)
	abline(v=c(2, 3)*p/n, lty=2)
	abline(h=c(-2, 0, 2), lty=2)
	points(hatval, rstud, cex=scale*cook, 
			col=ifelse(cook > cutoff, col[2], col[1]))
	if (labels[1] != FALSE) identify(hatval, rstud, labels)
}
influence.plot(mod1)
library(car)
avPlots(mod1)
#cook's distance
cook<-cooks.distance(mod1)
plot(cook,ylab="Cooks distances",xlab="Case number",type="h")
identify(1:n,cook)  #right clic-->stop
model.cook<-lm(ers0_station$st_cs_largeurlameeau~ers0_station$st_up_area,subset=(cook<max(cook)))
summary(model.cook)
# plot residual as a function of predicted value
plot(mod1$fit,mod1$res,xlab="Predicted / Fitted",ylab="Residual")
abline(h=0)
plot(mod1$res,lev)
#résidus
plot(rstudent(mod1),type="p",cex=0.5,ylab=iconv("Résidus studentisés par VC","UTF8"))
abline(h=c(-10,10))
#points leviers
p<-length(mod1$coefficients)
n<-nrow(ers0_station)
plot(influence(mod1)$hat,type="h",ylab="hii")
seuil1<-3*p/n
seuil2<-2*p/n
abline(h=seuil1,col=1,lty=3)
abline(h=seuil2,col=1,lty=2)
identify(1:n,influence(mod1)$hat)
#points influents


x11()
plot(st_cs_largeurlameeau~st_up_area,data=ers0_station)
abline(mod1)
pred.frame<-data.frame(st_up_area =ers0_station$st_up_area)
pc<-predict(mod1,interval="confidence",newdata=pred.frame)
pp<-predict(mod1,interval="prediction",newdata=pred.frame)
matlines(pred.frame,pc[,2:3],lty=c(2,2),col="blue")
matlines(pred.frame,pp[,2:3],lty=c(3,3),col="red")
legend(locator(1),c("confiance","prediction"),lty=c(2,3)
		, col=c("blue","red"),bty="n")

x11()
layout(matrix(1:4,2,2))
plot(mod1)

mod2<-lm(log(ers0_station$st_cs_largeurlameeau)~log(ers0_station$st_up_area))
x11()
plot(log(st_cs_largeurlameeau)~log(st_up_area),data=ers0_station)
abline(mod2)
pred.frame<-data.frame(st_up_area =log(ers0_station$st_up_area))
pc<-predict(mod2,interval="confidence",newdata=pred.frame)
pp<-predict(mod2,interval="prediction",newdata=pred.frame)
matlines(pred.frame,pc[,2:3],lty=c(2,2),col="blue")
matlines(pred.frame,pp[,2:3],lty=c(3,3),col="red")
legend(locator(1),c("confiance","prediction"),lty=c(2,3)
		, col=c("blue","red"),bty="n")
x11()
layout(matrix(1:4,2,2))
plot(mod2)

ers0_station1<-ers0_station[ers0_station$st_up_area<=800,]
mod3<-lm(ers0_station1$st_cs_largeurlameeau~ers0_station1$st_up_area)
x11()
plot(st_cs_largeurlameeau~st_up_area,data=ers0_station1,cex=0.4,ylim=c(0,40))
abline(mod3)
pred.frame<-data.frame(st_up_area =ers0_station1$st_up_area)
pc<-predict(mod3,interval="confidence",newdata=pred.frame)
pp<-predict(mod3,interval="prediction",newdata=pred.frame)
matlines(pred.frame,pc[,2:3],lty=c(2,2),col="blue")
matlines(pred.frame,pp[,2:3],lty=c(3,3),col="red")
legend(locator(1),c("confiance","prediction"),lty=c(2,3)
		, col=c("blue","red"),bty="n")

mod4<-lm(log(ers0_station1$st_cs_largeurlameeau)~ers0_station1$st_up_area)
x11()
plot(log(st_cs_largeurlameeau)~st_up_area,data=ers0_station1)
abline(mod4)
pred.frame<-data.frame(st_up_area =ers0_station1$st_up_area)
pc<-predict(mod4,interval="confidence",newdata=pred.frame)
pp<-predict(mod4,interval="prediction",newdata=pred.frame)
matlines(pred.frame,pc[,2:3],lty=c(2,2),col="blue")
matlines(pred.frame,pp[,2:3],lty=c(3,3),col="red")
legend(locator(1),c("confiance","prediction"),lty=c(2,3)
		, col=c("blue","red"),bty="n")
mod4<-lm(log(ers0_station2$st_cs_largeurlameeau)~log(ers0_station2$st_up_area)+log(ers0_station2$shreve))
x11()
plot(log(st_cs_largeurlameeau)~log(st_up_area),data=ers0_station2)
abline(mod4)
pred.frame<-data.frame(st_up_area =ers0_station2$st_up_area)
pc<-predict(mod4,interval="confidence",newdata=pred.frame)
pp<-predict(mod4,interval="prediction",newdata=pred.frame)
matlines(pred.frame,pc[,2:3],lty=c(2,2),col="blue")
matlines(pred.frame,pp[,2:3],lty=c(3,3),col="red")
legend(locator(1),c("confiance","prediction"),lty=c(2,3)
		, col=c("blue","red"),bty="n")


library(nlme)
#ers0_station$lst_up_area=log(ers0_station$st_up_area*10000)
nls1<-nls(st_cs_largeurlameeau~alpha*st_up_area^beta, data=ers0_station,start=list(alpha=1.37,beta=0.32))
pred.frame<-ers0_station[1:500,]
pred.frame[,]<-NA
pred.frame$st_up_area=seq(from=0,to=800,length.out=500)
pred.frame$pred<-predict(object=nls1,newdata=pred.frame,interval="prediction")
summary(nls1)
x11()
plot(st_cs_largeurlameeau~st_up_area,data=ers0_station,log="y",xlim=c(0,800))
points(pred~st_up_area,data=pred.frame,col="red",type="l")

nls2<-nls(st_cs_largeurlameeau~gamma*shreve^lambda, data=ers0_station,start=list(gamma=3.33,lambda=0.28))
summary(nls2)
pred.frame<-ers0_station[1:500,]
pred.frame[,]<-NA
pred.frame$shreve=seq(from=0,to=200,length.out=500)
pred.frame$pred<-predict(object=nls2,newdata=pred.frame,interval="prediction")
x11()
plot(st_cs_largeurlameeau~shreve,data=ers0_station,log="y",xlim=c(0,800))
points(pred~shreve,data=pred.frame,col="red",type="l")
x11()
plot(st_cs_largeurlameeau~shreve,data=ers0_station,log="xy",cex=0.5,pch=16)
plot(st_cs_largeurlameeau~shreve,data=ers0_station,log="y",xlim=c(0,200),cex=0.5,pch=16)
points(pred~shreve,data=pred.frame,col="green",type="l")


nls3<-nls(st_cs_largeurlameeau~alpha*st_up_area^beta+gamma*shreve^lambda, data=ers0_station[ers0_station2$lst_up_area<=8000,],start=list(alpha=1.37,beta=0.32,gamma=3.33,lambda=0.28))
summary(nls3)

lm6<-lm(log(op_cs_largeurlameeau)~log(up_area):uga+log(shree):uga,data=ersRW)

cor(pred.frame$pred,pred.frame$st_cs_largeurlameeau)

#essai 8/12/2010
nls1<-nls(st_cs_largeurlameeau~gamma*st_up_area^lambda, data=ers0_station2,start=list(gamma=5,lambda=0.5))
summary(nls1)
pred.frame<-ers0_station2[1:500,]
pred.frame[,]<-NA
pred.frame$st_up_area=seq(from=0,to=200,length.out=500)
pred.frame$pred<-predict(object=nls1,newdata=pred.frame,interval="prediction")
x11()
plot(st_cs_largeurlameeau~st_up_area,data=ers0_station2,log="xy",cex=0.5,pch=16)
plot(st_cs_largeurlameeau~st_up_area,data=ers0_station2,log="y",xlim=c(0,200),cex=0.5,pch=16)
points(pred~st_up_area,data=pred.frame,col="green",type="l")

nls2<-nls(st_cs_largeurlameeau~gamma*shreve^lambda, data=ers0_station2,start=list(gamma=3.33,lambda=0.28))
summary(nls2)
pred.frame<-ers0_station2[1:500,]
pred.frame[,]<-NA
pred.frame$shreve=seq(from=0,to=200,length.out=500)
pred.frame$pred<-predict(object=nls2,newdata=pred.frame,interval="prediction")
x11()
plot(st_cs_largeurlameeau~shreve,data=ers0_station2,log="xy",cex=0.5,pch=16)
plot(st_cs_largeurlameeau~shreve,data=ers0_station2,log="y",xlim=c(0,200),cex=0.5,pch=16)
points(pred~shreve,data=pred.frame,col="green",type="l")


nls3<-nls(st_cs_largeurlameeau~alpha*st_up_area^beta +gamma*shreve^lambda, data=subset(ers0_station2,ers0_station2$st_up_area<=8000),ers0_station2,start=list(alpha=1.37,beta=0.32,gamma=3.33,lambda=0.28))
summary(nls3)
pred.frame<-ers0_station2
pred.frame[,]<-NA
pred.frame$shreve=seq(from=0,to=200,length.out=1606)
pred.frame$st_up_area=seq(from=0,to=500,length.out=1606)

pred.frame<-ers0_station2
pred.frame[,]<-NA
pred.frame$shreve=ers0_station2$shreve
pred.frame$st_up_area=ers0_station2$st_up_area

pred.frame$pred<-predict(object=nls3,newdata=pred.frame,interval="prediction")
plot(pred.frame$pred~ers0_station2$st_cs_largeurlameeau)
cor(pred.frame$pred,ers0_station2$st_cs_largeurlameeau)

# avec loess 
x11()
plot(ers0_station2$st_cs_largeurlameeau~ers0_station2$st_up_area)
lines(loess.smooth(ers0_station2$st_up_area,ers0_station2$st_cs_largeurlameeau))
x11()
plot(ers0_station2$st_cs_largeurlameeau[ers0_station2$st_up_area<800]~ers0_station2$st_up_area[ers0_station2$st_up_area<800])
lines(loess.smooth(ers0_station2$st_up_area[ers0_station2$st_up_area<800],ers0_station2$st_cs_largeurlameeau[ers0_station2$st_up_area<800]))
##fin essai 8/12/2010




<<<<<<< .mine
pred.nls3<-predict(nls,type=response)

b<-coef(nls3)
nls4<-nls(st_cs_largeurlameeau~alpha[st_uga]*st_up_area^beta[st_uga] +gamma[st_uga]*shreve^lambda[st_uga], data=ers0_station,start=list(alpha=rep(b[1],10),beta=rep(b[2],10),gamma=rep(b[3],10),lambda=rep(b[4],10)))

ers0_stationu<-ers0_station[ers0_station$st_uga=="Corse",]
nls5<-nls(st_cs_largeurlameeau~alpha*st_up_area^beta +gamma*shreve^lambda, data=ers0_stationu,start=list(alpha=1.37,beta=0.32,gamma=3.33,lambda=0.28))

nls31<-nls(st_cs_largeurlameeau~alpha*st_up_area*I[beta] +gamma*shreve*I[lambda], data=ers0_station,start=list(alpha=1.37,beta=0.32,gamma=3.33,lambda=0.28))
summary(nls31)

=======
pred.nls3<-predict(nls3,type="response")
plot(ers0_station[ers0_station$lst_up_area<=8000,]$st_cs_largeurlameeau,pred.nls3,log="xy")
cor(pred.nls3,ers0_station[ers0_station$lst_up_area<=8000,]$st_cs_largeurlameeau)


# graphique des shreve (
pred.frame<-ers0_station2[1:500,]
pred.frame[,]<-NA
pred.frame$shreve=seq(from=0,to=200,length.out=500)
pred.frame$st_up_area=50
pred.frame$pred<-predict(object=nls3,newdata=pred.frame,interval="prediction")

x11()
layout(matrix(1:2,1,2))

plot(st_cs_largeurlameeau~shreve,data=ers0_station[ers0_station$lst_up_area<=8000,],log="y",xlim=c(0,200),cex=0.5,pch=16)
points(pred~shreve,data=pred.frame,col="green",type="l",lwd=2)
mtext ("prediction for upstream_area=50 km²")

pred.frame1<-ers0_station[1:500,]
pred.frame1[,]<-NA
pred.frame1$shreve=3
pred.frame1$st_up_area=seq(from=0,to=800,length.out=500)
pred.frame1$pred<-predict(object=nls3,newdata=pred.frame1,interval="prediction")
pred.frame2<-pred.frame1
pred.frame2$shreve=100
pred.frame2$pred<-predict(object=nls3,newdata=pred.frame2,interval="prediction")
plot(st_cs_largeurlameeau~st_up_area,data=ers0_station[ers0_station$lst_up_area<=8000,],xlim=c(0,800),log="y",cex=0.5,pch=16)
points(pred~st_up_area,data=pred.frame1,col="red",type="l",lwd=2)
points(pred~st_up_area,data=pred.frame2,col="blue",type="l",lwd=2)
mtext ("prediction for shreve=3 & 100")

#library(Hmisc)	
## utilisation de labcurve
#curves <- list()
#curves[["shreve=3"]]<-list(x=pred.frame1$st_up_area,y=pred.frame1$pred)
#curves[["Shreve=100"]]<-list(x=pred.frame2$st_up_area,y=pred.frame2$pred)
#labcurve(curves, tilt=TRUE, type=c("l","l"), col=c("red","blue"),pl=TRUE)

###################
# ci dessous essai qui ne marche pas par uga
#################

with(ers0_station,table(st_uga))
ers0_station$st_uga[ers0_station$st_uga=="ArtoisPicardie"]<-"SeineNormandie&ArtoisPicardie"
ers0_station$st_uga[ers0_station$st_uga=="SeineNormandie"]<-"SeineNormandie&ArtoisPicardie"
ers0_station$st_uga[ers0_station$st_uga=="Corse"]<-"RhoneMediterranee&Corse"
ers0_station$st_uga[ers0_station$st_uga=="RhoneMediterranee"]<-"RhoneMediterranee&Corse"
nls4<-nls(st_cs_largeurlameeau~alpha[st_uga]*st_up_area^beta[st_uga] +gamma[st_uga]*shreve^lambda[st_uga],
		data=ers0_station,
		start=list(alpha=rep(coef(nls3)[1],8),beta=rep(coef(nls3)[2],8),gamma=rep(coef(nls3)[3],8),lambda=rep(coef(nls3)[4],8)))
# marche pas

nlsi<-list()
for(i in 1:length(levels(as.factor(ers0_station$st_uga)))){
	data=	subset(ers0_station,
			ers0_station$st_uga==levels(as.factor(ers0_station$st_uga))[i])
	print(levels(as.factor(ers0_station$st_uga))[i])
	nls51<-nls(st_cs_largeurlameeau~alpha*st_up_area^beta, data=data,start=list(alpha=1.37,beta=0.32))
	nls52<-nls(st_cs_largeurlameeau~gamma*shreve^lambda, data=data,start=list(gamma=3.33,lambda=0.28))
	x11()
	pred.frame<-ers0_station[1:120,]
	pred.frame[,]<-NA
	pred.frame$st_up_area=seq(from=0,to=800,length.out=120)
	pred.frame$pred<-predict(object=nls51,newdata=pred.frame,interval="prediction")
	plot(st_cs_largeurlameeau~st_up_area,data=data,log="y",xlim=c(0,800))
	points(pred~st_up_area,data=pred.frame,col="red",type="l")
	print(as.list(c(coef(nls51),coef(nls52))))
	
	nlsi[[as.character(levels(as.factor(ers0_station$st_uga))[i])]]<-nls(st_cs_largeurlameeau~alpha*st_up_area^beta +gamma*shreve^lambda,
			data=data,
			start=as.list(c(coef(nls51),coef(nls52))),algorithm = "port",control=list(maxiter=200) )
}
# pas bonnes valeurs de départ
nls51<-nls(st_cs_largeurlameeau~alpha*st_up_area^beta, data=subset(ers0_station,ers0_station$st_uga=="Loire"),start=list(alpha=1.37,beta=0.32))
nls52<-nls(st_cs_largeurlameeau~gamma*shreve^lambda, data=subset(ers0_station,ers0_station$st_uga=="Loire"),start=list(gamma=3.33,lambda=0.28))
as.list(c(coef(nls51),coef(nls52)))

nls5<-nls(st_cs_largeurlameeau~alpha*st_up_area^beta +gamma*shreve^lambda,
		data=subset(ers0_station,ers0_station$st_uga=="Loire"),
		start=as.list(c(coef(nls51),coef(nls52))),algorithm = "port" )
>>>>>>> .r2398


newData4= data.frame(
		st_up_area =seq(min(ers0_station2$st_up_area), 
				max(ers0_station2$st_up_area), length.out=dim(ers0_station2)[1]))
newData4$st_cs_largeurlameeau_lm4= exp(predict(lm4,newdata=newData4, type=('response')))
newData4$st_cs_largeurlameeau_theo=  predict(lm4,newdata=newData4, type=('response'))

# comparaison modele 
plot(newData4$st_up_area, newData4$st_cs_largeurlameeau_theo, type='l')
lines(  newData4$st_up_area, newData4$st_cs_largeurlameeau_lm4)
points(ers0_station2$st_up_area, ers0_station2$st_cs_largeurlameeau)

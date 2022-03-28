# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################
require(ggthemr)

ggthemr_reset()
res<-ggthemr('light')
light2 <-define_palette(swatch=c(swatch(),"royalblue"),gradient=res$palette$gradient)
ggthemr(light2)

#...........................................................
print("Calculating the percentage of NA values in ers_full")
nas=apply(ers_full,2,function(X)sum(is.na(X)))/nrow(ers_full)
nas=nas[nas>0]
nas

print("Calculating the percentage of NA values in ers")
nas=apply(ers,2,function(X)sum(is.na(X)))/nrow(ers)
nas=nas[nas>0]
nas


#...........................................................
#Number of operation per uga
tapply(ers_full$st_id,ers_full$uga,length)

#...........................................................
#Describing the data by year
table(ers_full$annee)
x11()  #a revoir pour axe abscisse
hist(ers_full$annee,las=3,cex.axis=0.75,ylab="month",xlim=c(min(ers_full$annee),max(ers_full$annee)),main=iconv("Nb de pêche par an","UTF8"))
x11()
par(mar=c(3,4,2,2))
plot(table(ers_full$annee),las=2,cex.axis=0.8,ylab=iconv("Nb opérations","UTF8"),main=iconv("Nb d'opération de pêche par an","UTF8"),xaxt="n")
axis(1,c(min(ers_full$annee):max(ers_full$annee)),las=3,cex.axis=0.8)


#...........................................................
#Describing the data by month
table(ers_full$month)
x11()
par(mar=c(2.8,3,1.5,2),mgp=c(2,1,0),font.lab=2)
boxplot(ers_full$month~ers_full$annee,yaxt="n",las=3,cex.axis=0.75,ylab="month",adj=0.2,main=iconv("Nb d'opération par month par années","UTF8"))
axis(2,c(min(ers_full$month):max(ers_full$month)),las=1,cex.axis=0.75)

#Describing the data by weeks
table(ers_full$week)
x11()
par(mar=c(2.8,3,1.5,2),mgp=c(2,1,0),font.lab=2)
boxplot(ers_full$week~ers_full$annee,yaxt="n",las=3,cex.axis=0.75,ylab="week",adj=0.2,main=iconv("Nb d'opération par week par années","UTF8"))
axis(2,c(min(ers_full$week):max(ers_full$week)),las=1,cex.axis=0.75)

# same but using ggplot2
library(ggplot2)
x11()
g<-ggplot(data=ers_full)
g+stat_binhex(aes(annee,week),low="green", high="red")

ers_full$month=as.factor(ers_full$month)
x11()
g<-ggplot(data=ers_full)
g+  geom_bar(aes(x=month,fill=..count..),binwidth=1) + facet_wrap(~ annee)+opts(title="Number of electrofishing by month") 
#Bretagne
ersB<-ers[ers$uga=="Bretagne",]
x11()
g<-ggplot(data=ersB)
g+  geom_bar(aes(x=month,fill=..count..),binwidth=1) + facet_wrap(~ annee)+opts(title="Number of electrofishing by month") 
library(ggplot2)
x11()
g<-ggplot(data=ersB)
g+stat_binhex(aes(annee,week),low="green", high="red")


x11()
g<-ggplot(data=ers_full)
g+  geom_bar(aes(x=week,fill=..count..),binwidth=1) + facet_wrap(~ annee)+opts(title="Number of electrofishing by week") 


#...........................................................
#Méthode de prospection - moyen de prospection
summary(as.factor(ers_full$op_cd_methodeprospection))
#Pour une même méthode de prospection différents moyens de prospection : A pied, En bateau, Mixte, Non renseigne 
table(ers_full$op_cd_methodeprospection,ers_full$moyenprospection)
#suivant le nbr de passage
table(ers_full$op_cd_methodeprospection,ers_full$op_nbrpassage,exclude=NULL)

#Nb d'anguilles capturées par moyen de prospection
x11()
par(mar=c(2.8,3,1.5,2),mgp=c(2,1,0),font.lab=2)
boxplot(ers_full$nbtotalclasstail~ers_full$moyenprospection)

for(i in as.numeric(levels(as.factor(ers_full$op_cd_methodeprospection)))){
	x11()
	par(mar=c(3,3,2,1))
	boxplot(ers_full$nbtotalclasstail[ers_full$op_cd_methodeprospection==i]~ers_full$moyenprospection[ers_full$op_cd_methodeprospection==i], main=paste(iconv("méthode prospection","utf8"),i),las=1)
}


#.....
##différence entre le moyen de prospection (pied ou bateau)

#Pour une même méthode de prospection différents objectifs de pêche
table(ers_full$op_cd_methodeprospection,ers_full$objectifpeche)
x11()
par(mar=c(9,3,2,1))
boxplot(ers_full$nbtotalclasstail~ers_full$objectifpeche,las=2,cex.axis=0.55)
for(i in as.numeric(levels(as.factor(ers_full$op_cd_methodeprospection)))){
	x11()
	par(mar=c(9,3,2,1))
	boxplot(ers_full$nbtotalclasstail[ers_full$op_cd_methodeprospection==i]~ers_full$objectifpeche[ers_full$op_cd_methodeprospection==i], main=paste(iconv("méthode prospection","utf8"),i),las=2,cex.axis=0.6)
}
graphics.off()


#...........................................................
#Evolution du nombre d'opération de pêche par methode de prospection par an
# voir ggthemr en tete de script
x11()
ers%>%group_by(annee,methodeprospection2,source)%>%
    summarize(N=n())%>%
    ggplot(aes(x=annee,y=N,color=methodeprospection2))+geom_point()+
    geom_line()+facet_wrap(~source)

x11()
ers%>%group_by(annee,methodeprospection2,source,)%>%
    summarize(N=n())%>%
    ggplot(aes(x=annee,y=N,color=methodeprospection2))+geom_point()+
    geom_line()+facet_wrap(~source)

par(mar=c(3,3.2,1.5,1),mgp=c(2.3,1,0),font.lab=2)
plot(table(ers_full$annee,ers_full$methodeprospection)[,1]~year,type="o",pch="+",las=1,cex.axis=0.75,col="red",
		xaxt="n",ylim=c(0,max(table(ers_full$annee))),ylab=iconv("Nb d'opérations de pêche","UTF8"))
axis(1,min(ers_full$annee):max(ers_full$annee),las=3,cex.axis=0.9)
points(table(ers_full$annee,ers_full$methodeprospection)[,2]~year,type="o",pch="+",col="yellow")
points(table(ers_full$annee,ers_full$methodeprospection)[,3]~year,type="o",pch="+",col="brown")
points(table(ers_full$annee,ers_full$methodeprospection)[,4]~year,type="o",pch="+",col="magenta")
points(table(ers_full$annee,ers_full$methodeprospection)[,5]~year,type="o",pch="+",col="blue")
points(table(ers_full$annee,ers_full$methodeprospection)[,6]~year,type="o",pch="+",col="green")
points(table(ers_full$annee,ers_full$methodeprospection)[,7]~year,type="o",pch="+",col="purple")
points(table(ers_full$annee,ers_full$methodeprospection)[,8]~year,type="o",pch="+",col="orange")
points(table(ers_full$annee,ers_full$methodeprospection)[,9]~year,type="o",pch="+",col="grey")
points(table(ers_full$annee,ers_full$methodeprospection)[,10]~year,type="o",pch="+",col="cyan")
points(table(ers_full$annee)~year,type="o",pch="+")
load(file=paste(datawd,"/dataEDAcommun/methodeprospection.Rdata",sep=""))
legend(locator(1),c(methodeprospection$cd_libl[order(methodeprospection$methodeprospection)],"Toutes confondues"),lty=c(1,1,1,1,1,1,1,1,1,1,1),
		col=c("red","yellow","brown","magenta","blue","green","purple","orange","grey","cyan","black"),cex=0.68,merge=T,bty="n")


#...........................................................
#Evolution du nombre d'opération de pêche par moyens de prospection par an
x11()
par(mar=c(3,3.2,1.5,1),mgp=c(2.3,1,0),font.lab=2)
plot(table(ers_full$annee,ers_full$op_cd_moyenprospection)[,1]~year,type="o",pch="+",las=1,cex.axis=0.75,col="brown",
		xaxt="n",ylim=c(0,max(table(ers_full$annee))),ylab=iconv("Nb d'opérations de pêche","UTF8"))
axis(1,min(ers_full$annee):max(ers_full$annee),las=3,cex.axis=0.9)
points(table(ers_full$annee,ers_full$op_cd_moyenprospection)[,2]~year,type="o",pch="+",col="blue")
points(table(ers_full$annee,ers_full$op_cd_moyenprospection)[,3]~year,type="o",pch="+",col="red")
points(table(ers_full$annee,ers_full$op_cd_moyenprospection)[,4]~year,type="o",pch="+",col="green")
points(table(ers_full$annee)~year,type="o",pch="+")
load(file=paste(datawd,"/dataEDAcommun/t_moyenprospection.Rdata",sep=""))
legend(locator(1),c(t_moyenprospection$cd_libl[order(t_moyenprospection$op_cd_moyenprospection)],"Toutes confondues"),lty=c(1,1,1,1,1,1,1,1,1,1,1),
		col=c("brown","blue","red","green","black"),cex=0.68,merge=T,bty="n")


#...........................................................
#Evolution du nombre d'opération de pêche par objectifs de pêche par an
x11()
par(mar=c(3,3.2,1.5,1),mgp=c(2.3,1,0),font.lab=2)
plot(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,1]~year,type="o",pch="+",las=1,cex.axis=0.75,col="blue",
		xaxt="n",ylim=c(0,max(table(ers_full$annee))),ylab=iconv("Nb d'opérations de pêche","UTF8"))
axis(1,min(ers_full$annee):max(ers_full$annee),las=3,cex.axis=0.9)
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,2]~year,type="o",pch="+",col="yellow")
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,3]~year,type="o",pch="+",col="brown")
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,4]~year,type="o",pch="+",col="red")
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,5]~year,type="o",pch="+",col="magenta")
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,6]~year,type="o",pch="+",col="green")
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,7]~year,type="o",pch="+",col="purple")
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,8]~year,type="o",pch="+",col="orange")
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,9]~year,type="o",pch="+",col="grey")
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,10]~year,type="o",pch="+",col="cyan")
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,11]~year,type="o",pch="+",col="violet")
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,12]~year,type="o",pch="+",col="tomato")
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,13]~year,type="o",pch="+",col="salmon")
points(table(ers_full$annee,ers_full$op_cd_objectifpeche)[,14]~year,type="o",pch="+",col="pink")
points(table(ers_full$annee)~year,type="o",pch="+")
load(file=paste(datawd,"/dataEDAcommun/t_objectifpeche.Rdata",sep=""))
legend(locator(1),c(t_objectifpeche$cd_libl[order(t_objectifpeche$op_cd_objectifpeche)],"Toutes confondues"),lty=c(1,1,1,1,1,1,1,1,1,1,1),
		col=c("white","blue","yellow","brown","red","magenta","green","purple","orange","grey","cyan","violet","tomato","salmon","pink","black"),cex=0.68,merge=T,bty="n")


#...........................................................
#Etude du nombre de passage
table(ers_full$op_nbrpassage)
matplot(rownames(table(ers_full$annee,ers_full$ef_nbpas)),table(ers_full$annee,ers_full$ef_nbpas),type="l")
x11()
par(mar=c(3,3,2,1))
boxplot(ers_full$nbtotalclasstail~ers_full$op_nbrpassage,main="Effectif en fonction du nombre de passage",las=1)
table(ers_full$op_nbrpassage)
#Ce que je comprend pas c'est que pour certaines pêches
#il a été effectué 4,7,9 passages !
ers_full[ers_full$op_nbrpassage %in% c(4,7,9) ,]


#...........................................................
#Describing the "ef_wetted_area" variable
x11()
par(mar=c(3,2,2,1))
hist(ers_full$ef_wetted_area[ers_full$ef_wetted_area<10000],breaks=200,main=iconv("Nb d'opérations suivant l'ef_wetted_area","UTF8"))
x11()
hist(ers_full$ef_wetted_area[ers_full$ef_wetted_area>2500&ers_full$ef_wetted_area<10000],breaks=200)
x11()
hist(ers_full$ef_wetted_area[ers_full$ef_wetted_area>2500&ers_full$ef_wetted_area<4500],breaks=100)
x11()
par(mar=c(3,2,2,1))
hist(ers_full$ef_wetted_area[ers_full$ef_wetted_area>1000&ers_full$ef_wetted_area<4500],breaks=100,main=iconv("Nb d'opérations suivant l'ef_wetted_area","UTF8"))
#table(ers_full$ef_wetted_area)

dim(ers_full[ers_full$ef_wetted_area<=3000,])
dim(ers_full[ers_full$ef_wetted_area<=3000&!is.na(ers_full$ef_wetted_area),])

ef_wetted_areana<-subset(ers_full,is.na(ers_full$ef_wetted_area))
summary(as.factor(ef_wetted_areana$st_id))
ers_full[ers_full$st_id=="05321006",]
summary(as.factor(ers_full$methodeprospection))

boxplot(ers$totalnumber[ers$ef_wetted_area>0&ers$ef_wetted_area<=100],
		ers$totalnumber[ers$ef_wetted_area>100&ers$ef_wetted_area<=200],
		ers$totalnumber[ers$ef_wetted_area>200&ers$ef_wetted_area<=300],
		ers$totalnumber[ers$ef_wetted_area>300&ers$ef_wetted_area<=400],
		ers$totalnumber[ers$ef_wetted_area>400&ers$ef_wetted_area<=500],
		ers$totalnumber[ers$ef_wetted_area>500&ers$ef_wetted_area<=600],
		ers$totalnumber[ers$ef_wetted_area>600&ers$ef_wetted_area<=700],
		ers$totalnumber[ers$ef_wetted_area>700&ers$ef_wetted_area<=800],
		ers$totalnumber[ers$ef_wetted_area>800&ers$ef_wetted_area<=900],
		ers$totalnumber[ers$ef_wetted_area>900&ers$ef_wetted_area<=1000])
plot(ers$totalnumber[ers$ef_wetted_area>0]~ers$ef_wetted_area[ers$ef_wetted_area>0])
plot(lowess(ers$totalnumber~ers$ef_wetted_area))
require(ggthemr)

ggthemr_reset()
res<-ggthemr('light')
light2 <-define_palette(swatch=c(swatch(),"royalblue"),gradient=res$palette$gradient)
ggthemr(light2)


x11()
ers%>%group_by(annee,methodeprospection,source)%>%
    summarize(m=mean(ef_wetted_area),sd=sd(ef_wetted_area))%>%
    mutate(upper=m+sd,lower=m-sd)%>%
    ggplot()+geom_line(aes(x=annee,y=m,color=methodeprospection),size=1)+
    geom_errorbar(aes(x=annee,ymin=lower,ymax=upper,color=methodeprospection),position="dodge")+facet_wrap(~source)
x11()
ers%>%group_by(annee,methodeprospection2,source)%>%
    summarize(m=mean(ef_wetted_area),sd=sd(ef_wetted_area))%>%
    mutate(upper=m+sd,lower=m-sd)%>%
    ggplot()+geom_line(aes(x=annee,y=m,color=methodeprospection2),size=1)+
    geom_errorbar(aes(x=annee,ymin=lower,ymax=upper,color=methodeprospection2),position="dodge")+facet_wrap(~source)

#...........................................................
#Etude de la densité suivant l'année
x11()
par(mar=c(3,3,2,1))
plot(ers_full$d~ers_full$annee,main=iconv("Densité d'individus observés par opérations de pêche par années","UTF8"),
		las=1,cex.axis=0.7,xlim=c(min(ers_full$annee),max(ers_full$annee)))

ers_full[ers_full$d>140&!(is.na(ers_full$d)),]
# 22 sur 46 sont sur la Vilaine





library(lattice)
for(i in c("n150","n150_300","n300_450","n450_600","n600_750","n750_900","n900","totalnumber","n600")){
	x11()
	print(densityplot(ers[,i],xlab=paste(i)))
	x11()
	print(densityplot(log(ers[,i]),xlab=paste("log(",i,")")))
}

library(MASS)
for(i in c("n150","n150_300","n300_450","n450_600","n600_750","n750_900","n900","totalnumber")){
	x11()
	print(truehist(ers[,i],xlab=paste(i)))
	x11()
	print(truehist(log(ers[,i]),xlab=paste("log(",i,")")))
}

i<-"totalnumber"
truehist(log(ers[,i]+1),xlab=paste("log(",i,"+1)"))

truehist(ers$totalnumber)
fit.g<-fitdistr(ers$totalnumber,"gamma")
fit.p<-fitdistr(ers$totalnumber,"poisson")
x<-seq(from=0,to=250,by=1)
y.p<-dpois(x,lambda=fit.p$estimate)	
lines(x,y.p,col="red")


truehist(ers$n150[ers$n150>0])
fit.g<-fitdistr(ers$n150[ers$n150>0],"gamma")




for(i in c("d","d_150","d_150_300","d_300_450","d_450_600","d_600_750","d_750_900","d_900")){
	x11()
	print(densityplot(ers[,i],xlab=paste(i)))
	x11()
	print(densityplot(log(ers[,i]),xlab=paste("log(",i,")")))
}


table(as.factor(ers$objectifpeche),ers$op_cd_objectifpeche)
gg<-ggplot(data=ers)
#Nombre de pêche électrique par month et par année
table(ers$annee)
x11()
gg+geom_bar(aes(x=month,fill=..count..),binwidth=1)+facet_wrap(~annee)+opts(title="Number of electrofishing")
x11()
gg+geom_bar(aes(x=week,fill=..count..),binwidth=1)+facet_wrap(~annee)+opts(title="Number of electrofishing")
x11()
gg+geom_bar(aes(x=as.factor(op_cd_objectifpeche),fill=..count..),binwidth=1)+facet_wrap(~annee)+opts(title="Number of electrofishing")
x11()
gg+geom_bar(aes(x=objectifpeche,fill=..count..),binwidth=1)+facet_wrap(~annee)+opts(title="Number of electrofishing")
table(ers$op_cd_objectifpeche)


table(ers$moyenprospection)


## A supprimer ? st_id 04636705 EPA (848)  (cf mail Laurent 3/06/2010)
## Cette station n'est pas dans le jeu de données ers

#Nb d'opération de peche
dim(ers)

#Nb de stations
length(ers$st_id[!(duplicated(ers$st_id))])

#Pourcentage d'occurence positive
sapply(list(ers$n150[ers$n150>0],ers$n150_300[ers$n150_300>0],
				ers$n300_450[ers$n300_450>0],ers$n450_600[ers$n450_600>0],
				ers$n600_750[ers$n600_750>0],ers$n750_900[ers$n750_900>0],
				ers$n900[ers$n900>0],ers$n600[ers$n600>0],
				ers$totalnumber[ers$totalnumber>0]),length)/dim(ers)[1]*100

#Nb d'anguilles jaunes échantillonnées
sapply(list(ers$n150[ers$n150>0],ers$n150_300[ers$n150_300>0],
				ers$n300_450[ers$n300_450>0],ers$n450_600[ers$n450_600>0],
				ers$n600_750[ers$n600_750>0],ers$n750_900[ers$n750_900>0],
				ers$n900[ers$n900>0],ers$n600[ers$n600>0],
				ers$totalnumber[ers$totalnumber>0]),sum)/sum(ers$totalnumber)*100

#...................................................................................................
#Moyenne par occurence
x11()
plot(tapply(ers$totalnumber[ers$totalnumber>0],ers$annee[ers$totalnumber>0]))
#moyenne
year<-seq(min(ers$annee),max(ers$annee))
moy<-tapply(log(ers$totalnumber[ers$totalnumber>0]),ers$annee[ers$totalnumber>0],mean)
moy150<-tapply(log(ers$n150[ers$n150>0]),ers$annee[ers$n150>0],mean)
moy150_300<-tapply(log(ers$n150_300[ers$n150_300>0]),ers$annee[ers$n150_300>0],mean)
moy300_450<-tapply(log(ers$n300_450[ers$n300_450>0]),ers$annee[ers$n300_450>0],mean)
moy450_600<-tapply(log(ers$n450_600[ers$n450_600>0]),ers$annee[ers$n450_600>0],mean)
moy600_750<-tapply(log(ers$n600_750[ers$n600_750>0]),ers$annee[ers$n600_750>0],mean)
moy750_900<-tapply(log(ers$n750_900[ers$n750_900>0]),ers$annee[ers$n750_900>0],mean)
moy900<-tapply(log(ers$n900[ers$n900>0]),ers$annee[ers$n900>0],mean)
moy600_900<-tapply(log(ers$n600[ers$n600>0]),ers$annee[ers$n600>0],mean)
#variance
va<-tapply(log(ers$totalnumber[ers$totalnumber>0]),ers$annee[ers$totalnumber>0],var)
va150<-tapply(log(ers$n150[ers$n150>0]),ers$annee[ers$n150>0],var)
va150_300<-tapply(log(ers$n150_300[ers$n150_300>0]),ers$annee[ers$n150_300>0],var)
va300_450<-tapply(log(ers$n300_450[ers$n300_450>0]),ers$annee[ers$n300_450>0],var)
va450_600<-tapply(log(ers$n450_600[ers$n450_600>0]),ers$annee[ers$n450_600>0],var)
va600_750<-tapply(log(ers$n600_750[ers$n600_750>0]),ers$annee[ers$n600_750>0],var)
va750_900<-tapply(log(ers$n750_900[ers$n750_900>0]),ers$annee[ers$n750_900>0],var)
va900<-tapply(log(ers$n900[ers$n900>0]),ers$annee[ers$n900>0],var)
va600_900<-tapply(log(ers$n600[ers$n600>0]),ers$annee[ers$n600>0],var)

plot(moy,type="o",pch="+",xaxt="n",xlab="",ylim=c(0,4),col="black",main=iconv("Moyenne par occurence par année","UTF8"))
axis(1,1:length(year),year,las=2,cex=0.8)
lines(moy150,type="o",pch="+",col="blue")
lines(moy150_300,type="o",pch="+",col="cyan")
lines(moy300_450,type="o",pch="+",col="green")
lines(moy450_600,type="o",pch="+",col="orange")
#lines(moy600_750,type="o",pch="+",col="brown")
#lines(moy750_900,type="o",pch="+",col="purple")
#lines(moy900,type="o",pch="+",col="violet")
lines(moy600_900,type="o",pch="+",col="red")
legend(locator(1),c("totalnumber","150","150_300","300_450","450_600","600_900"),lty=c(1,1,1,1,1,1),
		col=c("black","blue","cyan","green","orange","red"),cex=0.68,merge=T,bty="n")

matplot(ers$op_cd_objectifpeche,ers$annee)
matplot(table(ers$op_cd_objectifpeche,ers$annee))
matplot(table(ers$op_cd_objectifpeche,ers$annee),type="l")
matplot(t(table(ers$op_cd_objectifpeche,ers$annee),type="l"))
plot(tapply(ers$distance_sea,ers$annee,mean))
plot(tapply(ers$distance_sea,ers$annee,mean),type="h")
plot(x<-1984:2008,tapply(ers$distance_sea,ers$annee,mean,na.rm=T),type="h")
plot(x<-1984:2008,tapply(ers$distance_sea,ers$annee,quantil,na.rm=T),type="l")
plot(tapply(ers$distance_sea,ers$annee,quantile,na.rm=T,p=.5),type="l")
plot(1984:2008,tapply(ers$distance_sea,ers$annee,quantile,na.rm=T,p=.5),type="l")
plot(1984:2008,tapply(ers$distance_sea,ers$annee,quantile,na.rm=T,p=.25),type="l")
plot(1984:2008,tapply(ers$distance_sea,ers$annee,quantile,na.rm=T,p=.75),type="l")



ers%>%group_by(annee,methodeprospection)%>%summarize(p=sum(n150>0,na.rm=T)/n())%>%
    ggplot(aes(x=annee,y=p,col=methodeprospection))+geom_point()+geom_line()


ers%>%group_by(annee,methodeprospection)%>%summarize(p=sum(is.na(n150))/n())%>%
    ggplot(aes(x=annee,y=p,fill=methodeprospection))+geom_col(,position="dodge")    

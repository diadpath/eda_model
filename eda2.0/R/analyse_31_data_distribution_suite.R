# Analyse de la distribution des différentes variables dans le jeu de données
# Lancer à partir de la ligne 96 à 207
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#..................................................................................................
#Relative Frequency Histogram
print("Relative Frequency Histogram")
for(i in c("n150","n150_300","n300_450","n450_600","n600_750","n750_900","n900","n600","totalnumber")){
	if (i%in%colnames(ers)){
		x11()
		print(truehist(ers[,i],xlab=paste(i),main=paste("Relative Frequency Histogram of the",i,sep=" "),prob=T))
	}
}

#Histogramme des données non nulles
print("Relative Frequency Histogram of the non-null data")
for(i in c("n150","n150_300","n300_450","n450_600","n600_750","n750_900","n900","n600","totalnumber")){
	if (i%in%colnames(ers)){
		x11()
		print(truehist(subset(ers[,i],ers[,i]>0),xlab=paste(i,">0"),main=paste("Relative Frequency Histogram of the non-null data of",eol="\n",i,sep=" "),prob=T))
	}
}

#..................................................................................................


#Histogramme des données NON NULLES en log
print("Relative Frequency Histogram of the log transformed non-null data")
for(i in c("n150","n150_300","n300_450","n450_600","n600_750","n750_900","n900","n600","totalnumber")){
	if (i%in%colnames(ers)){
		x11()
		print(truehist(log(subset(ers[,i],ers[,i]>0)),xlab=paste("log(",i,">0 )",sep=" "),main=paste("Relative Frequency Histogram",eol="\n","of the log transformed non-null data of",eol="\n",i,sep=" "),prob=T))
	}
}

#Distribution des données
print("Normal Q-Q Plot of the log transformed non-null data")
for(i in c("n150","n150_300","n300_450","n450_600","n600_750","n750_900","n900","n600","totalnumber")){
	if (i%in%colnames(ers)){
		x11()
		qqnorm(log(subset(ers[,i],ers[,i]>0)),xlab=paste("log(",i,">0 )",sep=" "),main=paste("Normal Q-Q Plot",eol="\n","of the log transformed non-null data of",eol="\n",i,sep=" "))
		qqline(log(subset(ers[,i],ers[,i]>0)))
	}
}




#................................................................................................................................
#RAPPORT EDA ONEMA
#Relation Altitude-Distance à la mer
ugaList<-levels(as.factor(ccm$uga))
x11()
if (secteur=="France") par(mfrow=c(4,3)) 
sapply(ugaList, 
		function(x) plot(elev_mean~distance_sea, 
					data=ccm, subset=(uga %in% x), main =x,
					xlim=c(0,10), ylim=c(0,100),
					pch=20))

for(i in 1:length(ugaList)){
	x11()
	plot(ccm$elev_mean[ccm$uga%in%ugaList[i]]~ccm$distance_sea[ccm$uga%in%ugaList[i]],
			main=ugaList[i],xlab="distance_sea",ylab="elev_mean",xlim=c(0,1000),ylim=c(0,3500))
}

for(i in 1:length(ugaList)){
	x11()
	plot(ers$elev_mean[ers$uga%in%ugaList[i]]~ers$distance_sea[ers$uga%in%ugaList[i]],
			main=ugaList[i],xlab="distance_sea",ylab="elev_mean",xlim=c(0,1000),ylim=c(0,3500))
}

#Relation Altitude-Distance à la source
ugaList<-levels(as.factor(ccm$uga))
x11()
if (secteur=="France")par(mfrow=c(4,3)) 
sapply(ugaList, 
		function(x) plot(elev_mean~distance_source, 
					data=ccm, subset=(uga %in% x), main =x,
					xlim=c(0,10), ylim=c(0,100),
					pch=20))

for(i in 1:length(ugaList)){
	x11()
	plot(ccm$elev_mean[ccm$uga%in%ugaList[i]]~ccm$distance_source[ccm$uga%in%ugaList[i]],
			main=ugaList[i],xlab="distance_source",ylab="elev_mean",xlim=c(0,1000),ylim=c(0,3500))
}

for(i in 1:length(ugaList)){
	x11()
	plot(ers$elev_mean[ers$uga%in%ugaList[i]]~ers$distance_source[ers$uga%in%ugaList[i]],
			main=ugaList[i],xlab="distance_source",ylab="elev_mean",xlim=c(0,1000),ylim=c(0,3500))
}

##Etude Elevation en fonction de la distance à la mer par UGA (Rapport EDA)
for(i in 1:length(ugaList)){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/Elevation_Dsea_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	plot(ccm$elev_mean[ccm$uga%in%ugaList[i]]~ccm$distance_sea[ccm$uga%in%ugaList[i]],
			main=ugaList[i],xlab="distance_sea (km)",ylab="elev_mean (m)",col=1,pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$elev_mean[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
	points(ccm$elev_mean[ccm$uga%in%ugaList[i]&ccm$ersdata==2]~ccm$distance_sea[ccm$uga%in%ugaList[i]&ccm$ersdata==2],
			col="red",pch=21,bg="red") 
	legend("topleft","ers",col="red",bty="n",pch=20,text.col="red")
	dev.off()
	
}

##Etude Elevation en fonction de la distance à la source par UGA (Rapport EDA)
for(i in 1:length(ugaList)){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/Elevation_Dsource_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	plot(ccm$elev_mean[ccm$uga%in%ugaList[i]]~ccm$distance_source[ccm$uga%in%ugaList[i]],
			main=ugaList[i],xlab="distance_source (km)",ylab="elev_mean (m)",col=1,pch=21,bg=1)
#identify(ccm$distance_source[ccm$uga%in%ugaList[i]],ccm$elev_mean[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
	points(ccm$elev_mean[ccm$uga%in%ugaList[i]&ccm$ersdata==2]~ccm$distance_source[ccm$uga%in%ugaList[i]&ccm$ersdata==2],
			col="red",pch=21,bg="red")
	legend("topright","ers",col="red",bty="n",pch=20,text.col="red")
	dev.off()
	
}

#Etude cs_nbdams en fonction de la distance à la mer par UGA (Rapport EDA)
ugaList<-levels(as.factor(ccm$uga))
for(i in 1:length(ugaList)){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsea_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	plot(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],
			main=ugaList[i],xlab="distance_sea (km)",ylab="cs_nbdams",
			ylim=range(ccm$cs_nbdams[ccm$uga%in%ugaList[i]]),xlim=range(ccm$distance_sea[ccm$uga%in%ugaList[i]]),pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
	points(ccm$distance_sea[ccm$uga%in%ugaList[i]&ccm$ersdata==2],ccm$cs_nbdams[ccm$uga%in%ugaList[i]&ccm$ersdata==2],col="red",pch=21,bg="red")
	legend("topleft","ers",col="red",bty="n",pch=20,text.col="red")
	dev.off()
}
if (secteur=="Basque"){
	ugaList<-levels(as.factor(ccm$uga))
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/cs_score_Dsea_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		plot(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_score[ccm$uga%in%ugaList[i]],
				main=ugaList[i],xlab="distance_sea (km)",ylab="cs_score",
				ylim=range(ccm$cs_score[ccm$uga%in%ugaList[i]]),xlim=range(ccm$distance_sea[ccm$uga%in%ugaList[i]]),pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
		points(ccm$distance_sea[ccm$uga%in%ugaList[i]&ccm$ersdata==2],ccm$cs_score[ccm$uga%in%ugaList[i]&ccm$ersdata==2],col="red",pch=21,bg="red")
		legend("topleft","ers",col="red",bty="n",pch=20,text.col="red")
		dev.off()
	}
}

#Etude cs_nbdams en fonction de la distance à la source par UGA (Rapport EDA)
ugaList<-levels(as.factor(ccm$uga))
for(i in 1:length(ugaList)){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsource_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	plot(ccm$distance_source[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],
			main=ugaList[i],xlab="distance_source (km)",ylab="cs_nbdams",
			ylim=range(ccm$cs_nbdams[ccm$uga%in%ugaList[i]]),xlim=range(ccm$distance_source[ccm$uga%in%ugaList[i]]),pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
	points(ccm$distance_source[ccm$uga%in%ugaList[i]&ccm$ersdata==2],ccm$cs_nbdams[ccm$uga%in%ugaList[i]&ccm$ersdata==2],col="red",pch=21,bg="red")
	legend("topright","ers",col="red",bty="n",pch=20,text.col="red")
	dev.off()
}

if (secteur=="Basque"){
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/cs_score_Dsource_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		plot(ccm$distance_source[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],
				main=ugaList[i],xlab="distance_source (km)",ylab="cs_score",
				ylim=range(ccm$cs_nbdams[ccm$uga%in%ugaList[i]]),xlim=range(ccm$distance_source[ccm$uga%in%ugaList[i]]),pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
		points(ccm$distance_source[ccm$uga%in%ugaList[i]&ccm$ersdata==2],ccm$cs_nbdams[ccm$uga%in%ugaList[i]&ccm$ersdata==2],col="red",pch=21,bg="red")
		legend("topright","ers",col="red",bty="n",pch=20,text.col="red")
		dev.off()
	}
}

#Etude cs_nbdams en fonction de la distance à la mer par UGA suivant la présence/absence (Rapport EDA)
ugaList<-levels(as.factor(ccm$uga))
library(ggplot2)

for(i in 1:length(ugaList)){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsea_presence_absense",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	dat<-ccm[ccm$uga%in%ugaList[i],]
	dat$electrofished[dat$ersdata==1]=FALSE
	dat$electrofished[dat$ersdata==2]=TRUE
	dat$ersdata=as.factor(dat$ersdata)
	dat$meand[is.na(dat$meand)]<-0.01
	g<-ggplot(dat,aes(x=distance_sea,y=cs_nbdams))
	g<-g+ opts(title=ugaList[i])+xlab("distance_sea (km)")+ylab("cs_nbdams")+
			geom_point(aes(col=electrofished,size=meand))+scale_colour_manual(values=c("FALSE"="red","TRUE"="black"))
	print(g)
	dev.off()
	rm(dat)
}
if (secteur=="Basque"){
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csscore_Dsea_presence_absense",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		dat<-ccm[ccm$uga%in%ugaList[i],]
		dat$electrofished[dat$ersdata==1]=FALSE
		dat$electrofished[dat$ersdata==2]=TRUE
		dat$ersdata=as.factor(dat$ersdata)
		dat$meand[is.na(dat$meand)]<-0.01
		g<-ggplot(dat,aes(x=distance_sea,y=cs_score))
		g<-g+ opts(title=ugaList[i])+xlab("distance_sea (km)")+ylab("cs_score")+
				geom_point(aes(col=electrofished,size=meand))+scale_colour_manual(values=c("FALSE"="red","TRUE"="black"))
		print(g)
		dev.off()
		rm(dat)
	}
}

#Etude cs_nbdams en fonction de la distance à la source par UGA suivant la présence/absence (Rapport EDA)
for(i in 1:length(ugaList)){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsource_presence_absense",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	dat<-ccm[ccm$uga%in%ugaList[i],]
	dat$electrofished[dat$ersdata==1]=FALSE
	dat$electrofished[dat$ersdata==2]=TRUE
	dat$ersdata=as.factor(dat$ersdata)
	dat$meand[is.na(dat$meand)]<-0.01
	g<-ggplot(dat,aes(x=distance_source,y=cs_nbdams))
	g<-g+ opts(title=ugaList[i])+xlab("distance_source (km)")+ylab("cs_nbdams")+
			geom_point(aes(col=electrofished,size=meand))+scale_colour_manual(values=c("FALSE"="red","TRUE"="black"))
	print(g)
	dev.off()
	rm(dat)
}
if (secteur=="Basque"){
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csscore_Dsource_presence_absense",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		dat<-ccm[ccm$uga%in%ugaList[i],]
		dat$electrofished[dat$ersdata==1]=FALSE
		dat$electrofished[dat$ersdata==2]=TRUE
		dat$ersdata=as.factor(dat$ersdata)
		dat$meand[is.na(dat$meand)]<-0.01
		g<-ggplot(dat,aes(x=distance_source,y=cs_score))
		g<-g+ opts(title=ugaList[i])+xlab("distance_source (km)")+ylab("cs_score")+
				geom_point(aes(col=electrofished,size=meand))+scale_colour_manual(values=c("FALSE"="red","TRUE"="black"))
		print(g)
		dev.off()
		rm(dat)
	}
}

ugaList<-levels(as.factor(ccm$uga))
for(i in 1:length(ugaList)){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsource_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	plot(ccm$distance_source[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],
			main=ugaList[i],xlab="distance_source (km)",ylab="cs_nbdams",
			ylim=range(ccm$cs_nbdams[ccm$uga%in%ugaList[i]]),xlim=range(ccm$distance_source[ccm$uga%in%ugaList[i]]),pch=21,bg=1)
#identify(ccm$distance_source[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
	points(ccm$distance_source[ccm$uga%in%ugaList[i]&ccm$ersprsabs==0],ccm$cs_nbdams[ccm$uga%in%ugaList[i]&ccm$ersprsabs==0],col="blue",pch=21,bg="blue")  #absent
	points(ccm$distance_source[ccm$uga%in%ugaList[i]&ccm$ersprsabs==1],ccm$cs_nbdams[ccm$uga%in%ugaList[i]&ccm$ersprsabs==1],col="red",pch=21,bg="red")  #présent
	legend("topright",c("ers","prs","abs"),col=c("black","red","blue"),bty="n",pch=20,text.col=c("black","red","blue"))
	dev.off()
}

#Etude cs_nbdams en fonction de l'altitude par UGA suivant la présence/absence (Rapport EDA)
for(i in 1:length(ugaList)){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_elev_mean_presence_absense",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	dat<-ccm[ccm$uga%in%ugaList[i],]
	dat$electrofished[dat$ersdata==1]=FALSE
	dat$electrofished[dat$ersdata==2]=TRUE
	dat$ersdata=as.factor(dat$ersdata)
	dat$meand[is.na(dat$meand)]<-0.01
	g<-ggplot(dat,aes(x=elev_mean,y=cs_nbdams))
	g<-g+ opts(title=ugaList[i])+xlab("elevation_mean (m)")+ylab("cs_nbdams")+
			geom_point(aes(col=electrofished,size=meand))+scale_colour_manual(values=c("FALSE"="red","TRUE"="black"))
	print(g)
	dev.off()
	rm(dat)
}
if (secteur=="Basque"){
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csscore_elev_mean_presence_absense",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		dat<-ccm[ccm$uga%in%ugaList[i],]
		dat$electrofished[dat$ersdata==1]=FALSE
		dat$electrofished[dat$ersdata==2]=TRUE
		dat$ersdata=as.factor(dat$ersdata)
		dat$meand[is.na(dat$meand)]<-0.01
		g<-ggplot(dat,aes(x=elev_mean,y=cs_score))
		g<-g+ opts(title=ugaList[i])+xlab("elevation_mean (m)")+ylab("cs_score")+
				geom_point(aes(col=electrofished,size=meand))+scale_colour_manual(values=c("FALSE"="red","TRUE"="black"))
		print(g)
		dev.off()
		rm(dat)
	}
}

ugaList<-levels(as.factor(ccm$uga))
for(i in 1:length(ugaList)){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsource_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	plot(ccm$elev_mean[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],
			main=ugaList[i],xlab="elevation",ylab="cs_nbdams",
			ylim=range(ccm$cs_nbdams[ccm$uga%in%ugaList[i]]),xlim=range(ccm$elev_mean[ccm$uga%in%ugaList[i]]),pch=21,bg=1)
#identify(ccm$elev_mean[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
	points(ccm$elev_mean[ccm$uga%in%ugaList[i]&ccm$ersprsabs==0],ccm$cs_nbdams[ccm$uga%in%ugaList[i]&ccm$ersprsabs==0],col="blue",pch=21,bg="blue")  #absent
	points(ccm$elev_mean[ccm$uga%in%ugaList[i]&ccm$ersprsabs==1],ccm$cs_nbdams[ccm$uga%in%ugaList[i]&ccm$ersprsabs==1],col="red",pch=21,bg="red")  #présent
	legend("topleft",c("ers","prs","abs"),col=c("black","red","blue"),bty="n",pch=20,text.col=c("black","red","blue"))
	dev.off()
}

#Etude de la distance à la mer (<=10km) en fonction elev_mean(>=50m) (Rapport EDA)
for(i in c(1,2,3,4,6,9,10)){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/Elevation50_Dsea_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	plot(ccm$distance_sea[ccm$uga%in%ugaList[i]&ccm$distance_sea<=10&ccm$elev_mean>=50],ccm$elev_mean[ccm$uga%in%ugaList[i]&ccm$distance_sea<=10&ccm$elev_mean>=50],
			main=ugaList[i],xlab="distance_sea (km)",ylab="elev_mean (m)",pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$elev_mean[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
	points(ccm$distance_sea[ccm$uga%in%ugaList[i]&ccm$ersdata==2&ccm$distance_sea<=10&ccm$elev_mean>=50],ccm$elev_mean[ccm$uga%in%ugaList[i]&ccm$ersdata==2&ccm$distance_sea<=10&ccm$elev_mean>=50],col="red",pch=21,bg="red")
	dev.off()
}

for(i in 1:length(ugaList)){
	x11()
	plot(ers_full$distance_sea[ers_full$uga%in%ugaList[i]],ers_full$cs_nbdams[ers_full$uga%in%ugaList[i]],main=ugaList[i])
	identify(ers_full$distance_sea,ers_full$cs_nbdams,ers_full$st_id,n=10)
	x11()
	plot(ers$distance_sea[ers$uga%in%ugaList[i]],ers$cs_nbdams[ers$uga%in%ugaList[i]],main=ugaList[i])
	identify(ers$distance_sea,ers$cs_nbdams,ers$st_id,n=10)
}

wsoList<-levels(as.factor(ers_full$wso_id))
for(i in 1:63){
	if(length(ers_full$cs_nbdams[ers_full$wso_id%in%wsoList[i]])>20){
		x11()
		plot(ers_full$distance_sea[ers_full$wso_id%in%wsoList[i]],ers_full$cs_nbdams[ers_full$wso_id%in%wsoList[i]],main=wsoList[i])
	}
}
for(i in 64:126){
	if(length(ers_full$cs_nbdams[ers_full$wso_id%in%wsoList[i]])>20){
		x11()
		plot(ers_full$distance_sea[ers_full$wso_id%in%wsoList[i]],ers_full$cs_nbdams[ers_full$wso_id%in%wsoList[i]],main=wsoList[i])
	}
}
for(i in 127:length(wsoList)){
	if(length(ers_full$cs_nbdams[ers_full$wso_id%in%wsoList[i]])>20){
		x11()
		plot(ers_full$distance_sea[ers_full$wso_id%in%wsoList[i]],ers_full$cs_nbdams[ers_full$wso_id%in%wsoList[i]],main=wsoList[i])
	}
}


#Etude de la distance à la source (<=10km) en fonction elev_mean(>=50m) (Rapport EDA)
for(i in c(1,2,3,4,6,9,10)){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/Elevation50_Dsource_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	plot(ccm$distance_source[ccm$uga%in%ugaList[i]&ccm$distance_source<=10&ccm$elev_mean>=50],ccm$elev_mean[ccm$uga%in%ugaList[i]&ccm$distance_source<=10&ccm$elev_mean>=50],
			main=ugaList[i],xlab="distance_source (km)",ylab="elev_mean (m)",pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$elev_mean[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
	points(ccm$distance_source[ccm$uga%in%ugaList[i]&ccm$ersdata==2&ccm$distance_source<=10&ccm$elev_mean>=50],ccm$elev_mean[ccm$uga%in%ugaList[i]&ccm$ersdata==2&ccm$distance_source<=10&ccm$elev_mean>=50],col="red",pch=21,bg="red")
	dev.off()
}

for(i in 1:length(ugaList)){
	x11()
	plot(ers_full$distance_source[ers_full$uga%in%ugaList[i]],ers_full$cs_nbdams[ers_full$uga%in%ugaList[i]],main=ugaList[i])
	identify(ers_full$distance_source,ers_full$cs_nbdams,ers_full$st_id,n=10)
	x11()
	plot(ers$distance_source[ers$uga%in%ugaList[i]],ers$cs_nbdams[ers$uga%in%ugaList[i]],main=ugaList[i])
	identify(ers$distance_source,ers$cs_nbdams,ers$st_id,n=10)
}

wsoList<-levels(as.factor(ers_full$wso_id))
for(i in 1:63){
	if(length(ers_full$cs_nbdams[ers_full$wso_id%in%wsoList[i]])>20){
		x11()
		plot(ers_full$distance_source[ers_full$wso_id%in%wsoList[i]],ers_full$cs_nbdams[ers_full$wso_id%in%wsoList[i]],main=wsoList[i])
	}
}
for(i in 64:126){
	if(length(ers_full$cs_nbdams[ers_full$wso_id%in%wsoList[i]])>20){
		x11()
		plot(ers_full$distance_source[ers_full$wso_id%in%wsoList[i]],ers_full$cs_nbdams[ers_full$wso_id%in%wsoList[i]],main=wsoList[i])
	}
}
for(i in 127:length(wsoList)){
	if(length(ers_full$cs_nbdams[ers_full$wso_id%in%wsoList[i]])>20){
		x11()
		plot(ers_full$distance_source[ers_full$wso_id%in%wsoList[i]],ers_full$cs_nbdams[ers_full$wso_id%in%wsoList[i]],main=wsoList[i])
	}
}
#Etude du nombre de barrages cumulés en fonction de l'effectif
plot(table(ers$cs_nbdams))
#Classes de barrages
ers$cl_cs_nbdams[ers$cs_nbdams<=15]<-"[0-15]"
ers$cl_cs_nbdams[ers$cs_nbdams>15]<-"]15-25]"
ers$cl_cs_nbdams[ers$cs_nbdams>25]<-"]25-35]"
ers$cl_cs_nbdams[ers$cs_nbdams>35]<-"]35-45]"
ers$cl_cs_nbdams[ers$cs_nbdams>45]<-"]45-55]"
ers$cl_cs_nbdams[ers$cs_nbdams>55]<-"]55-65]"
ers$cl_cs_nbdams[ers$cs_nbdams>65]<-"]65-75]"
ers$cl_cs_nbdams[ers$cs_nbdams>75]<-"]75-85]"
ers$cl_cs_nbdams[ers$cs_nbdams>85]<-"]85-95]"
ers$cl_cs_nbdams[ers$cs_nbdams>95]<-"]95-105]"
ers$cl_cs_nbdams[ers$cs_nbdams>105]<-">105"

ers_full[ers_full$totalnumber>400,c("uga","wso_id","wso1_id","st_id","annee","d","totalnumber","cs_nbdams","distance_sea","ef_wetted_area")]
ers[ers$totalnumber>400,c("uga","wso_id","wso1_id","st_id","annee","d","totalnumber","nbp1","cs_nbdams","distance_sea","ef_wetted_area")]
ers[ers$d>50,c("uga","wso_id","wso1_id","st_id","annee","d","totalnumber","nbp1","cs_nbdams","distance_sea","ef_wetted_area")]

#Etude de l'effectif suivant les classes de barrages (Rapport EDA)
jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/","Part_Effectif_Cldams",".jpeg",sep=""), width = 480, height = 480,quality=100)
par(cex=0.65)
plot(tapply(ers$totalnumber,ers$cl_cs_nbdams,sum)/sum(tapply(ers$totalnumber,ers$cl_cs_nbdams,sum)),type="h",xaxt="n",lwd=3,ylim=c(0,1),xlab=iconv("Cumulated number of dams","UTF8"),ylab=iconv("proportion of the total number (%)","UTF8"))
axis(1,c("[0-15]","]15-25]","]25-35]","]35-45]","]45-55]","]55-65]","]65-75]","]75-85]","]85-95]","]95-105]",">105"),at=1:11)
dev.off()
jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/","Effectif_Cldams",".jpeg",sep=""), width = 480, height = 480,quality=100)
par(cex=0.65)
boxplot(ers$totalnumber~ers$cl_cs_nbdams,ylab="totalnumber",las=1)
dev.off()


ers<-ers[order(ers$annee),]
ugaList<-levels(as.factor(ers$uga))
#i<-6 #Loire  i<-4 Corse
for(i in 1:length(ugaList)){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/Effectif_csnbdams_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	x11();par(cex=0.65)
	boxplot(ers$totalnumber[ers$uga%in%ugaList[i]]~ers$cl_cs_nbdams[ers$uga%in%ugaList[i]],main=ugaList[i],ylab="totalnumber",xlab="classe cs_nbdams")
	dev.off()
}

for(i in 1:length(ugaList)){
	x11();par(cex=0.65)
	boxplot(ers$totalnumber[ers$uga%in%ugaList[i]]~ers$distance_sea[ers$uga%in%ugaList[i]],main=ugaList[i],xlab="distance_sea",ylab="totalnumber")
}

for(i in 1:length(ugaList)){
	x11();par(cex=0.65)
	boxplot(ers$totalnumber[ers$uga%in%ugaList[i]]~ers$distance_source[ers$uga%in%ugaList[i]],main=ugaList[i],xlab="distance_sea",ylab="totalnumber")
} 

for(i in 1:length(ugaList)){
	x11();par(cex=0.65)
	boxplot(ers$d[ers$uga%in%ugaList[i]]~ers$cl_cs_nbdams[ers$uga%in%ugaList[i]],main=ugaList[i],ylab=iconv("densité","UTF8"),xlab="classe cs_nbdams")
}

for(i in 1:length(ugaList)){
	x11();par(cex=0.65)
	boxplot(ers$d[ers$uga%in%ugaList[i]]~ers$distance_sea[ers$uga%in%ugaList[i]],main=ugaList[i],xlab="distance_sea",ylab=iconv("densité","UTF8"))
}

for(i in 1:length(ugaList)){
	x11();par(cex=0.65)
	boxplot(ers$d[ers$uga%in%ugaList[i]]~ers$distance_source[ers$uga%in%ugaList[i]],main=ugaList[i],xlab="distance_sea",ylab=iconv("densité","UTF8"))
}
for(i in 1:length(ugaList)){
	x11();par(cex=0.8,mar=c(2.8, 4, 3, 2))
	boxplot(ers$d[ers$uga%in%ugaList[i]]~ers$annee[ers$uga%in%ugaList[i]],main=ugaList[i],ylab=iconv("densité","UTF8"),xlab="",cex.main=1.5,las=1)
}

for(i in 1:length(ugaList)){
	x11();par(cex=0.65,mar=c(2.8, 4, 3, 2))
	plot(ers$d[ers$uga%in%ugaList[i]]~ers$annee[ers$uga%in%ugaList[i]],main=ugaList[i],ylab=iconv("densité","UTF8"),xlab="",las=1,cex.main=1.5)
}

#Problème relevé pour : gid=80986, wso1_id=124946, st_id=01620070, annee=1997  -- totalnumber=744 !!! et cs_nbdams=62 !!
mean(ers$totalnumber[ers$annee==1997&ers$uga=="ArtoisPicardie"])
mean(ers$n150[ers$annee==1997&ers$uga=="ArtoisPicardie"])  #mean 26  ///  78 (4 fois plus)
mean(ers$n150_300[ers$annee==1997&ers$uga=="ArtoisPicardie"]) #153.7 ///  456 (3 fois plus)
mean(ers$n300_450[ers$annee==1997&ers$uga=="ArtoisPicardie"]) #44.3 ///   127 (3 fois plus)
mean(ers$n450_600[ers$annee==1997&ers$uga=="ArtoisPicardie"]) #26.3 /// 74
#sur même cours d'eau la même année (en amont)
ers[ers$wso_id=="84139"&ers$annee=="1997",c("st_id","wso1_id","cs_nbdams","totalnumber","n150","n150_300","n300_450","n450_600")]
#seulement 1 anguille de trouvée !! 
#sur même cours d'eau la même année (en amont)
ers[ers$wso_id=="84139"&ers$annee=="1997",c("st_id","wso1_id","cs_nbdams","totalnumber","n150","n150_300","n300_450","n450_600")]

#Description des données
table(ers$uga)
#Pour la Meuse : 26 opérations avec 0 effectif (étrange)
# Analyse de la distribution des différentes variables dans le jeu de données
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################


ugaList<-levels(as.factor(ers$uga))
if (secteur=="Ireland"){
	ugaList<-"Ireland"
}
ugaList<-levels(as.factor(ers$uga))
if (secteur=="Meuse"){
	ugaList<-"Meuse"
}

if (secteur=="Meuse"){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/NbElectrofishing_",ugaList,".jpeg",sep=""), width = 480, height = 480,quality=100)
	plot(dimnames(table(ers$annee,ers$op_gis_layername))[[1]],table(ers$annee,ers$op_gis_layername)[,1],xlab="Year",ylab="Nb of electrofishing sampling",type="b")
	points(dimnames(table(ers$annee,ers$op_gis_layername))[[1]],table(ers$annee,ers$op_gis_layername)[,2],type="b",col="red")
	legend("topleft",legend=c("France","Belgium"),col=c("black","red"),pch=1,lty=1)
	dev.off()
} else {
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/NbElectrofishing_",ugaList,".jpeg",sep=""), width = 480, height = 480,quality=100)
	plot(table(ers$annee),xlab="Year",ylab="Number of electrofishing surveys",ylim=c(0, 2000))
	dev.off()
}

install.packages('dplyr')
require('dplyr')
if(secteur!="Crepe"){
#Nb operation by year and month
	library(ggplot2)
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/NbOp_year_month_",ugaList,".jpeg",sep=""), width = 480, height = 480,quality=100)
	if (secteur=="Meuse"){
		dat<-ers
		require(dplyr)
		datshort<-select(dat,annee,month,op_gis_layername)%.%group_by(annee,month,op_gis_layername)%.%summarize(n=n())
		colnames(datshort)[3]<-"zone"
		datshort[,3]<-as.factor(datshort[,3])
		levels(datshort[,3])<-c("France","Belgium")
		g<-ggplot(data=datshort)
		g<-g+geom_raster(aes(x=annee,y=month,fill=n))+ xlab("year")+ylab("month")+scale_fill_gradient(low="deepskyblue",high="red")+
				scale_y_continuous(breaks=1:12)+theme(panel.grid.minor = element_blank())+
				facet_wrap(~zone)
		print(g)
		dev.off()
		rm(dat)
	} else {
		dat<-ers
		require(dplyr)
		datshort<-select(dat,annee,month)%.%group_by(annee,month)%.%summarize(n=n())
		g<-ggplot(data=datshort)
		g<-g+geom_raster(aes(x=annee,y=month,fill=n))+ xlab("year")+ylab("month")+scale_fill_gradient(low="deepskyblue",high="red")+
				scale_y_continuous(breaks=1:12)+theme(panel.grid.minor = element_blank())
		print(g)
		dev.off()
		rm(dat)
	}
}

##Nb operation by year by wso_id
install.packages('hexbin')

require(hexbin)
jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/NbOp_year_wsoid_",ugaList,".jpeg",sep=""), width = 480, height = 480,quality=100)
dat<-ers
dat$wso_id=as.factor(dat$wso_id)
g<-ggplot(data=dat)
g+stat_binhex(aes(annee,wso_id),low="green", high="red")+ xlab("year")+ ylab("wso_id")
rm(dat)
dev.off()

if(secteur!="Crepe"){
	##Etude Elevation en fonction de la distance à la mer par UGA (Rapport EDA)
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/Elevation_Dsea_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		plot(ccm$elev_mean[ccm$uga%in%ugaList[i]]~ccm$distance_sea[ccm$uga%in%ugaList[i]],
				main=ugaList[i],xlab="cum_len_sea (km)",ylab="Elevation (m)",col=1,pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$elev_mean[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
		points(ccm$elev_mean[ccm$uga%in%ugaList[i]&ccm$ersdata==2]~ccm$distance_sea[ccm$uga%in%ugaList[i]&ccm$ersdata==2],
				col="red",pch=21,bg="red") 
		#legend("topleft","ers",col="red",bty="n",pch=20,text.col="red")
		dev.off()
		
	}
	ers
	
	##Etude Elevation en fonction de la distance à la source par UGA (Rapport EDA)
	if (!secteur%in%c("Crepe")){
		for(i in 1:length(ugaList)){
			jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/Elevation_Dsource_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
			plot(ccm$elev_mean[ccm$uga%in%ugaList[i]]~ccm$distance_source[ccm$uga%in%ugaList[i]],
					main=ugaList[i],xlab="Distance source (km)",ylab="Elevation (m)",col=1,pch=21,bg=1)
#identify(ccm$distance_source[ccm$uga%in%ugaList[i]],ccm$elev_mean[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
			points(ccm$elev_mean[ccm$uga%in%ugaList[i]&ccm$ersdata==2]~ccm$distance_source[ccm$uga%in%ugaList[i]&ccm$ersdata==2],
					col="red",pch=21,bg="red")
			#legend("topright","ers",col="red",bty="n",pch=20,text.col="red")
			dev.off()
			
		}
	}
}
#Etude cs_nbdams en fonction de la distance à la mer par UGA (Rapport EDA)
ugaList<-levels(as.factor(ccm$uga))
if (!secteur%in%c("Western","Anglian","Crepe","Ireland","Meuse")){
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsea_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		plot(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],
				main=ugaList[i],xlab="Distance sea (km)",ylab="Cumulative number of dams",
				ylim=range(ccm$cs_nbdams[ccm$uga%in%ugaList[i]]),xlim=range(ccm$distance_sea[ccm$uga%in%ugaList[i]]),pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
		points(ccm$distance_sea[ccm$uga%in%ugaList[i]&ccm$ersdata==2],ccm$cs_nbdams[ccm$uga%in%ugaList[i]&ccm$ersdata==2],col="red",pch=21,bg="red")
		#legend("topleft","ers",col="red",bty="n",pch=20,text.col="red")
		dev.off()
	}
} else if (secteur%in%c("Meuse")){
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsea_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	g<-ggplot(ccm,aes(x=distance_sea,y=cs_nbdams,))+
			ggtitle("Cumulated nb of dams vs distance in the Meuse")+
			geom_point(col="black")+
			geom_point(data=ers_full,col="red")+
			xlab("Distance sea (km)")+
			ylab("Cumulative number of dams")
	print(g)
	dev.off()
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/cs_height_Dsea_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	g<-ggplot(ccm,aes(x=distance_sea,y=cs_height,))+
			ggtitle("cumulated height of dam vs distance in the Meuse")+
			geom_point(col="black")+
			geom_point(data=ers_full,col="red")+
			xlab("Distance sea (km)")+
			ylab("Cumulative number of dams")
	print(g)
	dev.off()
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/cs_height_altitude_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	g<-ggplot(ccm,aes(x=elev_mean,y=cs_height,))+
			ggtitle("cumulated height of dam vs distance in the Meuse")+
			geom_point(col="black")+
			geom_point(data=ers_full,col="red")+
			xlab("elev_mean")+
			ylab("Cumulative number of dams")
	print(g)
	dev.off()
	
}

if(secteur=="Crepe"){
	ugaList<-levels(as.factor(ers$uga))
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsea_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	plot(ers$distance_sea,ers$cs_nbdams,
			main=ugaList[i],xlab="Distance sea (km)",ylab="Cumulative number of dams",
			ylim=range(ers$cs_nbdams),xlim=range(ers$distance_sea),pch=21,bg=1)
	dev.off()
	jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsource_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
	plot(ers$distance_source,ers$cs_nbdams,
			main=ugaList[i],xlab="Distance source (km)",ylab="Cumulative number of dams",
			ylim=range(ers$cs_nbdams),xlim=range(ers$distance_source),pch=21,bg=1)
	dev.off()
}

if (secteur=="Basque"){
	ugaList<-levels(as.factor(ccm$uga))
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/cs_score_Dsea_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		plot(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_score[ccm$uga%in%ugaList[i]],
				main=ugaList[i],xlab="Distance sea (km)",ylab="Cumulative number of scores (cs_score)",
				ylim=range(ccm$cs_score[ccm$uga%in%ugaList[i]]),xlim=range(ccm$distance_sea[ccm$uga%in%ugaList[i]]),pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
		points(ccm$distance_sea[ccm$uga%in%ugaList[i]&ccm$ersdata==2],ccm$cs_score[ccm$uga%in%ugaList[i]&ccm$ersdata==2],col="red",pch=21,bg="red")
		#legend("topleft","ers",col="red",bty="n",pch=20,text.col="red")
		dev.off()
	}
}

#Etude cs_nbdams en fonction de la distance à la source par UGA (Rapport EDA)
ugaList<-levels(as.factor(ccm$uga))
if (!secteur%in%c("Western","Anglian","Crepe","Ireland", "Meuse")){
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsource_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		plot(ccm$distance_source[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],
				main=ugaList[i],xlab="Distance source (km)",ylab="Cumulative number of dams",
				ylim=range(ccm$cs_nbdams[ccm$uga%in%ugaList[i]]),xlim=range(ccm$distance_source[ccm$uga%in%ugaList[i]]),pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
		points(ccm$distance_source[ccm$uga%in%ugaList[i]&ccm$ersdata==2],ccm$cs_nbdams[ccm$uga%in%ugaList[i]&ccm$ersdata==2],col="red",pch=21,bg="red")
		#legend("topright","ers",col="red",bty="n",pch=20,text.col="red")
		dev.off()
	}
}

if (secteur=="Basque"){
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/cs_score_Dsource_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		plot(ccm$distance_source[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],
				main=ugaList[i],xlab="Distance source (km)",ylab="Cumulative number of scores (cs_score)",
				ylim=range(ccm$cs_nbdams[ccm$uga%in%ugaList[i]]),xlim=range(ccm$distance_source[ccm$uga%in%ugaList[i]]),pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
		points(ccm$distance_source[ccm$uga%in%ugaList[i]&ccm$ersdata==2],ccm$cs_nbdams[ccm$uga%in%ugaList[i]&ccm$ersdata==2],col="red",pch=21,bg="red")
		#legend("topright","ers",col="red",bty="n",pch=20,text.col="red")
		dev.off()
	}
}

#Etude cs_nbdams en fonction de l'elevation par UGA (Rapport EDA)
ugaList<-levels(as.factor(ccm$uga))
if (!secteur%in%c("Western","Anglian","Crepe","Ireland", "Meuse")){
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_elevation_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		plot(ccm$elev_mean[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],
				main=ugaList[i],xlab="Elevation (m)",ylab="Cumulative number of dams",
				ylim=range(ccm$cs_nbdams[ccm$uga%in%ugaList[i]]),xlim=range(ccm$elev_mean[ccm$uga%in%ugaList[i]]),pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
		points(ccm$elev_mean[ccm$uga%in%ugaList[i]&ccm$ersdata==2],ccm$cs_nbdams[ccm$uga%in%ugaList[i]&ccm$ersdata==2],col="red",pch=21,bg="red")
		#legend("topleft","ers",col="red",bty="n",pch=20,text.col="red")
		dev.off()
	}
}
if (secteur=="Basque"){
	ugaList<-levels(as.factor(ccm$uga))
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/cs_score_elevation_",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		plot(ccm$elev_mean[ccm$uga%in%ugaList[i]],ccm$cs_score[ccm$uga%in%ugaList[i]],
				main=ugaList[i],xlab="Elevation (m)",ylab="Cumulative number of scores (cs_score)",
				ylim=range(ccm$cs_score[ccm$uga%in%ugaList[i]]),xlim=range(ccm$elev_mean[ccm$uga%in%ugaList[i]]),pch=21,bg=1)
#identify(ccm$distance_sea[ccm$uga%in%ugaList[i]],ccm$cs_nbdams[ccm$uga%in%ugaList[i]],ccm$wso1_id[ccm$uga%in%ugaList[i]],n=10,cex=0.65)
		points(ccm$elev_mean[ccm$uga%in%ugaList[i]&ccm$ersdata==2],ccm$cs_score[ccm$uga%in%ugaList[i]&ccm$ersdata==2],col="red",pch=21,bg="red")
		#legend("topleft","ers",col="red",bty="n",pch=20,text.col="red")
		dev.off()
	}
}

#Etude cs_nbdams en fonction de la distance à la mer par UGA suivant la présence/absence (Rapport EDA)
ugaList<-levels(as.factor(ccm$uga))
library(ggplot2)
if (!secteur%in%c("Western","Anglian","Crepe","Ireland", "Meuse")){
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsea_presence_absense",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		dat<-ccm[ccm$uga%in%ugaList[i],]
		dat$electrofished[dat$ersdata==1]=FALSE
		dat$electrofished[dat$ersdata==2]=TRUE
		dat$ersdata=as.factor(dat$ersdata)
		dat$meand[is.na(dat$meand)]<-0.01
		g<-ggplot(dat,aes(x=distance_sea,y=cs_nbdams))
		g<-g+ opts(title=ugaList[i])+xlab("Cum_len_sea (km)")+ylab("Cumulative number of dams")+
				geom_point(aes(col=electrofished,size=meand))+scale_colour_manual(values=c("FALSE"="red","TRUE"="black"))
		print(g)
		dev.off()
		rm(dat)
	}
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
		g<-g+ opts(title=ugaList[i])+xlab("Distance sea (km)")+ylab("Cumulative number of scores (cs_score)")+
				geom_point(aes(col=electrofished,size=meand))+scale_colour_manual(values=c("FALSE"="red","TRUE"="black"))
		print(g)
		dev.off()
		rm(dat)
	}
}

#Etude cs_nbdams en fonction de la distance à la source par UGA suivant la présence/absence (Rapport EDA)
if (!secteur%in%c("Western","Anglian","Crepe","Ireland", "Meuse")){
	for(i in 1:length(ugaList)){
		jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/csnbdams_Dsource_presence_absense",ugaList[i],".jpeg",sep=""), width = 480, height = 480,quality=100)
		dat<-ccm[ccm$uga%in%ugaList[i],]
		dat$electrofished[dat$ersdata==1]=FALSE
		dat$electrofished[dat$ersdata==2]=TRUE
		dat$ersdata=as.factor(dat$ersdata)
		dat$meand[is.na(dat$meand)]<-0.01
		g<-ggplot(dat,aes(x=distance_source,y=cs_nbdams))
		g<-g+ opts(title=ugaList[i])+xlab("Distance source (km)")+ylab("Cumulative number of dams")+
				geom_point(aes(col=electrofished,size=meand))+scale_colour_manual(values=c("FALSE"="red","TRUE"="black"))
		print(g)
		dev.off()
		rm(dat)
	}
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
		g<-g+ opts(title=ugaList[i])+xlab("Distance source (km)")+ylab("Cumulative number of scores (cs_score)")+
				geom_point(aes(col=electrofished,size=meand))+scale_colour_manual(values=c("FALSE"="red","TRUE"="black"))
		print(g)
		dev.off()
		rm(dat)
	}
}


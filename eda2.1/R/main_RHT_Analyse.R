# Fichier de chargement et d'extraction des données par secteurs du RHT
#
# EDA2.1
# ONEMA, IAV, IRSTEA
# Author: Celine Jouanin
###############################################################################

source("EDACCM/init.r")

soussecteur<-c("Adour","Artois-Picardie","Bretagne","Corse","Garonne","Loire","Meuse","Rhin","Rhone-Mediterranee","Seine-Normandie")
secteur<-select.list(c("France",soussecteur),multiple=FALSE)

rht=new("RHTAnalyse",
		secteur=secteur,
		nomdata="rht"
		)
		
rht<-loadrdata(rht)
rht<-rht@datarht

#Facade
rht$facade<-as.factor(rht$facade)
levels(rht$facade)<-c("Bretagne","Est","Golfe de Gascogne","Manche","Mediterranee","Mediterranee","Pyrenees")
save(rht,file=paste(datawd,"/dataEDArht/rht_",secteur,".RData",sep=""))

ers_full=new("RHTAnalyseERS",
		secteur=secteur,
		nomdata="ers_full"
)
ers_full<-loadrdata(ers_full)
ers_full<-ers_full@dataers
ers_full$facade<-rht[match(ers_full$id_drain,rht$id_drain),"facade"]
save(ers_full,file=paste(datawd,"/dataEDArht/ers_full_",secteur,".RData",sep=""))

if(secteur%in%"France"){
	period_year<-c(1984:max(ers_full$annee))
	period_month<-c(4:11)
	fishingmethod<-"843"
	nbpas<-2
	seuil_wetted_area<-3000
	station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012')
	moyen_prospection<-"A pied"
	objectif_peche<-c(865,864)
	
	ers<-analyse_extraction(ers_full)
	ers<-ers[ers$uga!="foreign",]
	ers$op_id<-1:dim(ers)[1]
}

if (secteur%in%soussecteur){
#Dataset for France EMU (Brittany or Rhone)
	if (secteur%in%"Adour"){
		period_year<-c(1994:max(ers_full$annee))
		period_month<-c(4:11)
		fishingmethod<-"843"
		nbpas<-2
		seuil_wetted_area<-3000
		station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012')
		moyen_prospection<-"A pied"
		objectif_peche<-c(865,864)
		ers<-analyse_extraction(ers_full)
		ers$gid2<-ers$gid
		ers$op_id<-ers$gid2
	}
	if (secteur%in%"Artois-Picardie"){
		period_year<-c(2002:max(ers_full$annee))
		period_month<-c(4:10)
		fishingmethod<-"843"
		nbpas<-2
		seuil_wetted_area<-3000
		station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012')
		moyen_prospection<-"A pied"
		objectif_peche<-c(865,864)
		ers<-analyse_extraction(ers_full)
		ers$gid2<-ers$gid
		ers$op_id<-ers$gid2
	}
	if (secteur%in%"Bretagne"){
		period_year<-c(1984:max(ers_full$annee))
		period_month<-c(6:11)
		fishingmethod<-"843"
		nbpas<-2
		seuil_wetted_area<-3000
		station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012')
		moyen_prospection<-"A pied"
		objectif_peche<-c(865,864)
		ers<-analyse_extraction(ers_full)
		ers$gid2<-ers$gid
		ers$op_id<-ers$gid2
	}
	if (secteur%in%"Corse"){
		period_year<-c(2005:max(ers_full$annee))
		period_month<-c(8:10)
		fishingmethod<-"843"
		nbpas<-2
		seuil_wetted_area<-3000
		station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012')
		moyen_prospection<-"A pied"
		objectif_peche<-c(865,864)
		ers<-analyse_extraction(ers_full)
		ers$gid2<-ers$gid
		ers$op_id<-ers$gid2
	}
	if (secteur%in%"Garonne"){
		period_year<-c(1984:max(ers_full$annee))
		period_month<-c(4:11)
		fishingmethod<-"843"
		nbpas<-2
		seuil_wetted_area<-3000
		station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012')
		moyen_prospection<-"A pied"
		objectif_peche<-c(865,864)
		ers<-analyse_extraction(ers_full)
		ers$gid2<-ers$gid
		ers$op_id<-ers$gid2
	}
	if (secteur%in%"Loire"){
		period_year<-c(1988:max(ers_full$annee))
		period_month<-c(5:10)
		fishingmethod<-"843"
		nbpas<-2
		seuil_wetted_area<-3000
		station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012')
		moyen_prospection<-"A pied"
		objectif_peche<-c(865,864)
		ers<-analyse_extraction(ers_full)
		ers$gid2<-ers$gid
		ers$op_id<-ers$gid2
	}
	if (secteur%in%"Meuse"){
		period_year<-c(1993:max(ers_full$annee))
		period_month<-c(5:10)
		fishingmethod<-"843"
		nbpas<-2
		seuil_wetted_area<-3000
		station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012')
		moyen_prospection<-"A pied"
		objectif_peche<-c(865,864)
		ers<-analyse_extraction(ers_full)
		ers$gid2<-ers$gid
		ers$op_id<-ers$gid2
	}
	if (secteur%in%"Rhin"){
		period_year<-c(1985:max(ers_full$annee))
		period_month<-c(4:11)
		fishingmethod<-"843"
		nbpas<-2
		seuil_wetted_area<-3000
		station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012')
		moyen_prospection<-"A pied"
		objectif_peche<-c(865,864)
		ers<-analyse_extraction(ers_full)
		ers$gid2<-ers$gid
		ers$op_id<-ers$gid2
	}
	if (secteur%in%"Rhone-Mediterranee"){
		period_year<-c(1984:max(ers_full$annee))
		period_month<-c(4:11)
		fishingmethod<-"843"
		nbpas<-2
		seuil_wetted_area<-3000
		station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012')
		moyen_prospection<-"A pied"
		objectif_peche<-c(865,864)
		ers<-analyse_extraction(ers_full)
		ers$gid2<-ers$gid
		ers$op_id<-ers$gid2
	}
	if (secteur%in%"Seine-Normandie"){
		period_year<-c(1984:max(ers_full$annee))
		period_month<-c(5:11)
		fishingmethod<-"843"
		nbpas<-2
		seuil_wetted_area<-3000
		station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012')
		moyen_prospection<-"A pied"
		objectif_peche<-c(865,864)
		ers<-analyse_extraction(ers_full)
		ers$gid2<-ers$gid
		ers$op_id<-ers$gid2
	}
}
ers$facade<-rht[match(ers$id_drain,rht$id_drain),"facade"]
save(ers,file=paste(datawd,"/dataEDArht/ers_",secteur,".RData",sep=""))


soussecteur<-c("Adour","Artois-Picardie","Bretagne","Corse","Garonne","Loire","Meuse","Rhin","Rhone-Mediterranee","Seine-Normandie")
secteur<-select.list(c("France",soussecteur),multiple=FALSE)
load(file=paste(datawd,"/dataEDArht/rht_",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDArht/ers_full_",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDArht/ers_",secteur,".RData",sep=""))

dim(ers)  #9556
dim(ers[ers$d!=0,]) #3390
length(table(ers$st_id))  #3946
dim(rht) #114564
dim(table(ers$id_drain)) #3229
sum(rht$length)/1000  #283594.3
sum(ers[!duplicated(ers$id_drain),"length"])/1000  #12883.64
sum(as.numeric(rht$sfbvu),na.rm=T)  #546073.2
sum(ers[!duplicated(ers$id_drain),"sfbvu"])  #23733.2
table(rht$uga[!duplicated(rht$id_drain)])
table(ers$uga[!duplicated(ers$id_drain)])
tapply(rht$length,rht$uga,sum,na.rm=T)/1000
tapply(ers$length,ers$uga,sum,na.rm=T)/1000

#Id bassin versant (6)
head(rht)
summary(as.factor(nchar(rht$id_drain[rht$noeudmer==1])))   #1083 valeurs









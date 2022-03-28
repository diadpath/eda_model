# Fichier de chargement et d'extraction des données par secteurs du RHT
# avec les méthodes de sélection : complète, partielle sur berge et stratifiée par points(grand milieu), ambiance
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Celine Jouanin
###############################################################################


# Fichier de chargement et d'extraction des données par secteurs du RHT
# 
# Author: Celine.Jouanin
###############################################################################

source("EDACCM/init.r")

soussecteur<-c("Adour","Artois-Picardie","Bretagne","Corse","Garonne","Loire","Meuse","Rhin","Rhone-Mediterranee","Seine-Normandie")
secteur<-select.list(c("France",soussecteur),multiple=FALSE)

rht=new("RHTAnalyse",
		secteur=secteur,
		nomdata="rht2009"
)

rht<-loadrdata(rht)
rht<-rht@datarht
nrow(rht)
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
save(ers_full,file=paste(datawd,"/dataEDArht/ers_full_",secteur,rapport,".RData",sep=""))

#complète 843, partielle sur berge 845 et stratifiée par points(grand milieu) 1611, ambiance 847
# table(ers_full$moyenprospection)
#table(ers_full$ef_fishingmethod)
table(ers_full$op_cd_objectifpeche)
table(ers_full$cs_nbdams)
table(ers_full$month)
table(ers_full$ef_nbpas)
table(cut(ers_full$ef_wetted_area,breaks=c(0,3000,150000)))
sum((!ers_full$test_lotG=="FALSE"|is.na(ers_full$test_lotG)))
if(secteur%in%"France"){
	
	ers<-analyse_extraction(ers_full,
	period_year<-c(1984:max(ers_full$annee)),
	period_month<-c(4:11),
	fishingmethod<-c("843","845","847","1611"),
	nbpas<-c(2),
	seuil_wetted_area<-3000,
	station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012'),
	moyen_prospection<-"A pied",
	objectif_peche<-c(865,864)) # N= 14588 # il ne faut pas ces objectifs pêche
	ers<-ers[ers$uga!="foreign",]
	ers$op_id<-1:dim(ers)[1]
}
ers<-ers[!(ers$ef_nbpas==1&ers$ef_fishingmethod%in%"843"),]# 11587
ers<-ers[!(ers$ef_nbpas==2&ers$ef_fishingmethod%in%c("845","847","1611")),]# 11415
ers<-ers[!is.na(ers$NCS),] # 10771
ers$facade<-rht[match(ers$id_drain,rht$id_drain),"facade"]
save(ers,file=paste(datawd,"/dataEDArht/ers_",secteur,".RData",sep=""))

#ers<-ers_full[ers_full$ef_fishingmethod%in%c("843","845","847","1611"),]
#ers<-ers[ers$annee%in%c(1984:2009),]
#ers<-ers[ers$month%in%c(4:11),]
#ers<-ers[ers$ef_nbpas%in%c(1,2),]
#ers<-ers[ers$ef_wetted_area<3000,]
#ers<-ers[ers$moyenprospection%in%"A pied",]


soussecteur<-c("Adour","Artois-Picardie","Bretagne","Corse","Garonne","Loire","Meuse","Rhin","Rhone-Mediterranee","Seine-Normandie")
secteur<-select.list(c("France",soussecteur),multiple=FALSE)
load(file=paste(datawd,"/dataEDArht/rht_",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDArht/ers_full_",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDArht/ers_",secteur,".RData",sep=""))

dim(ers)  #9568
dim(ers[ers$d!=0,])  #3197
length(table(ers$st_id))  #4065
dim(rht)  #114600
dim(table(ers$id_drain))  #3273
sum(rht$length)/1000 #283637.5
sum(ers[!duplicated(ers$id_drain),"length"])/1000  #12484.55
sum(as.numeric(rht$sfbvu),na.rm=T) #546242.5
sum(ers[!duplicated(ers$id_drain),"sfbvu"]) #23345.1


#Id bassin versant (6)
head(rht)
summary(as.factor(nchar(rht$id_drain[rht$noeudmer==1])))   #1083 valeurs










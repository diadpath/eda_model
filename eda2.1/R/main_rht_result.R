#
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand, Céline Jouanin
###############################################################################

#load(file=str_c(datawd,"/dataEDArht/predictions/",secteur,"form_md.Rdata"))
#load(file=str_c(datawd,"/dataEDArht/predictions/",secteur,"form_mpa.Rdata"))
#load(file=paste(datawd,"/dataEDArht/rht",secteur,".RData",sep=""))
#load(file=paste(datawd,"/dataEDArht/ers",secteur,".RData",sep=""))
source("EDACCM/init.r")
#library(sp)
#library(gam)
library(RColorBrewer)
# C:\"Program Files"\PostgreSQL\9.0\bin\pgsql2shp -f "F:\IAV\eda\oria\district" -h 192.168.1.104 -p 5432 -u postgres -P petromyzon*** -g the_geom  eda2 "select * from european_wise2008.rbd_f1v3 where mscd_rbd in ('ES016','ES015')"
# C:\"Program Files"\PostgreSQL\9.0\bin\pgsql2shp -f "E:\workspace\EDAdata\dataEDArht\shape\stationbasque" -h 192.168.1.104 -p 5432 -u postgres -P petromyzon*** -g the_geom -r -k  eda2 oria.oria_ccm_500

###############################################################################
# chargement des données dans la base
###############################################################################
# ci dessous on utilise la classe resultmodel pour soit charger les données qui sont dans postgres
# on utilise alors la méthode loaddb,
# On peut aussi charger le modèle à partir des Rdata du modèle choisi et refaire la prédiction
# les deux méthodes donnent le même résultat
# on va utiliser plusieurs fois la méthode loaddb pour charger plusieurs colonnes
secteur="France"
#loading the full RHT...
load(file=paste(datawd,"/dataEDArht/rht_",secteur,".RData",sep=""))  #114564
rht<-rht[!rht$uga%in%c("foreign"),]       #114473
#rht<-rht[!rht$uga%in%c("Meuse"),]
rht<-rht[!is.na(rht$tjuil_moy),]          #114473
rht<-rht[!is.na(rht$up_catchment_area),]  #114471
rht<-rht[!is.na(rht$p_up_no_impact),]     #114469
rht<-rht[!is.na(rht$cs_nbdams),]          #114469
rht<-rht[!is.na(rht$distance_sea),]       #114452
rht<-rht[!is.na(rht$distance_source),]    #114452
rht<-rht[!is.na(rht$p_agricultural),]     #114376
rht<-rht[!is.na(rht$p_urban),]            #114376  
rht<-rht[!is.na(rht$p_up_urban),]         #114376
rht<-rht[!is.na(rht$elev_mean),]          #114376
#97 tronçons supprimés
rht$ef_wetted_area<-600
resultmodel<-new("BaseEdaRHTmodel",
		baseODBC="baseODBCrht",
		schema="rht",
		table="resultmodel",
		prkey="res_id",
		zonegeo="France",
		namemd=str_c(secteur,"_md"),
		namempa=str_c(secteur,"_mpa"),
		annee=2008, # annee de prediciton (si passe par loadrdata)
		month=9, # mois de prediciton (si passe par loadrdata)
		mapfond=str_c("district",secteur,sep="_"),
		mapstation=str_c("station",secteur,sep="_"),
		prkeystation="st_id")
#modele 18 :abondance, modele 17 mdxmpa
#A utiliser modele 25 mdxmpa et 26 abondance
resultmodel<-loaddb(resultmodel,26)
colnames(resultmodel@data)[3]<-"pred"
#les données de resultmodel correspondent donc au rht avec une colonne "pred"
resultmodel@data<-merge(rht,resultmodel@data[,c("res_id_drain","pred")],by.x="id_drain",by.y="res_id_drain",all.x=TRUE,all.y=FALSE)
# at this stage should have rht in data 
resultmodel@data$pred<-resultmodel@data$pred*0.05 #pour avoir l'abondance en anguilles argentées
# Chargement des colonnes supplémentaires nécessaires pour l'analyse
datafinal<-resultmodel@data
resultmodel<-loaddb(resultmodel,24)
colnames(resultmodel@data)[3]<-"delta"
datafinal<-merge(datafinal,resultmodel@data[,c("res_id_drain","delta")],by.x="id_drain",by.y="res_id_drain",all.x=TRUE,all.y=FALSE)
# un petit truc pour aller chercher l'id_drain_mer
table_id_drain_mer<-new("BaseEda",
				baseODBC="baseODBCrht",
				schema="rht",
				table="rhtvs2",
				prkey="id_drain")
table_id_drain_mer<-loaddb(table_id_drain_mer)
table_id_drain_mer@data<-table_id_drain_mer@data[,c("id_drain","id_drainmer")]
datafinal<-merge(datafinal,table_id_drain_mer@data,by.x="id_drain",by.y="id_drain",all.x=TRUE,all.y=FALSE)
# On va chercher les dernières valeurs
resultmodel<-loaddb(resultmodel,4)
colnames(resultmodel@data)[3]<-"largeur"
datafinal<-merge(datafinal,resultmodel@data[,c("res_id_drain","largeur")],by.x="id_drain",by.y="res_id_drain",all.x=TRUE,all.y=FALSE)
resultmodel<-loaddb(resultmodel,5)
colnames(resultmodel@data)[3]<-"surface"
datafinal<-merge(datafinal,resultmodel@data[,c("res_id_drain","surface")],by.x="id_drain",by.y="res_id_drain",all.x=TRUE,all.y=FALSE)
resultmodel<-loaddb(resultmodel,25)
colnames(resultmodel@data)[3]<-"density"
datafinal<-merge(datafinal,resultmodel@data[,c("res_id_drain","density")],by.x="id_drain",by.y="res_id_drain",all.x=TRUE,all.y=FALSE)
resultmodel@data<-datafinal
resultmodel@pred<-resultmodel@data$pred 
rm(rht);rm(datafinal)
#save(resultmodel,file=str_c(datawd,"/dataEDArht/baseEdaRHTmodel2.Rdata"))

###############################################################################
# On peut également charger les données via les Rdata et la méthode predict
###############################################################################

# Vérification que les données de la base sont les mêmes que dans les Rdata,
# ie que l'on passer par deux methodes (la base ou les rdata) pour obtenir les résultats
library(gam)
resultmodel<-loadrdata(resultmodel)
resultmodel1<-resultmodel
#resultmodel1<-loadshp(resultmodel1) # not yet developped
#object<-resultmodel1
resultmodel1<-predict(resultmodel1,choixdata="rht") 
plot(resultmodel1@pred,resultmodel@pred) # OK une belle droite
# charger les données depuis la base est la même chose que refaire les prédictions
# resultmodel1<-predict(resultmodel1,choixdata="ers") cette méthode fonctionne aussi 
resultmodel1<-resid(resultmodel1) 

# premier essai sur une table barrage
#bar<-read.csv(str_c(datawd,"/dataEDArht/pate.csv"),sep=";",header=TRUE,stringsAsFactors=FALSE,encoding="Latin-1")
#colnames(bar)


###############################################################################
# Traitement des données pour analyser les sorties par bassins
###############################################################################
load(file=str_c(datawd,"/dataEDArht/baseEdaRHTmodel2.Rdata")) # resultmodel
result_for_a_drain(resultmodel,119020) #BAIGTS)

####################################
# Chargement des données de barrage
####################################
# on charge dans le slot data, les données de résultmodel contenant notamment la colonne
# avec les prediciton @pred
if (!(exists("baseODBC"))) source("EDACCM/init.r")
baseEdaRHTpate<-new("BaseEdaRHTpate",
		baseODBC="baseODBCrht",
		schema="rht",
		table="pate_mortalite",
		prkey="id_drain",
		zonegeo="France",
		joinschema="rht",
		jointable="rhtvs2_roev2_nbdams",
		traveled_segments=vector())
baseEdaRHTpate<-loaddb(baseEdaRHTpate)
#str(baseEdaRHTpate)
baseEdaRHTpate@data<-resultmodel@data
rm(resultmodel)

#Récupération du nom du bv connaissant id_drain aval
baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(118671)]<-"Adour"
baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(21942)]<-"Arc-Touloubre"
baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(209549)]<-"Blavet"
baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(300002)]<-"Bresle"
baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(100517)]<-"Charente-Boutonne-Tardoire-Bonnieure"
baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(105792)]<-"Dronne"
baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(22611)]<-"Herault"
baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(213048)]<-"Mayenne"
baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(212340)]<-"Vilaine-Oust"
baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(303630)]<-"Vire"
#baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(118663)]<-"GavePau"
#baseEdaRHTpate@data$bv[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(118978)]<-"Nive"

#id_drain<-baseEdaRHTpate@datapate$id_drain[1] pour tests
t1<-Sys.time()
baseEdaRHTpate<-upstream_segments(baseEdaRHTpate) # matrix upstream segments
print(Sys.time()-t1)  #3.2 mins
unique(baseEdaRHTpate@datapate$bv)
#Pour les tests pour comparaison publi et calcul pour Peggy
#baseEdaRHTpate@datapate$bv[baseEdaRHTpate@datapate$id_drain%in%upstream_iddrain(118663)]<-"GavePau"
#baseEdaRHTpate@datapate$bv[baseEdaRHTpate@datapate$id_drain%in%upstream_iddrain(118978)]<-"Nive"

#Regroupement BV Gave de Pau-Oloron et AdourSaufPau ---> Adour (à lancer)
baseEdaRHTpate@datapate$bv[baseEdaRHTpate@datapate$bv=='Gave de Pau-Oloron']<-"Adour"
baseEdaRHTpate@datapate$bv[baseEdaRHTpate@datapate$bv=='AdourSaufPau']<-"Adour"

#Export des shape
baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"Adour")
#baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"AdourSaufPau")
#baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"Gave de Pau-Oloron")
baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"Arc-Touloubre")
baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"Blavet")
baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"Bresle")
baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"Charente-Boutonne-Tardoire-Bonnieure")
baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"Dronne")
baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"Herault")
baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"Mayenne")
baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"Vilaine-Oust")
baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"Vire")
baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"GavePau")
baseEdaRHTpate<-exportshape(baseEdaRHTpate,bv<-"Nive")

save(baseEdaRHTpate,file=str_c(datawd,"/dataEDArht/baseEdaRHTpate2.Rdata"))

#TODO A Faire tourner et sauvegarde baseEdaRHTpate
####################################
#Suppression des upstream segments non colonisables pour les BV ateliers
####################################
patenoncolonisable<-new("BaseEdaRHTpate",
		baseODBC="baseODBCrht",
		schema="rht",
		table="pate1",
		prkey="id_drain",
		zonegeo="France",
		joinschema="rht",
		jointable="rhtvs2_roev2_nbdams",
		traveled_segments=vector())
patenoncolonisable<-loaddb(patenoncolonisable)
#récupération des id_drain non colonisable
patenoncolonisable<-patenoncolonisable@datapate[patenoncolonisable@datapate$colonisable==0,]  
baseEdaRHTpate@data$colonisable<-"TRUE"
for (i in 1:length(patenoncolonisable$id_drain)){
	baseEdaRHTpate@data$colonisable[baseEdaRHTpate@data$id_drain%in%upstream_iddrain(patenoncolonisable$id_drain[i])]<-"FALSE"
}
save(baseEdaRHTpate,file=str_c(datawd,"/dataEDArht/baseEdaRHTpatecolonisable.Rdata"))
baseEdaRHTpate@data<-baseEdaRHTpate@data[baseEdaRHTpate@data$colonisable=="TRUE",]
nrow(baseEdaRHTpate@data)# 113461
baseEdaRHTpate@datapate<-baseEdaRHTpate@datapate[baseEdaRHTpate@datapate$id_drain%in%c(baseEdaRHTpate@data$id_drain,'130000'),]
nrow(baseEdaRHTpate@datapate) #187
save(baseEdaRHTpate,file=str_c(datawd,"/dataEDArht/baseEdaRHTpatecolonisable2.Rdata"))
load(file=str_c(datawd,"/dataEDArht/baseEdaRHTpatecolonisable2.Rdata"))
####################################
# Chargement des données de barrage a partir du RData
####################################

#load(file=str_c(datawd,"/dataEDArht/baseEdaRHTpate.Rdata"))
#River rate flow data (débit classé)
if (!(exists("baseODBC"))) source("EDACCM/init.r")
baseEdaRHTpatedebit<-new("BaseEdaRHTpatedebit",
		baseODBC="baseODBCrht",
		schema="rht",
		table="pate_debit_classe",
		prkey="id_drain",
		zonegeo="France")
baseEdaRHTpatedebit<-loaddb(baseEdaRHTpatedebit)
Qrate<-baseEdaRHTpatedebit@datapatedebit
#  object@datapate$id_roe[object@datapate$bv==bv]
#......................................................................#
#Calcul des mortalités aux ouvrages baseEdaRHTpate@datapate$mortalite
source("EDARHT/function_PATE.R")

#Adour ROE44848 ROE34245 ROE33595 ROE4907    
#Arc Touloubre ROE42087 ROE45407 
#Blavet ROE33001 ROE11400 ROE32742
#Bresle ROE34300  ok
#Charente ROE27081  ROE50712
#Dronne ROE22525  ok
#Herault ROE5224  ok
#Mayenne ROE20186 ok
#Vilaine  ROE12249 ROE11480 ROE11590 ROE11388 ROE33570  ROE21932
#Vire ROE7058 ok

#Adour
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE44851")
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE44848")
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE34245")
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE33595")
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE4907")
#windows();map(baseEdaRHTpate,bv="Gave de Pau-Oloron",id_roe="ROE44851")
#Arc Touloubre
windows();map(baseEdaRHTpate,bv="Arc-Touloubre",id_roe="ROE42087")
windows();map(baseEdaRHTpate,bv="Arc-Touloubre",id_roe="ROE45407")
#Blavet
windows();map(baseEdaRHTpate,bv="Blavet",id_roe="ROE33001")
windows();map(baseEdaRHTpate,bv="Blavet",id_roe="ROE32742")
windows();map(baseEdaRHTpate,bv="Blavet",id_roe="ROE11400")
#Bresle
windows();map(baseEdaRHTpate,bv="Bresle",id_roe="ROE34300")
windows();map(baseEdaRHTpate,bv="Bresle",id_roe="ROE39277")
#Charente-Boutonne-Tardoire-Bonnieure
windows();map(baseEdaRHTpate,bv="Charente-Boutonne-Tardoire-Bonnieure",id_roe="ROE27081")
windows();map(baseEdaRHTpate,bv="Charente-Boutonne-Tardoire-Bonnieure",id_roe="ROE50712")
#Dronne
windows();map(baseEdaRHTpate,bv="Dronne",id_roe="ROE22525")
#Herault
windows();map(baseEdaRHTpate,bv="Herault",id_roe="ROE5224")
#Mayenne
windows();map(baseEdaRHTpate,bv="Mayenne",id_roe="ROE20186")
#Vilaine-Oust
windows();map(baseEdaRHTpate,bv="Vilaine-Oust",id_roe="ROE12249")
windows();map(baseEdaRHTpate,bv="Vilaine-Oust",id_roe="ROE11480")
windows();map(baseEdaRHTpate,bv="Vilaine-Oust",id_roe="ROE11590")
windows();map(baseEdaRHTpate,bv="Vilaine-Oust",id_roe="ROE11388")
windows();map(baseEdaRHTpate,bv="Vilaine-Oust",id_roe="ROE33570")
windows();map(baseEdaRHTpate,bv="Vilaine-Oust",id_roe="ROE21932")
#Vire
windows();map(baseEdaRHTpate,bv="Vire",id_roe="ROE7058")



####################################
# Calcul des mortalités
####################################
baseEdaRHTpate@data<-baseEdaRHTpate@data[baseEdaRHTpate@data$colonisable=="TRUE",]
nrow(baseEdaRHTpate@data)# 113461
baseEdaRHTpate@datapate<-baseEdaRHTpate@datapate[baseEdaRHTpate@datapate$id_drain%in%c(baseEdaRHTpate@data$id_drain,'130000'),]

MortaliteOuvrageRef<-calculMortaliteOuvrage(Qmodule=baseEdaRHTpate@datapate$module[baseEdaRHTpate@datapate$id_drain%in%c(baseEdaRHTpate@data$id_drain,'130000')],
		Qequipement=baseEdaRHTpate@datapate$q_equipement[baseEdaRHTpate@datapate$id_drain%in%c(baseEdaRHTpate@data$id_drain,'130000')],
		alphai=c(1.5,2.6,3.5,4.2,5.7),
		delta=cbind(c(-2.4,8.7877),c(-2.400580,5.767987),c(-4.558, 7)),
		tau=c(min(baseEdaRHTpate@datapate$mortalite70cm[baseEdaRHTpate@datapate$id_drain%in%c(baseEdaRHTpate@data$id_drain,'130000')])/100,
				median(baseEdaRHTpate@datapate$mortalite70cm[baseEdaRHTpate@datapate$id_drain%in%c(baseEdaRHTpate@data$id_drain,'130000')])/100,
				max(baseEdaRHTpate@datapate$mortalite70cm[baseEdaRHTpate@datapate$id_drain%in%c(baseEdaRHTpate@data$id_drain,'130000')])/100))
baseEdaRHTpate@datapate$mortalite[baseEdaRHTpate@datapate$id_drain%in%c(baseEdaRHTpate@data$id_drain,'130000')]<-MortaliteOuvrageRef[,2]  #situation moyenne
print(Sys.time()-t1)  #
baseEdaRHTpate@datapate$mortalitedefavorable<-MortaliteOuvrageRef[,1]  #situation défavorable
baseEdaRHTpate@datapate$mortalitefavorable<-MortaliteOuvrageRef[,3]  #situation favorable


#Situation de référence
t1<-Sys.time()
MortaliteOuvrageRef<-calculMortaliteOuvrage(Qmodule=baseEdaRHTpate@datapate$module,
		Qequipement=baseEdaRHTpate@datapate$q_equipement,
		alphai=c(1.5,2.6,3.5,4.2,5.7),
		delta=cbind(c(-2.4,8.7877),c(-2.400580,5.767987),c(-4.558, 7)),
		tau=c(min(baseEdaRHTpate@datapate$mortalite70cm)/100,
				median(baseEdaRHTpate@datapate$mortalite70cm)/100,
				max(baseEdaRHTpate@datapate$mortalite70cm)/100))
baseEdaRHTpate@datapate$mortalite<-MortaliteOuvrageRef[,2]  #situation moyenne
print(Sys.time()-t1)  #
baseEdaRHTpate@datapate$mortalitedefavorable<-MortaliteOuvrageRef[,1]  #situation défavorable
baseEdaRHTpate@datapate$mortalitefavorable<-MortaliteOuvrageRef[,3]  #situation favorable


#TODO Cédric il faut donc sortir trois valeurs par BV non ? (defavorable, moyenne, favorable)

pate<-baseEdaRHTpate@datapate

#Situation par Bassin versant
#TODO plus compliqué pour les alphai, voir comment l'on fait car seulement quelques valeurs pour quelques id_drain
#est-ce généralisable à l'ensemble du BV (peut-on utiliser la même valeur sur un même BV ?)
MortaliteOuvrage<-calculMortaliteOuvrage(Qmodule=baseEdaRHTpate@datapate$module,
		Qequipement=baseEdaRHTpate@datapate$q_equipement,
		alphai=cbind(Qrate$q75_rht[match(pate$bv,Qrate$bv)],Qrate$q90_rht[match(pate$bv,Qrate$bv)],Qrate$q95_rht[match(pate$bv,Qrate$bv)],Qrate$q975_rht[match(pate$bv,Qrate$bv)],Qrate$q99_rht[match(pate$bv,Qrate$bv)]),
		delta=cbind(c(-2.4,8.7877),c(-2.400580,5.767987),c(-4.558, 7)),
		tau=cbind(min(baseEdaRHTpate@datapate$mortalite70cm)/100,baseEdaRHTpate@datapate$mortalite70cm/100,max(baseEdaRHTpate@datapate$mortalite70cm)/100))
baseEdaRHTpate@datapate$mortalite<-MortaliteOuvrage[,1]
baseEdaRHTpate@datapate$mortalitefavorable<-MortaliteOuvrage[,1]
baseEdaRHTpate@datapate$mortalitedefavorable<-MortaliteOuvrage[,3]

hist(apply(baseEdaRHTpate@rhtmortalities,1,function(X)prod(1-X)),main=iconv("Freq mort cum pour les segments en amont des bv ateliers","UTF8"))


# baseEdaRHTpate@datapate$mortalite<-abs(rnorm(nrow(baseEdaRHTpate@datapate))/6) # pour test
 #hist(baseEdaRHTpate@datapate$mortalite)
#baseEdaRHTpate@datapate$mortalite
t1<-Sys.time()
baseEdaRHTpate<-segment_mortality(baseEdaRHTpate)
print(Sys.time()-t1)  #1.62474 mins

#Problème mortalité id_drain 130000, id_roe ROE4901
mort130000<-1-baseEdaRHTpate@datapate$mortalite70cm[baseEdaRHTpate@datapate$id_roe=="ROE4901"]/100
upid130000<-upstream_iddrain(130000)[-1]
baseEdaRHTpate@data$survie_finale_par_segment[baseEdaRHTpate@data$id_drain%in%upid130000]<-baseEdaRHTpate@data$survie_finale_par_segment[baseEdaRHTpate@data$id_drain%in%upid130000]*mort130000
baseEdaRHTpate@data$mortalite_totale[baseEdaRHTpate@data$id_drain%in%upid130000]<-(1-baseEdaRHTpate@data$survie_finale_par_segment[baseEdaRHTpate@data$id_drain%in%upid130000])*baseEdaRHTpate@data$pred[baseEdaRHTpate@data$id_drain%in%upid130000]

#save(baseEdaRHTpate,file=str_c(datawd,"/dataEDArht/baseEdaRHTpatefinal.Rdata"))
#load(file=str_c(datawd,"/dataEDArht/baseEdaRHTpatefinal.Rdata"))
# à ce stade les données dans baseEdaRHTpate@rhtmortalities sont dans l'ordre des traveled segments
#x11();
#map(baseEdaRHTpate,bv="Gave de Pau-Oloron",id_roe=NULL) # l'argument null pour id_roe permet de tracer la carte sur le bassin
#locator()
#text(locator(1),srt = 45,cex=2,col="grey50",label="ESSAI")

#zonecolo=TRUE, ajout de la zone non colonisable en gris
dev.new();map(baseEdaRHTpate,bv="Adour",id_roe=NULL,typesortie=1)
dev.new();map(baseEdaRHTpate,bv="Adour",id_roe=NULL,typesortie=2)
dev.new();map(baseEdaRHTpate,bv="Adour",id_roe=NULL,typesortie=1,zonecolo="TRUE")
dev.new();map(baseEdaRHTpate,bv="Adour",id_roe=NULL,typesortie=2,zonecolo="TRUE")
dev.new();map(baseEdaRHTpate,bv="Arc-Touloubre",id_roe=NULL,typesortie=1)
dev.new();map(baseEdaRHTpate,bv="Arc-Touloubre",id_roe=NULL,typesortie=2)
dev.new();map(baseEdaRHTpate,bv="Blavet",id_roe=NULL,typesortie=1)
dev.new();map(baseEdaRHTpate,bv="Blavet",id_roe=NULL,typesortie=2)
dev.new();map(baseEdaRHTpate,bv="Bresle",id_roe=NULL,typesortie=1)
dev.new();map(baseEdaRHTpate,bv="Bresle",id_roe=NULL,typesortie=2)
dev.new();map(baseEdaRHTpate,bv="Charente-Boutonne-Tardoire-Bonnieure",id_roe=NULL,typesortie=1)
dev.new();map(baseEdaRHTpate,bv="Charente-Boutonne-Tardoire-Bonnieure",id_roe=NULL,typesortie=2)
dev.new();map(baseEdaRHTpate,bv="Dronne",id_roe=NULL,typesortie=1)
dev.new();map(baseEdaRHTpate,bv="Dronne",id_roe=NULL,typesortie=2)
dev.new();map(baseEdaRHTpate,bv="Dronne",id_roe=NULL,typesortie=1,zonecolo="TRUE")
dev.new();map(baseEdaRHTpate,bv="Dronne",id_roe=NULL,typesortie=2,zonecolo="TRUE")
dev.new();map(baseEdaRHTpate,bv="Herault",id_roe=NULL,typesortie=1)
dev.new();map(baseEdaRHTpate,bv="Herault",id_roe=NULL,typesortie=2)
dev.new();map(baseEdaRHTpate,bv="Mayenne",id_roe=NULL,typesortie=1)
dev.new();map(baseEdaRHTpate,bv="Mayenne",id_roe=NULL,typesortie=2)
dev.new();map(baseEdaRHTpate,bv="Mayenne",id_roe=NULL,typesortie=1,zonecolo="TRUE")
dev.new();map(baseEdaRHTpate,bv="Mayenne",id_roe=NULL,typesortie=2,zonecolo="TRUE")
dev.new();map(baseEdaRHTpate,bv="Vilaine-Oust",id_roe=NULL,typesortie=1)
dev.new();map(baseEdaRHTpate,bv="Vilaine-Oust",id_roe=NULL,typesortie=2)
dev.new();map(baseEdaRHTpate,bv="Vire",id_roe=NULL,typesortie=1)
dev.new();map(baseEdaRHTpate,bv="Vire",id_roe=NULL,typesortie=2)


#Récupération du bv dans baseEdaRHTpate@data 
#baseEdaRHTpate@datapate  bv, id_drain, mortalite
#baseEdaRHTpate@data   mortalite_totale, survie_finale_par_segment, id_drain, nextdownid

#id_drain<-120931   120904


#Pate France
#Intégration des données (nouvelles méthodes ?)
#mortalité turbines : ajout d'une colonne avec mortalité pour les 188 ouvrages pate et la médianne pour les autres
#ajout colonne débit : idem

#1) Méthode
#Répartition homogène : 1ang par 100m² soit 10^4 ang/km² de surface en eau
source("EDACCM/init.r")
source("EDARHT/function_PATE.R")
library(RColorBrewer)
load(file=str_c(datawd,"/dataEDArht/baseEdaRHTpate2.Rdata"))
baseEdaRHTpate@data$pred<-10^4*baseEdaRHTpate@data$surface  #surface en km²  pour avoir 1ang/100m²
baseEdaRHTpatedebit<-new("BaseEdaRHTpatedebit",
		baseODBC="baseODBCrht",
		schema="rht",
		table="pate_debit_classe",
		prkey="id_drain",
		zonegeo="France")
baseEdaRHTpatedebit<-loaddb(baseEdaRHTpatedebit)
Qrate<-baseEdaRHTpatedebit@datapatedebit
pate<-baseEdaRHTpate@datapate
t1<-Sys.time()
MortaliteOuvrage<-calculMortaliteOuvrage(Qmodule=baseEdaRHTpate@datapate$module,
		Qequipement=baseEdaRHTpate@datapate$q_equipement,
		alphai=cbind(Qrate$q75_rht[match(pate$bv,Qrate$bv)],Qrate$q90_rht[match(pate$bv,Qrate$bv)],Qrate$q95_rht[match(pate$bv,Qrate$bv)],Qrate$q975_rht[match(pate$bv,Qrate$bv)],Qrate$q99_rht[match(pate$bv,Qrate$bv)]),
		delta=cbind(c(-2.4,8.7877),c(-2.400580,5.767987),c(-4.558, 7)),
		tau=cbind(min(baseEdaRHTpate@datapate$mortalite70cm)/100,baseEdaRHTpate@datapate$mortalite70cm/100,max(baseEdaRHTpate@datapate$mortalite70cm)/100))
baseEdaRHTpate@datapate$mortalite<-MortaliteOuvrage[,2]
baseEdaRHTpate@datapate$mortalitefavorable<-MortaliteOuvrage[,1]
baseEdaRHTpate@datapate$mortalitedefavorable<-MortaliteOuvrage[,3]

t1<-Sys.time()
baseEdaRHTpate<-segment_mortality(baseEdaRHTpate)
print(Sys.time()-t1)  #1.62474 mins
#Adour
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE44851")
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE44848")
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE34245")
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE33595")
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE4907")

#BV
windows();map(baseEdaRHTpate,bv="Adour",id_roe=NULL,typesortie=1)
windows();map(baseEdaRHTpate,bv="Adour",id_roe=NULL,typesortie=2)

library(xtable) # pour pouvoir produire des tables LaTeX dans R
funtab<-function(bv){
	datapate<-baseEdaRHTpate@datapate[baseEdaRHTpate@datapate$bv==bv,c("bv","id_roe","nom","mortalite50cm","mortalite70cm","mortalite90cm")]
	rownames(datapate)<-1:nrow(datapate)
	pate.table <- xtable(x = datapate, label = "ouvrage",caption = str_c("Données d'ouvrage du bassin ",bv," 1 sur 3"))
	digits(pate.table)[c(4:6)] <- c(1,1,1)
	#print(pate.table, file = str_c("table_",bv,"_1.tex"), size = "tiny", NA.string = ".")
	write.table(pate.table, file = str_c(datawd,"/dataEDArht/tablerepartition_",bv,"_1.csv"),sep=";",row.names=FALSE)
	datapate<-baseEdaRHTpate@datapate[baseEdaRHTpate@datapate$bv==bv,c("bv","id_roe","nom","q_equipement","h","dmer","module","qe_qm")]
	rownames(datapate)<-1:nrow(datapate)
	pate.table <- xtable(x = datapate, label = "ouvrage",caption = str_c("Données d'ouvrage du bassin ",bv," 2 sur 3"))
	digits(pate.table)[c(2:7)] <- c(0,rep(1,4),3)
	#print(pate.table, file = str_c("table_",bv,"_2.tex"), size = "tiny", NA.string = ".")
	write.table(pate.table, file = str_c(datawd,"/dataEDArht/tablerepartition_",bv,"_2.csv"),sep=";",row.names=FALSE)
	datapate<-baseEdaRHTpate@datapate[baseEdaRHTpate@datapate$bv==bv,c("bv","id_roe","nom","mortalite","mortalitedefavorable","mortalitefavorable")]
	rownames(datapate)<-1:nrow(datapate)
	pate.table <- xtable(x = datapate, label = "ouvrage",caption = str_c("Données d'ouvrage du bassin ",bv," 3 sur 3"))
	#print(pate.table, file = str_c("table_",bv,"_3.tex"), size = "tiny", NA.string = ".")
	write.table(pate.table, file = str_c(datawd,"/dataEDArht/tablerepartition_",bv,"_3.csv"),sep=";",row.names=FALSE)
}
funtab("Adour")

#2) Méthode
#Répartition homogène : suivant la longueur des tronçons
source("EDACCM/init.r")
source("EDARHT/function_PATE.R")
library(RColorBrewer)
load(file=str_c(datawd,"/dataEDArht/baseEdaRHTpate2.Rdata"))
tablelength<-round(tapply(baseEdaRHTpate@data$length_km[!is.na(baseEdaRHTpate@data$bv)],baseEdaRHTpate@data$bv[!is.na(baseEdaRHTpate@data$bv)],sum),2)
tablepred<-round(tapply(baseEdaRHTpate@data$pred[!is.na(baseEdaRHTpate@data$bv)],baseEdaRHTpate@data$bv[!is.na(baseEdaRHTpate@data$bv)],sum),2)
baseEdaRHTpate@data$predinit<-baseEdaRHTpate@data$pred
baseEdaRHTpate@data$pred<-(baseEdaRHTpate@data$length_km*tablepred[baseEdaRHTpate@data$bv])/tablelength[baseEdaRHTpate@data$bv]
baseEdaRHTpatedebit<-new("BaseEdaRHTpatedebit",
		baseODBC="baseODBCrht",
		schema="rht",
		table="pate_debit_classe",
		prkey="id_drain",
		zonegeo="France")
baseEdaRHTpatedebit<-loaddb(baseEdaRHTpatedebit)
Qrate<-baseEdaRHTpatedebit@datapatedebit
pate<-baseEdaRHTpate@datapate
t1<-Sys.time()
MortaliteOuvrage<-calculMortaliteOuvrage(Qmodule=baseEdaRHTpate@datapate$module,
		Qequipement=baseEdaRHTpate@datapate$q_equipement,
		alphai=cbind(Qrate$q75_rht[match(pate$bv,Qrate$bv)],Qrate$q90_rht[match(pate$bv,Qrate$bv)],Qrate$q95_rht[match(pate$bv,Qrate$bv)],Qrate$q975_rht[match(pate$bv,Qrate$bv)],Qrate$q99_rht[match(pate$bv,Qrate$bv)]),
		delta=cbind(c(-2.4,8.7877),c(-2.400580,5.767987),c(-4.558, 7)),
		tau=cbind(min(baseEdaRHTpate@datapate$mortalite70cm)/100,baseEdaRHTpate@datapate$mortalite70cm/100,max(baseEdaRHTpate@datapate$mortalite70cm)/100))
baseEdaRHTpate@datapate$mortalite<-MortaliteOuvrage[,3]
baseEdaRHTpate@datapate$mortalitefavorable<-MortaliteOuvrage[,1]
baseEdaRHTpate@datapate$mortalitedefavorable<-MortaliteOuvrage[,3]

t1<-Sys.time()
baseEdaRHTpate<-segment_mortality(baseEdaRHTpate)
print(Sys.time()-t1)  #1.62474 mins
#Adour
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE44851")
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE44848")
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE34245")
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE33595")
windows();map(baseEdaRHTpate,bv="Adour",id_roe="ROE4907")
#BV
windows();map(baseEdaRHTpate,bv="Adour",id_roe=NULL,typesortie=1)
windows();map(baseEdaRHTpate,bv="Blavet",id_roe=NULL,typesortie=2)
library(xtable) # pour pouvoir produire des tables LaTeX dans R
funtab<-function(bv){
	datapate<-baseEdaRHTpate@datapate[baseEdaRHTpate@datapate$bv==bv,c("bv","id_roe","nom","mortalite50cm","mortalite70cm","mortalite90cm")]
	rownames(datapate)<-1:nrow(datapate)
	pate.table <- xtable(x = datapate, label = "ouvrage",caption = str_c("Données d'ouvrage du bassin ",bv," 1 sur 3"))
	digits(pate.table)[c(4:6)] <- c(1,1,1)
	#print(pate.table, file = str_c("table_",bv,"_1.tex"), size = "tiny", NA.string = ".")
	write.table(pate.table, file = str_c(datawd,"/dataEDArht/tablerepartition_",bv,"_1.csv"),sep=";",row.names=FALSE)
	datapate<-baseEdaRHTpate@datapate[baseEdaRHTpate@datapate$bv==bv,c("bv","id_roe","nom","q_equipement","h","dmer","module","qe_qm")]
	rownames(datapate)<-1:nrow(datapate)
	pate.table <- xtable(x = datapate, label = "ouvrage",caption = str_c("Données d'ouvrage du bassin ",bv," 2 sur 3"))
	digits(pate.table)[c(2:7)] <- c(0,rep(1,4),3)
	#print(pate.table, file = str_c("table_",bv,"_2.tex"), size = "tiny", NA.string = ".")
	write.table(pate.table, file = str_c(datawd,"/dataEDArht/tablerepartition_",bv,"_2.csv"),sep=";",row.names=FALSE)
	datapate<-baseEdaRHTpate@datapate[baseEdaRHTpate@datapate$bv==bv,c("bv","id_roe","nom","mortalite","mortalitedefavorable","mortalitefavorable")]
	rownames(datapate)<-1:nrow(datapate)
	pate.table <- xtable(x = datapate, label = "ouvrage",caption = str_c("Données d'ouvrage du bassin ",bv," 3 sur 3"))
	#print(pate.table, file = str_c("table_",bv,"_3.tex"), size = "tiny", NA.string = ".")
	write.table(pate.table, file = str_c(datawd,"/dataEDArht/tablerepartition_",bv,"_3.csv"),sep=";",row.names=FALSE)
}
funtab("Adour")


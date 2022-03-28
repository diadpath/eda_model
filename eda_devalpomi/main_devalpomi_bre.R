# Le fichier a été chargé en plusieurs étapes, Les scripts ont été laissés en place pour garder trace
# des étapes. Commencer par le chargement du init, il faut peut être changer les chemins dans init.r pour
# sqldf et changer les chemins dans le .xml qui est dans eda/edaccm.
# pour lancer les résultats saumons, ligne 79 chargement du tableau des densités, la prédiction choisie doit 
# être passée dans la variable "pred"
# Avant de lancer les cartes, il faut créer un shape avec la commande exportshape. Il faut aussi assigner le 
# nom du bassin versant à "bv".
# Deux autres fichiers sont nécessaires, le fichier des débits classés (ligne 105) et le fichier des ouvrages (ligne 109)
# L'ensemble des résultats est stocké dans le Rdata qui est chargé avant les cartes
# Author: cedric.briand
###############################################################################

# editer le fichier EDAload.xml, ce dernier n'est pas en contrôle de source
setwd("C:/Users/cedric.briand/Documents/workspace/EDA/")
#setwd("C:/Documents and Settings/vacataire.logrami.DREAL-CENTRE24/workspace/EDA/trunk/")
if (!(exists("baseODBC"))) source("EDACCM/init.r")
load(file = str_c(datawd,"/dataEDAlb2/allba.RData"))
# Passer directement à load(file = str_c(datawd,"/allba.RData"))
#library(gplots)
#
## chargement des résultats du modèle EDA
#load(file=str_c(datawd,"/dataEDArht/baseEdaRHTmodel2.Rdata")) # resultmodel
##str(baseEdaRHTpate)
#ba@data<-resultmodel@data
#Récupération du nom du bv connaissant id_drain aval


#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(214811)]<-"Loire entière" 
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(225205)]<-"Loire amont (au dessus de l'Arroux)" 
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(219486)]<-"Loire amont (Confluence avec l'Allier)" 
#
#
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(209549)]<-"Blavet"
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(213048)]<-"Mayenne"
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(212340)]<-"Vilaine-Oust"
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(216261)]<-"Vienne"
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(218815)]<-"Creuse"  
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(221666)]<-"Gartempe" 
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(214861)]<-"Cher"  
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(219530)]<-"Allier" 
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(226479)]<-"Sioule"
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(229500)]<-"Dore"  
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(232538)]<-"Alagnon"
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(224978)]<-"Arroux" 
#ba@data$bv[ba@data$id_drain%in%upstream_iddrain(218849)]<-"Vienne_amont"
#
#
##ba@data$bv[ba@data$id_drain%in%upstream_iddrain(230519)]<-"Gorre" 
##ba@data$bv[ba@data$id_drain%in%upstream_iddrain(231186)]<-"Birance" 
##ba@data$bv[ba@data$id_drain%in%upstream_iddrain(231012)]<-"Maulde" 
##ba@data$bv[ba@data$id_drain%in%upstream_iddrain(230218)]<-"Taurion" 
##ba@data$bv[ba@data$id_drain%in%upstream_iddrain(227807)]<-"Tarde" 
##ba@data$bv[ba@data$id_drain%in%upstream_iddrain(234012)]<-"Chapeauroux" 
##ba@data$bv[ba@data$id_drain%in%upstream_iddrain(233068)]<-"Lignon" 
##ba@data$bv[ba@data$id_drain%in%upstream_iddrain(232989)]<-"Ance du Nord" 
##ba@data$bv[ba@data$id_drain%in%upstream_iddrain(224388)]<-"Besbre" 
##ba@data$bv[ba@data$id_drain%in%upstream_iddrain(224978)]<-"Arroux" 

#
#t1<-Sys.time()
#ba<-upstream_segments(ba) # matrix upstream segments
#print(Sys.time()-t1)  #4.5 mins
#unique(ba@data$bv[!is.na(ba@data$bv)])
#
##save(ba,file=str_c(datawd,"/dataEDAlb2/ba.Rdata"))
#load(str_c(datawd,"/dataEDAlb2/ba.Rdata"))
# voir requete_de_travail_sea_hope.sql pour la table ci dessous, ajout de dmer, id_drain, et

prodsatbzh<-read.table("C:/Users/cedric.briand/Documents/workspace/p/devalpomi/R/data/surfprodsatbzhrht.csv",sep=";",header=TRUE)
colnames(prodsatbzh)<-tolower(colnames(prodsatbzh))
duplic<-prodsatbzh[prodsatbzh$id_drain%in%unique(prodsatbzh$id_drain[duplicated(prodsatbzh$id_drain)]),]

row<-as.numeric(rownames(duplic))
duplic2<-aggregate(cbind(prod_smolts_5.,prod_smolts_moy,prod_smolts_95.)~id_drain,sum,data=duplic)
duplic<-duplic[,-c(9,10,11)]
prodsatbzh<-prodsatbzh[-row,]
# extract only rows corresponding to the first unique element
duplic<-duplic[match(duplic2$id_drain,duplic$id_drain),]
# replace last three columns (with sums)
duplic[,c(9,10,11)]<-duplic2[,c(2,3,4)]
prodsatbzh<-rbind(prodsatbzh,duplic)
ba@data<-sqldf("select * from rht.prod_resultats_07_11_full",dbname="ouvragelb",host=getOption("sqldf.RPostgreSQL.host"))
ba@data<-merge(ba@data,prodsatbzh[,c("id_drain","prod_smolts_moy")],by="id_drain",all.x=TRUE,all.y=FALSE)

ba@data$pred<-ba@data$prod_smolts_moy

# ppst sont les production sans barrages
# prs production réelle données pêche électriques
# ppsa production potentielle actuelle (à partir d'un potentiel théorique de prod à 7.5)
# la valeur prédite pour les mortalités doit s'appeller "pred"
###################################
# Export des fichiers shape
##################################
ba@data$bv[ba@data$id_drain%in%upstream_iddrain(209549)]<-"Blavet" # en pratique ne sert plus à rien dans la méthode map
# la méthode map va chercher les id_drain qui sont à la fois dans layer et dans object@data (intersection)
ba<-exportshape(ba,bv<-"Blavet",id_drain_aval=209549)
# pour la Bretagne entière
#pgsql2shp -f "C:/Users/cedric.briand/Documents/workspace/EDAdata/dataEDAlb2/shp/Bre" -h w3.eptb-vilaine.fr -p 5432 -u postgres -g the_geom -r -k ouvragelb "select id_drain,ST_transform(ST_SimplifyPreserveTopology(the_geom,50),4326) as the_geom from rht.rhtvs2_loirebretagne r join (select st_union(the_geom) bre from shp.secteur where substr(code_sect,1,1) = 'J')sub on st_intersects(st_transform(the_geom,27572),bre);" 

####################################
# Chargement des données de debit
####################################

debits_classes<-sqldf("select * from lb.debits_classes_final",dbname=getOption("sqldf.RPostgreSQL.dbname"),host=getOption("sqldf.RPostgreSQL.host"))
## save(debits_classes,file="C:/Users/cedric.briand/Documents/workspace/p/devalpomi/R/data/debits_classes.Rdata")
#load(file="C:/Users/cedric.briand/Documents/workspace/p/devalpomi/R/data/debits_classes.Rdata")
# la table mortalite est construite par tableau_mortalite.R
ba@datapate<-sqldf("select * from lb.table_mortalite_ouvrage",dbname=getOption("sqldf.RPostgreSQL.dbname"),host=getOption("sqldf.RPostgreSQL.host"))

# ci dessous renommage de certaines variables pour compatibilité avec sea hope
ba@datapate$bv<-str_c(substring(ba@datapate$hydro_ref, 1, 1), tolower(substring(ba@datapate$hydro_ref, 2)))
ba@datapate<-chnames(ba@datapate,"ouv_id","id_roe")
ba@datapate$mort_sat<-as.numeric(ba@datapate$mort_sat)
ba@datapate$mort_ang<-as.numeric(ba@datapate$mort_ang)
# creation du shape ouvrage
# dans une console dos
# pgsql2shp -f "C:/Users/cedric.briand/Documents/workspace/EDAdata/dataEDAlb2/shp/pate" -h w3.eptb-vilaine.fr -p 5432 -u postgres -g the_geom -r -k ouvragelb "select o.*,st_transform(o1.the_geom,3035) as the_geom,o.ouv_id as id_roe, initcap(hydro_ref) as bv from lb.table_mortalite_ouvrage o join lb.t_ouvrage_ouv o1 on o.ouv_id=o1.ouv_id;"

## table_lb_mortalite_ouvrage
##load_library("XLConnect")
##wb = loadWorkbook(str_c("C:/Users/cedric.briand/Documents/workspace/p/devalpomi/R/data/tableau_mortalite.xlsx"), create = FALSE)
##ba@datapate<-readWorksheet(wb, sheet = "mortalite_final")

####################################
# Calcul des mortalités
####################################
# les données sont dans ba@data
#save(list=c("debits_classes","ba"),file = str_c(datawd,"/dataEDAlb2/allba.RData"))
#load(file = str_c(datawd,"/dataEDAlb2/allba.RData"))

#quelques changements temporaires
taumin<-min(ba@datapate$mort_sat[ba@datapate$mort_sat>0],na.rm=TRUE)/100 # 5%
taumin<-ba@datapate$mort_sat/100
taumax<-max(ba@datapate$mort_sat,na.rm=TRUE)/100 # 100%
taumax<-ba@datapate$mort_sat/100
#ba@datapate$mortalite_sat[is.na(ba@datapate$mortalite_sat)]<-10 # il n'y a plus de NA
# liste des ba sans id_drain  ba@datapate[is.na(ba@datapate$id_drain),"id_roe"]
ba@datapate<-ba@datapate[!is.na(ba@datapate$id_drain),] # il y a des NA pour l'instant
# pour certains ouvrages, le débit d'équipement est manquant.

# voir la progress bar pour voir la progression
# calcul des mortalites par ouvrage
MortaliteOuvrage<-calculMortaliteOuvrage2(Qmodule=ba@datapate$module,
		Qequipement=ba@datapate$eno_debitequipement,
		alphai=cbind(debits_classes$n_0305_10_rht[match(ba@datapate$hydro_ref ,debits_classes$hydro_ref )],
				debits_classes$n_0305_30_rht[match(ba@datapate$hydro_ref ,debits_classes$hydro_ref )],
				debits_classes$n_0305_50_rht[match(ba@datapate$hydro_ref ,debits_classes$hydro_ref )],
				debits_classes$n_0305_70_rht[match(ba@datapate$hydro_ref ,debits_classes$hydro_ref )],
				debits_classes$n_0305_90_rht[match(ba@datapate$hydro_ref ,debits_classes$hydro_ref )]),
		tau=cbind(taumin,ba@datapate$mort_sat/100,taumax))
ba@datapate$mortalite<-MortaliteOuvrage[,2]
ba@datapate$mortalitefavorable<-MortaliteOuvrage[,1]
ba@datapate$mortalitedefavorable<-MortaliteOuvrage[,3]

t1<-Sys.time()
# construit la matrice de ba@datadam
ba<-upstream_segments(ba) 
# calcule les mortalités
ba<-segment_mortality(ba)
print(Sys.time()-t1)  #10.15058 secs

baseODBC<-c("ouvragelb","postgres",passworddistant) #ouvragelb ouvragelbdistant
options(sqldf.RPostgreSQL.user = "postgres", 
		sqldf.RPostgreSQL.password = passworddistant,
		sqldf.RPostgreSQL.dbname = "ouvragelb",
		sqldf.RPostgreSQL.host = "1.100.1.6",# 1.100.1.6 w3.eptb-vilaine.fr
		sqldf.RPostgreSQL.port = 5432)
ddatawd<-"C:/Users/cedric.briand/Documents/workspace/p/devalpomi/R/data"
#save(list=c("debits_classes","ba"),file = str_c(ddatawd,"/babre.RData"))


#load(file = str_c(ddatawd,"/babre.RData"))


map(ba,bv="Blavet",id_roe="ROE14178",legendlocation="topright",
 titlelegend="production smolt en Bretagne",espece="smolts",
 zoom=8) #ecluse de talhouet

map(ba,bv="Bretagne",id_roe=NULL,legendlocation="topright",
		titlelegend="production smolt en Bretagne",espece="smolts",
		zoom=7,loct=c(0.1,0.4))
 bv="Blavet";id_roe="ROE14178";object<-ba;legendlocation="topright";zoom=6
 titlelegend="production smolt sans barrage";espece="smolts"
 sortie1=TRUE;sortie2=TRUE;sortie3=TRUE;sortie4=TRUE
#save(pate_layer_fort,file="C:/Users/cedric.briand/Documents/workspace/p/devalpomi/R/data/pate_layer_fort_ppsa.RData")
#save(pate_layer_fort,file="C:/Users/cedric.briand/Documents/workspace/p/devalpomi/R/data/pate_layer_fort_prs_allier.RData")

#save(pate_layer_fort,file="C:/Users/cedric.briand/Documents/workspace/p/devalpomi/R/data/pate_layer_fort_ppst.RData")
#save(pate_layer_fort,file="C:/Users/cedric.briand/Documents/workspace/p/devalpomi/R/data/pate_layer_fort_prs.RData")
#debug  de la fonction map, lancer les commandes ci-dessous 
# bv="Bretagne";id_roe=NULL;object<-ba;legendlocation="topright";zoom=6
# titlelegend="production smolt sans barrage";espece="smolt"
# sortie1=TRUE;sortie2=TRUE;sortie3=TRUE;sortie4=TRUE;loct=c(0.1,0.3)

#pgsql2shp -f "C:/Users/cedric.briand/Documents/workspace/EDAdata/dataEDAlb2/shp/Vie" -h 1.100.1.6 -p 5432 -u postgres -g the_geom -r -k ouvragelb "select id_drain,ST_transform(ST_SimplifyPreserveTopology(the_geom,50),4326) as the_geom from rht.rhtvs2_loirebretagne where id_drain in (select rht.upstream_segments(216261)) or id_drain=216261 ;"
#pgsql2shp -f "C:/Users/cedric.briand/Documents/workspace/EDAdata/dataEDAlb2/shp/Pate" -h 1.100.1.6 -p 5432 -u postgres -g the_geom -r -k ouvragelb "select ouv_seq,ST_transform(the_geom,4326) as the_geom ,tt.* from lb.table_mortalite_ouvrage tt join lb.t_ouvrage_ouv o on o.ouv_id=tt.ouv_id;"
#pgsql2shp -f "C:/Users/cedric.briand/Documents/workspace/EDAdata/dataEDAlb2/shp/ce" -h w3.eptb-vilaine.fr -p 5432 -u postgres -g geom -r -k ouvragelb "select  gid,geom as geom from shp.ce;"

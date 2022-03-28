# Fichier de chargement et de calcul de la couche RHT
# Etat = fonctionnel
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand, Céline Jouanin
# todo bdmap céline, projection celine,dist source cedric
# une fois les calculs distance source terminés, mettre à jour rht_topology avec les geometries de rht
# passer la requète de loaddb depuis clc vers BaseEda loaddball et supprimer la classe clc qui n'est pas nécessaire ici.  --->OK
# céline fait la jointure avec le roe et calcule par tronçon rht le nombre d'ouvrage ---> OK et la hauteur cumulée (dans BaseEdaRHTRiversegmentsROE.R )
# Céline adapte la méthode loadb pour roe... ---> intégration de nbdams dans BaseEdaRHT  -- OK
# Cédric doit adapter le parcours amont pour calculer le nombre de barrage cumulé et les hauteurs d'ouvrages cumulée (dans BaseEdaRHTRiversegmentsROE.R )--OK
# Céline données bdmap...

#///////////////////////////////////////////////////////////////////////////////////////////////#
#setwd("C:/Documents and Settings/cedric/Mes documents/Migrateur/programmes/workspace3.5/EDA")
source("EDACCM/init.r")
###########################
# chargement des données
#-------------------------#
# pour essai
#TODO dans les méthodes loaddb et loaddb_all faire appel à object@table plutôt que rht_topology
#Version 1
#rht=new("BaseEdaRHTriversegments",
#		baseODBC="baseODBCrht",
#		schema="rht",
#		table="rht_topology",
#		prkey="id_drain",
#		zonegeo="France")
#Version 2
rht=new("BaseEdaRHTriversegments",
		baseODBC="baseODBCrht",
		schema="rht",
		table="rhtvs2",
		prkey="id_drain",
		zonegeo="France")
# rht<-loaddb(rht)
#time for query (mins) 6.9  #celine : plus rapide que sur postgre
rht<-loaddb_all(rht)
# time for query (mins) 4.7

# 24 octobre 2011 Cédric save(rht,file=str_c(datawd,"/dataEDArht/rht_France.Rdata"))
# load(file=str_c(datawd,"/dataEDArht/rht_France.Rdata"))
nrow(rht@data)   #114564 lines (version2) 114600 lines (version1)  114633 lines (version0)
ncol(rht@data)   #69 columns

#########################################################
# Calcul des distances à la mer et des parcours ltree
#-------------------------------------------------------#
rht<-distance_sea(rht)

#Version 1
#write.table(rht@data[,c("id_drain","ltree_from_sea","dmer")],file=str_c(datawd,"/dataEDArht/rht_ltree_distancevs2.csv"),sep=";",row.names=FALSE)
#Version 2 rhtvs2
write.table(rht@data[,c("id_drain","ltree_from_sea","dmer")],file=str_c(datawd,"/dataEDArht/rht_ltree_distancevs2.csv"),sep=";",row.names=FALSE)
# 24 octobre 2011 save(rht,file=str_c(datawd,"/dataEDArht/rht.Rdata"))
roerht<-new("BaseEdaRHTriversegmentsROE",
		baseODBC="baseODBCrht",
		schema="rht",
		table="rhtvs2",
		prkey="id_drain",
		zonegeo="France",
		joinschema="rht",
		jointable="rhtvs2_roev2_nbdams",
		traveled_segments=vector())
roerht<-loaddb(roerht)   #142608 lines  pb on aurait du en avoir 114564

###################################
# Calcul des impacts des barrages
#---------------------------------#
roerht<-cumulated_dam_impact(roerht)
# réimport de la table csv dans la base rht_topology http://trac.eptb-vilaine.fr:8066/trac/wiki/CookBook%20join%20ROE_RHT
write.table(roerht@dataroe[,c("id_drain","cumnbbar")],file=str_c(datawd,"/dataEDArht/cumnbbar.csv"),sep=";",row.names=FALSE)



##############################################
######################################
# Final data building
#####################################
##############################################
#-----------------------------------------
# Loading data for the riversegments
#------------------------------------------
source("EDACCM/init.r")
rht=new("BaseEdaRHTriversegments",
		baseODBC="baseODBCrht",
		schema="rht",
		table="rhtvs2",
		prkey="id_drain",
		zonegeo="France")
# the following query will take at least 3 minutes for france... Be patient...
# the geometries of the riversegments are not imported in R.
rht<-loaddb_all(rht)

#Sauvegarde des données pour avoir l'ensemble des river segments de la RHT pour la France
save(rht,file=paste(datawd,"/dataEDArht/rht.RData",sep=""))
load(file=paste(datawd,"/dataEDArht/rht.RData",sep=""))

#-----------------------------------------
# loading electrofishing results
#-----------------------------------------------
# chargement de BDMAP et mise en forme maintenant reporté dans traitement oracle.R
#load(paste(datawd,"/dataEDAcommun/t_densite_final18-mai-2010.Rdata",sep=""))
#load(paste(datawd,"/dataEDAcommun/t_densite_final02-septembre-2010.Rdata",sep=""))
#load(paste(datawd,"/dataEDAcommun/t_densite_final04-novembre-2010_1.Rdata",sep=""))
#TODO Nom du Fichier à vérifier
load(paste(datawd,"/dataEDAcommun/t_densite_final23-mai-2014.Rdata",sep=""))
# jointure entre la rht et les peches...
# creation d'une classe permettant d'aller chercher la table de jointure
bd_map<-new("BaseEdaRHTriversegmentsbdmap",
		baseODBC="baseODBCrht",
		schema="rht",
		table="rhtvs2",
		prkey="id_drain",
		zonegeo="France",
		joinschema="bdmap2012",
		jointable="bdmap_rhtvs2",
		traveled_segments=vector())
bd_map<-loaddb(bd_map)  #9020 lines
# inserting data for riversegments manually
bd_map@data<-rht@data
bd_map@data<-bd_map@data[,-match("gid",colnames(bd_map@data))]
bd_map@databdmap<-merge(bd_map@data,bd_map@databdmap,by="id_drain")

# to buid the model we only keep the riversegments with an electrofishing station
bd_map@databdmap<-bd_map@databdmap[!is.na(bd_map@databdmap$st_codecsp),]
bd_map@databdmap=merge(bd_map@databdmap,t_densite_final,by="st_codecsp") # 21716 lines
# All electrofished riversegments
ers_full=bd_map@databdmap
# pour vérif carto lancer ici cartoanalysepechelec
# adding the area from the catchment to the upstream catchment 
# where the strahler order is one (it was not calculated)
#vect=c("catchment_area","art_11_13","art_14","arable_21","permcrop_22","pasture_23","hetagr_24","forest_31","natural_32_33","wetlands_4","inwat_51","marwat_52")
#vectup=paste("up_",vect,sep="")
#for (i in 1:length(vect)){
#	ers_full[ers_full$strahler==1,vectup[i]]<-ers_full[ers_full$strahler==1,vect[i]]
#}

save(ers_full,file=paste(datawd,"/dataEDArht/ers_full.RData",sep=""))
load(file=paste(datawd,"/dataEDArht/ers_full.RData",sep=""))
#pour s'assurer que le code CSP est bien en character
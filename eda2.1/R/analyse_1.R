# analyse_1.R
# Handling the data  
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#**********************************************************#
#     Downloading init (library & codes necessary)         #
#**********************************************************#
source("EDACCM/init.r")

soussecteur<-c("Adour","Artois-Picardie","Bretagne","Corse","Garonne","Loire","Meuse","Rhin","Rhone-Mediterranee","Seine-Normandie")
secteur<-select.list(c("France",soussecteur),multiple=FALSE)

#**********************************************************#
#     Downloading the data RHT                             #
#**********************************************************#
#Tous les Rdata doivent être enregistrés sous la forme : rht_secteur.RData (avec le nom de chaque secteur)
#y compris pour la France : rht_France.RData
switch(secteur,"France"={
			load(file=paste(datawd,"/dataEDArht/rht.RData",sep=""))
			rht<-rht@data
		},if(secteur%in%soussecteur){
			load(file=paste(datawd,"/dataEDArht/rht.RData",sep=""))
			rht<-rht@data
			rht<-rht[rht$uga%in%secteur,]
		}
)

#Changement des noms de variables
source("EDARHT/analyse_22_data_functions.R")
rht<-chnamesrht(rht)

#Distance
#!!!Attention :
#dsource: variable calculée avec la topologie, dsource du segment amont=length/2
#d_source correspond à la variable d'Hervé, à ne pas utiliser.
#pour les tronçons avec dsource=0 (problème de topologie), remplacement de distance_source par d_source
#pour les tronçons avec dmer=0 et dsource=0
rht<-analyse_distance_km(rht)

#Tous les tronçons non affectés dans un UGA sont notés "foreign"
	#select r.id_drain, uga from rht.rht r join uga2010.id_drain u on u.id_drain=r.id_drain where uga is null;#Création d'un groupe "foreign" pour éviter d'avoir des NA dans certaines fonctions
#sinon il faut utiliser %in% au lieu de ==
	#rht$uga[is.na(rht$uga)]<-"foreign"   #90 lignes
rht<-analyse_2_uga(rht)


#France 114600 tronçons
#Adour 3881
#Artois-Picardie  4060
#Bretagne 6466
#Corse 1774
#Garonne 19642
#Loire 27742
#Meuse 1630
#Rhin 4773
#Rhone-Mediterranee 24991
#Seine-Normandie 19551

#**********************************************************#
#     Downloading the data  ERS                            #
#**********************************************************#
#ers : electrofished river segments
#Les données brutes doivent être enregistrées sous la forme : ers_full_France ou ers_full_secteur
switch(secteur,"France"={
			load(file=paste(datawd,"/dataEDArht/ers_full.RData",sep=""))
		},if(secteur%in%soussecteur){
			load(file=paste(datawd,"/dataEDArht/ers_full.RData",sep=""))
			ers_full<-ers_full[ers_full$uga%in%secteur,]
		}
)	
#write.table(ers_full,file=paste(datawd,"/dataEDArht/ers_full_",secteur,".csv",sep=""),sep=";")

	
#**********************************************************#
#     Exploring the data   ers_full                        #
#**********************************************************#
	dim(ers_full)
	summary(ers_full)
	names(ers_full)
	dim(ers_full)
	Ndata<-dim(ers_full)[1]

#Changement des noms de variables (chnamesrht into source("EDARHT/analyse_22_data_functions.R"))
	ers_full<-chnamesrht(ers_full)
	
#France 21923
#Adour 836
#Artois-Picardie 653
#Bretagne 1570
#Corse 272
#Garonne 3058
#Loire 1781
#Meuse 826
#Rhin 2506
#Rhone-Mediterranee 5271
#Seine-Normandie 5147

#**********************************************************#
#            (2)     Data Extraction	                   #
#**********************************************************#
switch(secteur,"France"={
			ers_full<-chnamesbdmap(ers_full)
			source("EDARHT/analyse_21_data_extraction.R")
		},if(secteur%in%soussecteur){
			ers_full<-chnamesbdmap(ers_full)
			source("EDARHT/analyse_21_data_extraction.R")
			ers<-ers[ers$uga%in%secteur,]			
		}
)
#chnames function in EDACCM\utilitaires.R

	length(unique(ers_full$st_id)) #length(unique(ers_full$st_id))
	table(ers_full$methodeprospection)
#Distance sea and Distance source are changed in km
#catchment_area is in kilometers
	
#Two methods to calculate the p value from the CLC :
#using the catchment_area with the function analyse_2_clc
#or the sum of the surface from the CLC with the function analyse_2_clc_surfaceCLC
	source("EDARHT/analyse_22_data_functions.R")
# calculations of distances in km
	ers_full<-analyse_distance_km(data=ers_full)
	ers<-analyse_distance_km(data=ers)
	
# calculation of percentages
#ers<-analyse_2_clc(data=ers)
#ers_full<-analyse_2_clc(data=ers_full)
#rht<-analyse_2_clc(rht)
#So if you want to use the surface from the CLC run this :
# the percentage are calculated according to the surface of the clc and not of catchment from rht
# so the following is more accurate
	rht<-analyse_prop_clc_surfaceCLC(rht)
	ers_full<-analyse_prop_clc_surfaceCLC(data=ers_full)
	ers<-analyse_prop_clc_surfaceCLC(data=ers)
	
#Tous les tronçons non affectés dans un UGA sont notés "foreign" #3 lignes  coté espagnol dans ers_full_France
# nommage des uga pour les modèles et regroupement Rhin Meuse
# et correction des barrages pour la France
	ers_full<-analyse_2_uga(data=ers_full)
	ers<-analyse_2_uga(data=ers)
	
	rht<-analyse_2_fUGA(data=rht)
	ers_full<-analyse_2_fUGA(data=ers_full)
	ers<-analyse_2_fUGA(data=ers)
#	source("EDARHT/analyse_24_data_extraction_foreign_dams.R")  
#les nb de barrages transfrontaliers sont déjà pris en compte dans nbdams

	save(ers,file=paste(datawd,"/dataEDArht/ers_",secteur,".RData",sep=""))
	load(file=paste(datawd,"/dataEDArht/ers_",secteur,".RData",sep=""))
	
	dim(ers)
	summary(ers)
	names(ers)
#France	 8446
#Adour 241
#Artois-Picardie 123
#Bretagne 943
#Corse 207
#Garonne 1586
#Loire 719
#Meuse 20
#Rhin 63
#Rhone-Mediterranee 3167
#Seine-Normandie 1375
	
#Suppression de la ligne avec NA valeurs pour cs_height et cs_nbdams dans analyse_2_data_extraction
	
#Pour vérification
	ers[is.na(ers$uga),c("id_drain","cs_nbdams","st_id","totalnumber","d")]
	ers_full[is.na(ers_full$uga),]
	
	
	
#Suppression des riversegments appartenant à foreign (riversegments transfrontaliers ou sans UGA(NA))
	ers<-ers[ers$uga!="foreign",]
	ers_full<-ers_full[ers_full$uga!="foreign",]
	if(secteur%in%soussecteur){
		rht<-rht[rht$uga!="foreign",]
	}

#Colonne permettant de connaître les id_drain intégrés dans ers.
	rht$ersdata[rht$id_drain%in%ers$id_drain[duplicated(ers$id_drain)==FALSE]]<-2
	rht$ersdata[is.na(rht$ersdata)]<-1


#Colonne permettant de connaître la présence dans ers
	ers_full$prsabs[ers_full$totalnumber>0]<-1
	ers_full$prsabs[ers_full$totalnumber==0]<-0
	ers$prsabs[ers$totalnumber>0]<-1
	ers$prsabs[ers$totalnumber==0]<-0
	ersmeand<-tapply(ers$d,ers$id_drain,mean,na.rm=TRUE)
	rht[match(names(ersmeand),rht$id_drain),"meand"]<-ersmeand
	rm(ersmeand)
	rht$ersprsabs[rht$id_drain%in%ers$id_drain[duplicated(ers$id_drain)==FALSE&ers$prsabs==1]]<-1
	rht$ersprsabs[rht$id_drain%in%ers$id_drain[duplicated(ers$id_drain)==FALSE&ers$prsabs==0]]<-0
	rht$ersprsabs[is.na(rht$ersprsabs)]<-2  #Non connu
	
	dim(rht)
	dim(ers_full)
	dim(ers)

#France
#Adour
#Artois-Picardie
#Bretagne
#Corse
#Garonne
#Loire
#Meuse
#Rhin
#Rhone-Mediterranee
#Seine-Normandie


save(rht,file=paste(datawd,"/dataEDArht/rht_",secteur,".RData",sep=""))
save(ers,file=paste(datawd,"/dataEDArht/ers_",secteur,".RData",sep=""))

# ici limite DU LANCEMENT

#**********************************************************#
#            A lancer pour POSE et rapport    dans l'ordre #
#**********************************************************#
#  Analyse_1
#  Analyse_51_correlation
#  Analyse_12_collinearity
#  Analyse_3_data_distribution
#  Analyse_10_OK_modele_dbeel
#  Predict_1_dbeel
#  Predict_1_dbeel_response_curve
#  Predict_1_dbeel_response_curve_Silver_eel

#**********************************************************#
#                Etude de la collinearité      (OK)        #
#**********************************************************#
source("EDARHT/analyse_12_collinearity.R")

#**********************************************************#
#            (3)    Data Distribution (OK mais selectionner) #
#**********************************************************#
source("EDARHT/analyse_3_data_distribution.R")  #A lancer entièrement OK
graphics.off()

#**********************************************************#
#            (4)    Data Description  #
#**********************************************************#
source("EDARHT/analyse_4_data_description.R")

#**********************************************************#
#            (41)    Comparaison données RHT-ers    (bof)  #
#**********************************************************#
source("EDARHT/analyse_41_comparaison_RHT_ers.R")


#**********************************************************#
#            (5)    Etude des corrélations   (Bof)         #
#**********************************************************#
#Pairplot of our explanatory variables indicating collinearity
source("EDARHT/analyse_51_correlation.R")  #(OK)

#**********************************************************#
#                      Correlation spatiales	                       #
#**********************************************************#
source("EDARHT/analyse_8_correlationsspatiales.R")
list_cor<-list_corresp(ers,silent=TRUE)
save(list_cor,file=paste(datawd,"/dataEDArht/list_cor.Rdata",sep=""))


#**********************************************************#
#                      River width   	                       #
#**********************************************************#
source("EDARHT/analyse_9_riverwidth.R")


#**********************************************************#
#                      Model    	                       #
#**********************************************************#
source("EDARHT/analyse_10_model.R")
source("EDARHT/analyse_10_OK_model.R")

source("EDARHT/analyse_10_OK_model_dbeel.R") # OK

#**********************************************************#
#                      Prediction  	                       #
#**********************************************************#
source("EDARHT/Predict_1_dbeel.R")
source("EDARHT/Predict_1_dbeel_response_curve.R")
source("EDARHT/Predict_1_dbeel_response_curve_Silver_eel.R")
#Extraction des données ERS_full et ERS
# avec la function analyse_2_data_extraction
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#Suppression des stations mal projetées sur la CCM
#Supression des stations mal projetés (suite aux analyses dans river width, reste encore des pb non résolus)



#ers_full<-ers_full[!ers_full$st_id%in%c("01800015","01800023","01800120","01620003",
#				"02570032","02680142","02550134","02550022","02540139","02540140","02540157",
#				"03080009","03080085","03080190","03910039",
#				"05310014","0564A012","0540A003",
#				"062B0036","06700011","06040073"),]
#
## Suppression des stations :
#ers_full<-ers_full[!ers_full$st_id%in%c("0547C025","06840051","04430072","06250162","0532B006"),]
#

#...........................................................
#Création d'un numéro pour chaque gid (commence à 1 ! et sans trous )
#Ce qui nous permettra de récuperer par la suite seulement les stations suivies sans interruption
#sur une certaine période
#et de travailler correctement pour la programmation, avec des matrices ou autres 
#Num

Ndata<-dim(ers_full)[1]
ers_full$N<-rep(1,Ndata)
colnames(ers_full)
#Identifiant unique (sans trous dans la série des identifiants)
Num<-max(ers_full$gid.x)
for(i in 1:Ndata){
	Num[i]<-which(ers_full$gid.x[i]==ers_full$gid.x[!(duplicated(ers_full$gid.x))])
}
ers_full$Num<-Num

#Nombre de fois où le gid a été suivi sur la période d'étude
Suivi<-tapply(ers_full$N,ers_full$gid.x,sum)
Suivi<-data.frame(gid.x=names(Suivi),Suivi=Suivi)
ers_full<-merge(ers_full,Suivi,all.x=T)


colnames(ers_full)

CVlameeau<-tapply(ers_full$op_cs_largeurlameeau,ers_full$st_id,sd,na.rm=T)/tapply(ers_full$op_cs_largeurlameeau,ers_full$st_id,mean,na.rm=T)
CVlitmin<-tapply(ers_full$op_cs_largeurlitmineur,ers_full$st_id,sd,na.rm=T)/tapply(ers_full$op_cs_largeurlitmineur,ers_full$st_id,mean,na.rm=T)
CVlameeau<-data.frame(st_id=names(CVlameeau),CVlameeau=CVlameeau)
CVlitmin<-data.frame(st_id=names(CVlitmin),CVlitmin=CVlitmin)

ers_full<-merge(ers_full,CVlitmin,all.x=T)
ers_full<-merge(ers_full,CVlameeau,all.x=T)

if (secteur!="Meuse"){
#CVlameeaustrahler<-tapply(ers_full$op_cs_largeurlameeau,ers_full$st_id|ers_full$strahlermax,sd,na.rm=T)/tapply(ers_full$op_cs_largeurlameeau,ers_full$st_id*ers_full$strahlermax,mean,na.rm=T)
}
#...........................................................
#  Calculating the percentage of NA values
nas=apply(ers_full,2,function(X)sum(is.na(X)))/nrow(ers_full)
nas=nas[nas>0]
round(nas*100)


#...........................................................
# Deleting variables unnecessary (with NA)
# A rajouter "op_largsdt","op_largprospdroit","op_largprospgauche"
ers_full=ers_full[,!colnames(ers_full)%in%c("op_listeespecescibles",
				"op_longprospdroit",
				"op_longprospgauche",
				"op_longsdt",
				"st_distancemer",
				"ta_code")]
##We need the "op_nbrsondage" to calculate the ef_wetted_area for the EPA
##but in fact the variable is non available.


#...........................................................
#Creating the variable month
ers_full$month<-as.numeric(substr(ers_full$ob_starting_date,6,7))

nrow(ers_full)
# strftime(ers_full$ob_starting_date, format="%m")

	
#...........................................................
#Creating the variable week
ers_full$week<-as.numeric(strftime(ers_full$ob_starting_date, format="%U"))

#...........................................................
#Recodage des variables
if (secteur!="Meuse"){
ers_full$n150<-ers_full$"150"
ers_full$n150_300<-ers_full$"150_300"
ers_full$n300_450<-ers_full$"300_450"
ers_full$n450_600<-ers_full$"450_600"
ers_full$n600_750<-ers_full$"600_750"
ers_full$n750_900<-ers_full$"750_900"
ers_full$n900<-ers_full$"900"
ers_full$nbtot<-ers_full$nbtotalclasstail
}
#Compte tenu du peu de données, les effectifs n600_750,n750_900,n900
#sont regroupés dans n600
#ers_full$n600<-ers_full$n600_750+ers_full$n750_900+ers_full$n900 # ca on fait pas c'est les classes de tailles et on les a pas

#...........................................................
#Calcul des densités (#/100m²)
nb<-ers_full$totalnumber
nb[nb==0]<-1 #to avoid division by zero
if (secteur!="Meuse"){
ers_full$d_150=ifelse(ers_full$ef_wetted_area==0,NA,(ers_full$"150"/ers_full$ef_wetted_area*100)*ers_full$NCS/nb)
ers_full$d_150_300=ifelse(ers_full$ef_wetted_area==0,NA,(ers_full$"150_300"/ers_full$ef_wetted_area*100)*ers_full$NCS/nb)
ers_full$d_300_450=ifelse(ers_full$ef_wetted_area==0,NA,(ers_full$"300_450"/ers_full$ef_wetted_area*100)*ers_full$NCS/nb)
ers_full$d_450_600=ifelse(ers_full$ef_wetted_area==0,NA,(ers_full$"450_600"/ers_full$ef_wetted_area*100)*ers_full$NCS/nb)
ers_full$d_600_750=ifelse(ers_full$ef_wetted_area==0,NA,(ers_full$"600_750"/ers_full$ef_wetted_area*100)*ers_full$NCS/nb)
ers_full$d_750_900=ifelse(ers_full$ef_wetted_area==0,NA,(ers_full$"750_900"/ers_full$ef_wetted_area*100)*ers_full$NCS/nb)
ers_full$d_900=ifelse(ers_full$ef_wetted_area==0,NA,(ers_full$"900"/ers_full$ef_wetted_area*100)*ers_full$NCS/nb)
ers_full$d=ifelse(ers_full$ef_wetted_area==0,NA,(ers_full$totalnumber/ers_full$ef_wetted_area*100)*ers_full$NCS/nb)
rm(nb)
}

#...........................................................
# Choix des stations ou le transport des civelles a été effectué # pas pour Meuse
#annee_transport=c(1997,1998,1998,1998,1999)
#station=c('04410033','04180035','04180047','04450013','04030012')
summary(subset(ers_full,ers_full$st_id %in% stations))  

#--56 points de pêche
#**********************************************************#
# réinsertion des données du premier passage des pêches complètes
#**********************************************************#


#extrait les pêches complètes où l'effectif a été estimé
# on vire les lignes ou il y a des na sauf pour les colonnes c("totalnumberestim","op_cs_largeurlameeau",....
jeu_complet=apply(ers_full[,!(names(ers_full)%in% c("totalnumberestim","op_cs_largeurlameeau","op_cs_profmoyen","op_longueur","op_surfaceechantillon"))],1,function(x) sum(is.na(x)))==0  & (ers_full$ef_wetted_area <=3000) & (ers_full$annee>1983)
possibilite_estime=!is.na(ers_full[jeu_complet,"totalnumberestim"]) & ers_full[jeu_complet,"methodeprospection"]=="complete" 
a_reinserer=ers_full[jeu_complet,][possibilite_estime,]
a_reinserer$methode_prospection="complète.estime"
#hypo = efficacité idem sur chaque classe de taille
a_reinserer$nb_150=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_150 / a_reinserer$totalnumber * a_reinserer$estime))
a_reinserer$nb_150_300=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_150_300 / a_reinserer$totalnumber * a_reinserer$estime))
a_reinserer$nb_300_450=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_300_450 / a_reinserer$totalnumber * a_reinserer$estime))
a_reinserer$nb_450_600=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_450_600 / a_reinserer$totalnumber * a_reinserer$estime))
a_reinserer$nb_600_750=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_600_750 / a_reinserer$totalnumber * a_reinserer$estime))
a_reinserer$nb_750_900=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_750_900 / a_reinserer$totalnumber * a_reinserer$estime))
a_reinserer$nb_900=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_900 / a_reinserer$totalnumber * a_reinserer$estime))
levels(ers_full$methodeprospection)=c(levels(ers_full$methodeprospection),"complète.estime")
jeu_final=ajout_data(ers_full[jeu_complet,],a_reinserer)
#

#**********************************************************#
#**********************************************************#
#     Extraction des données                               #
#**********************************************************#
# Sélection des données avec
# méthode prospection = complete (op_cd_methodeprospection==843)avec 2 passages (uniquement)
# annee>1983
# month = avril à novembre
# lotG = True
# ef_wetted_area connu
# ef_wetted_area <3000m
# sans les stations où il y a du transport
# moyen de prospection = "A pied" op_cd_moyenprospection=
# sans objectif de pêche = sauvetage ou recuperation/Transfert

ers_full$month<-as.numeric(ers_full$month)
# data c'est une fonction
analyse_2_data_extraction<-function(data){
ers<-data[data$ef_fishingmethod=="843"&data$ef_nbpas==2&!is.na(data$ef_nbpas)
				&(data$annee>1983)&(data$month>3)&(data$month<12)
				# &(!data$test_lotG=="FALSE"|is.na(data$test_lotG)) # j ai pas de lot??
				&!is.na(data$ef_wetted_area)
				&data$ef_wetted_area<=3000
				# &!data$st_id %in% station # pas de station de déversements
				&data$moyenprospection=="A pied"
			    &!data$op_cd_objectifpeche %in% c(865,864)
				&!is.na(data$cs_nbdams)
				&!is.na(data$cs_height),]
dim(ers)[1]
summary(ers)
names(ers)
return(ers)
}

ers<-analyse_2_data_extraction(data=ers_full)






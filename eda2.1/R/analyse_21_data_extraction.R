# Fonctions spécifiques aux données bdmap 
# Extraction des données ERS_full et ERS 
# avec la function analyse_extraction
#
# Author: Celine.Jouanin
###############################################################################

#Changing the names of the variables in bdmap
chnamesbdmap<-function(data){chnames(data,
			old_variable_name=c("st_codecsp","op_datedebut","op_longueur","op_nbrpassage","st_id","ot_effectif","ot_effectifestim","pa_effectif","effort","op_cd_methodeprospection"),
			new_variable_name=c("st_id","ob_starting_date","ef_fished_length","ef_nbpas","st_id_bdmap","totalnumber","NCS","nbp1","ef_wetted_area","ef_fishingmethod"))
}

#Suppression des stations mal projetées sur la CCM
#Supression des stations mal projetés (suite aux analyses dans river width, reste encore des pb non résolus)


#...........................................................
#Création d'un numéro pour chaque gid (commence à 1 ! et sans trous )
#Ce qui nous permettra de récuperer par la suite seulement les stations suivies sans interruption
#sur une certaine période
#et de travailler correctement pour la programmation, avec des matrices ou autres 
#Num

#Ndata<-dim(ers_full)[1]
#ers_full$N<-rep(1,Ndata)

#Nombre de fois où le gid a été suivi sur la période d'étude
Suivi<-select(ers_full,op_numero)%.%group_by(op_numero)%.%summarize(N=n())
ers_full<-merge(ers_full,Suivi,by="op_numero",all.x=T)

CVlameeau<-tapply(ers_full$op_cs_largeurlameeau,ers_full$st_id,sd,na.rm=T)/tapply(ers_full$op_cs_largeurlameeau,ers_full$st_id,mean,na.rm=T)
CVlitmin<-tapply(ers_full$op_cs_largeurlitmineur,ers_full$st_id,sd,na.rm=T)/tapply(ers_full$op_cs_largeurlitmineur,ers_full$st_id,mean,na.rm=T)
CVlameeau<-data.frame(st_id=names(CVlameeau),CVlameeau=CVlameeau)
CVlitmin<-data.frame(st_id=names(CVlitmin),CVlitmin=CVlitmin)

ers_full<-merge(ers_full,CVlitmin,all.x=T)
ers_full<-merge(ers_full,CVlameeau,all.x=T)

#CVlameeaustrahler<-tapply(ers_full$op_cs_largeurlameeau,ers_full$st_id|ers_full$strahlermax,sd,na.rm=T)/tapply(ers_full$op_cs_largeurlameeau,ers_full$st_id*ers_full$strahlermax,mean,na.rm=T)

#...........................................................
#  Calculating the percentage of NA values
nas=apply(ers_full,2,function(X)sum(is.na(X)))/nrow(ers_full)
nas=nas[nas>0]
round(nas*100)
nas=apply(rht,2,function(X)sum(is.na(X)))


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

analyse_time<-function(data){
	#...........................................................
	#Creating the variable month
	data$month<-as.numeric(substr(data$ob_starting_date,6,7))
	data$month<-as.numeric(data$month)
	#...........................................................
	#Creating the variable week
	data$week<-as.numeric(strftime(data$ob_starting_date, format="%U"))
	return(data)
}
ers_full<-analyse_time(ers_full)
analyse_density<-function(data){
	#...........................................................
	#Recodage des variables
	data$n150<-data$"150"
	data$n150_300<-data$"150_300"
	data$n300_450<-data$"300_450"
	data$n450_600<-data$"450_600"
	data$n600_750<-data$"600_750"
	data$n750_900<-data$"750_900"
	data$n900<-data$"900"
	data$nbtot<-data$nbtotalclasstail
	
	#Compte tenu du peu de données, les effectifs n600_750,n750_900,n900
	#sont regroupés dans n600
	data$n600<-data$n600_750+data$n750_900+data$n900
	
	#...........................................................
	#Calcul des densités (#/100m²)
	nb<-data$totalnumber
	nb[nb==0]<-1 #to avoid division by zero
	data$d_150=ifelse(data$ef_wetted_area==0,NA,(data$"150"/data$ef_wetted_area*100)*data$NCS/nb)
	data$d_150_300=ifelse(data$ef_wetted_area==0,NA,(data$"150_300"/data$ef_wetted_area*100)*data$NCS/nb)
	data$d_300_450=ifelse(data$ef_wetted_area==0,NA,(data$"300_450"/data$ef_wetted_area*100)*data$NCS/nb)
	data$d_450_600=ifelse(data$ef_wetted_area==0,NA,(data$"450_600"/data$ef_wetted_area*100)*data$NCS/nb)
	data$d_600_750=ifelse(data$ef_wetted_area==0,NA,(data$"600_750"/data$ef_wetted_area*100)*data$NCS/nb)
	data$d_750_900=ifelse(data$ef_wetted_area==0,NA,(data$"750_900"/data$ef_wetted_area*100)*data$NCS/nb)
	data$d_900=ifelse(data$ef_wetted_area==0,NA,(data$"900"/data$ef_wetted_area*100)*data$NCS/nb)
	data$d=ifelse(data$ef_wetted_area==0,NA,(data$totalnumber/data$ef_wetted_area*100)*data$NCS/nb)
	rm(nb)
	return(data)
}
ers_full<-analyse_density(ers_full)
#...........................................................
# Choix des stations ou le transport des civelles a été effectué
#annee_transport=c(1997,1998,1998,1998,1999)
#station=c('04410033','04180035','04180047','04450013','04030012')
#summary(subset(ers_full,ers_full$st_id %in% station))  

#--56 points de pêche
#**********************************************************#
# réinsertion des données du premier passage des pêches complètes
#**********************************************************#


#extrait les pêches complètes où l'effectif a été estimé
# on vire les lignes ou il y a des na sauf pour les colonnes c("totalnumberestim","op_cs_largeurlameeau",....
#jeu_complet=apply(ers_full[,!(names(ers_full)%in% c("totalnumberestim","op_cs_largeurlameeau","op_cs_profmoyen","op_longueur","op_surfaceechantillon"))],1,function(x) sum(is.na(x)))==0  & (ers_full$ef_wetted_area <=3000) & (ers_full$annee>1983)
#possibilite_estime=!is.na(ers_full[jeu_complet,"totalnumberestim"]) & ers_full[jeu_complet,"methodeprospection"]=="complete" 
#a_reinserer=ers_full[jeu_complet,][possibilite_estime,]
#a_reinserer$methode_prospection="complète.estime"
#hypo = efficacité idem sur chaque classe de taille
#a_reinserer$nb_150=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_150 / a_reinserer$totalnumber * a_reinserer$estime))
#a_reinserer$nb_150_300=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_150_300 / a_reinserer$totalnumber * a_reinserer$estime))
#a_reinserer$nb_300_450=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_300_450 / a_reinserer$totalnumber * a_reinserer$estime))
#a_reinserer$nb_450_600=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_450_600 / a_reinserer$totalnumber * a_reinserer$estime))
#a_reinserer$nb_600_750=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_600_750 / a_reinserer$totalnumber * a_reinserer$estime))
#a_reinserer$nb_750_900=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_750_900 / a_reinserer$totalnumber * a_reinserer$estime))
#a_reinserer$nb_900=ifelse(a_reinserer$totalnumber==0,0,round(a_reinserer$nb_900 / a_reinserer$totalnumber * a_reinserer$estime))
#levels(ers_full$methodeprospection)=c(levels(ers_full$methodeprospection),"complète.estime")
#jeu_final=ajout_data(ers_full[jeu_complet,],a_reinserer)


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





ers<-analyse_extraction(ers_full,
		period_year=c(1984:max(ers_full$annee)),
		period_month=(4:11),
		fishingmethod="843",
		nbpas=2,
		seuil_wetted_area=3000,
		station_repeuplement=c('04410033','04180035','04180047','04450013','04030012'),
		moyen_prospection="A pied",
		objectif_peche=c(865,864))
ers<-ers[ers$uga!="foreign",]
ers$op_id<-1:dim(ers)[1]
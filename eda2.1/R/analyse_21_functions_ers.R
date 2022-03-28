# Fonctions spécifiques aux données bdmap pour ers_full et ers
# 
# Changement des noms : chnamesbdmap
# Identifiant : analyse_id
# analyse_largeur_eau
# Colonnes à supprimer : analyse_columns_deleted
# Calcul des densités : analyse_density 
# Intégration du temps : analyse_time
# Extraction des données ERS_full et ERS :analyse_extraction
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Celine Jouanin
###############################################################################

#Changing the names of the variables in bdmap
chnamesbdmap<-function(data){chnames(data,
			old_variable_name=c("st_codecsp","op_datedebut","op_longueur","op_nbrpassage","st_id","ot_effectif","ot_effectifestim","pa_effectif","effort","op_cd_methodeprospection"),
			new_variable_name=c("st_id","ob_starting_date","ef_fished_length","ef_nbpas","st_id_bdmap","totalnumber","NCS","nbp1","ef_wetted_area","ef_fishingmethod"))
}
#Attention pour la suite, les noms des variables ont été changés (A prendre en compte)

#Suppression des stations mal projetées sur la CCM
#Supression des stations mal projetés (suite aux analyses dans river width, reste encore des pb non résolus)

#...........................................................
#Création d'un numéro pour chaque gid (commence à 1 ! et sans trous )
#Ce qui nous permettra de récuperer par la suite seulement les stations suivies sans interruption
#sur une certaine période
#et de travailler correctement pour la programmation, avec des matrices ou autres 
#Num
analyse_id<-function(data){
	Ndata<-dim(data)[1]
	data$N<-rep(1,Ndata)
	#Identifiant unique (sans trous dans la série des identifiants)
	Num<-max(data$id_drain)
	for(i in 1:Ndata){
		Num[i]<-which(data$id_drain[i]==data$id_drain[!(duplicated(data$id_drain))])
	}
	data$Num<-Num
	
	#Nombre de fois où le id_drain a été suivi sur la période d'étude
	Suivi<-tapply(data$N,data$id_drain,sum)
	Suivi<-data.frame(id_drain=names(Suivi),Suivi=Suivi)
	data<-merge(data,Suivi,all.x=T)
}

remove_unwantedchar<-function(data){
	unwanted_array = list(    'Š'='S', 'š'='s', 'Ž'='Z', 'ž'='z', 'À'='A', 'Á'='A', 'Â'='A', 'Ã'='A', 'Ä'='A', 'Å'='A', 'Æ'='A', 'Ç'='C', 'È'='E', 'É'='E',
			'Ê'='E', 'Ë'='E', 'Ì'='I', 'Í'='I', 'Î'='I', 'Ï'='I', 'Ñ'='N', 'Ò'='O', 'Ó'='O', 'Ô'='O', 'Õ'='O', 'Ö'='O', 'Ø'='O', 'Ù'='U',
			'Ú'='U', 'Û'='U', 'Ü'='U', 'Ý'='Y', 'Þ'='B', 'ß'='Ss', 'à'='a', 'á'='a', 'â'='a', 'ã'='a', 'ä'='a', 'å'='a', 'æ'='a', 'ç'='c',
			'è'='e', 'é'='e', 'ê'='e', 'ë'='e', 'ì'='i', 'í'='i', 'î'='i', 'ï'='i', 'ð'='o', 'ñ'='n', 'ò'='o', 'ó'='o', 'ô'='o', 'õ'='o',
			'ö'='o', 'ø'='o', 'ù'='u', 'ú'='u', 'û'='u', 'ý'='y', 'ý'='y', 'þ'='b', 'ÿ'='y' )
	library(gsubfn)
	data$methodeprospection<-gsubfn(paste(names(unwanted_array),collapse='|'), unwanted_array,data$methodeprospection)
	return(data)
}

analyse_largeur_eau<-function(data){
	CVlameeau<-tapply(data$op_cs_largeurlameeau,data$st_id_bdmap,sd,na.rm=T)/tapply(data$op_cs_largeurlameeau,data$st_id_bdmap,mean,na.rm=T)
	#CVlitmin<-tapply(data$op_cs_largeurlitmineur,data$st_id_bdmap,sd,na.rm=T)/tapply(data$op_cs_largeurlitmineur,data$st_id_bdmap,mean,na.rm=T)
	CVlameeau<-data.frame(st_id_bdmap=names(CVlameeau),CVlameeau=CVlameeau)
	#CVlitmin<-data.frame(st_id_bdmap=names(CVlitmin),CVlitmin=CVlitmin)
	#data<-merge(data,CVlitmin,all.x=T)
	data<-merge(data,CVlameeau,all.x=T)
	#CVlameeaustrahler<-tapply(data$op_cs_largeurlameeau,data$st_id_bdmap|data$strahlermax,sd,na.rm=T)/tapply(data$op_cs_largeurlameeau,data$st_id_bdmap*data$strahlermax,mean,na.rm=T)
}

	
analyse_columns_deleted<-function(data){
	#...........................................................
	#  Calculating the percentage of NA values
	nas=apply(data,2,function(X)sum(is.na(X)))/nrow(data)
	nas=nas[nas>0]
	print(round(nas*100))
	#...........................................................
	# Deleting variables unnecessary (with NA)
	# A rajouter "op_largsdt","op_largprospdroit","op_largprospgauche"
	data=data[,!colnames(data)%in%c(
					"op_longprospdroit",
					"op_longprospgauche",
					"op_longsdt",
					"st_distancemer",
					"ta_code",
					"cs_heightp.1")]
	##We need the "op_nbrsondage" to calculate the ef_wetted_area for the EPA
	##but in fact the variable is non available.
}

analyse_time<-function(data){
	#...........................................................
	#Creating the variable month
	data$month<-as.numeric(substr(data$ob_starting_date,6,7))
	data$month<-as.numeric(data$month)
	#...........................................................
	#Creating the variable week
	data$week<-as.numeric(strftime(data$ob_starting_date, format="%U"))
	x11();plot(table(data$annee))
	x11();plot(table(data$month))
	return(data)
}


#Détermination de l'exutoire, facade maritime
exutoireERS<-function(data,rht){
	data$id_bv<-strtrim(data$chemin,6)
    data$id_bv<-gsub(".","",data$id_bv)
	data$id_bvverif<-data$id_bv%in%data$id_drain[data$noeudmer==1]
	data$id_bv[data$id_bvverif=="FALSE"]<-strtrim(data$chemin[data$id_bvverif=="FALSE"],5)
	data$id_bvverif2<-data$id_bv%in%data$id_drain[data$noeudmer==1]
	data$id_bv[data$id_bvverif2=="FALSE"]<-strtrim(data$chemin[data$id_bvverif2=="FALSE"],4)
	data$id_bvverif3<-data$id_bv%in%data$id_drain[data$noeudmer==1]
#Problème 676 valeur dont on connait pas le BV car chemin="rien
#pour ces tronçons ont affectera la facade correspondante à l'uga
	#load(file=paste(datawd,"/dataEDArht/rht_France",rapport,".RData",sep=""))
	ZONEGEO<-cbind(rht$id_drain[rht$noeudmer==1],rht$zonegeo[rht$noeudmer==1],rht$uga[rht$noeudmer==1])
	ZONEGEO<-data.frame(ZONEGEO)
	names(ZONEGEO)<-c("id_drain","zonegeo","uga")
	ZONEGEO$id_drain<-as.numeric(ZONEGEO$id_drain)
	
	ZONEGEOUGA<-data.frame(cbind(c("Golfe de Gascogne","Est","Bretagne","Mediterranee","Golfe de Gascogne","Golfe de Gascogne","Est","Est","Mediterranee","Manche"),
					c("Adour","Artois-Picardie","Bretagne","Corse","Garonne","Loire","Meuse","Rhin","Rhone-Mediterranee","Seine-Normandie")))
	names(ZONEGEOUGA)<-c("zonegeo","uga")
	
	data$facade<-rep(0,dim(data)[1])
	data$facade<-ZONEGEO[match(data$id_bv,ZONEGEO$id_drain),"zonegeo"]
	data$facade[data$id_bv=="rien"]<-ZONEGEOUGA[match(data$uga[data$id_bv=="rien"],ZONEGEOUGA$uga),"zonegeo"]
	return(data)
}

#ef_wetted_area =effort
analyse_density<-function(data){
	#...........................................................
	#Recodage des variables
	data$n150<-data$"150"
	data$n150_300<-data$"150_300"
	data$n300_450<-data$"300_450"
	data$n450_600<-data$"450_600"
	data$n600_750<-data$"600_750"
	data$n750<-data$">750"
    
	#...........................................................
	#Surfaces
	data<-data[data$methodeprospection!="traits",] # données saumon on en veut pas
	data<-data[data$methodeprospection!="partielle sur toute la largeur",]
	data<-data[data$methodeprospection!="placettes",]
	data<-data[data$methodeprospection!="facies",]
	#data<-data[!(data$methodeprospection=="autres"&data$moyenprospection=="En bateau"),]	# 146
	
	# je garde les ambiances qui ont été remplacées par les stratifiées par point
	data$ef_wetted_area[is.na(data$ef_wetted_area)]<-data$ef_fished_length[is.na(data$ef_wetted_area)]*data$op_cs_largeurlameeau[is.na(data$ef_wetted_area)]
	data[data$methodeprospection=="complete"&data$source=="rsa","methodeprospection"]="complete_ang"
	data[data$methodeprospection=="partielle sur berges","ef_wetted_area"]=data[data$methodeprospection=="partielle sur berges","ef_fished_length"]*4 #0,5m de la berge + 1,5m d'efficacité 2 rives
	#data[data$ef_fishingmethod==1611,"ef_wetted_area"]=data[data$ef_fishingmethod==1611,"ef_wetted_area"] # (Belliard et al., 2007) "Stratifiee par Points (grand milieu)"
	idx<-data$methodeprospection=="indice abondance anguille"	
	data[idx,"ef_wetted_area"]<-data$op_nbrsondage[idx]*12.5 # on suppose 1.5 efficacité des EPA
	

	idx<-data$methodeprospection=="EPA"&data$source=="rsa"
	data[idx,"ef_wetted_area"]<-data$op_nbrsondage[idx]*12.5 # on suppose 1.5 efficacité des EPA, je remplace les valeurs de surface existantes
	data[idx,"methodeprospection"]<-"EPArsa" # je crée une méthode séparée pour les inventaires anguilles : ils viennent sans surface et semblent différents
	data[idx,"ef_fishingmethod"]<-"9999" # je crée une méthode séparée pour les inventaires anguilles : ils viennent sans surface et semblent différents
	
	idx<-data$methodeprospection=="EPA"
	data[idx,"ef_wetted_area"]<-1250 # défaut 100 points pour les grands milieux comme je ne sais pas je met cette surface
	#...........................................................
	#Calcul des densités (#/100m²)
	
	nb<-data$totalnumber
	nb[nb==0]<-1 #to avoid division by zero
	NCSouN<-data$NCS #to calculate either from cs or without
	#perc_na_eff<-group_by(data,methodeprospection)%.%summarize(eff_moy=sum(is.na(ot_efficacite)/length(ot_efficacite)))
	#eff_moy<-group_by(data,methodeprospection)%.%summarize(eff_moy=mean(ot_efficacite,na.rm=TRUE))
	
	NCSouN[is.na(NCSouN)]<-data$totalnumber[is.na(NCSouN)]
		data$d_150=ifelse(data$ef_wetted_area==0,NA,(data$"150"/data$ef_wetted_area*100)*NCSouN/nb)
	data$d_150_300=ifelse(data$ef_wetted_area==0,NA,(data$"150_300"/data$ef_wetted_area*100)*NCSouN/nb)
	data$d_300_450=ifelse(data$ef_wetted_area==0,NA,(data$"300_450"/data$ef_wetted_area*100)*NCSouN/nb)
	data$d_450_600=ifelse(data$ef_wetted_area==0,NA,(data$"450_600"/data$ef_wetted_area*100)*NCSouN/nb)
	data$d_600_750=ifelse(data$ef_wetted_area==0,NA,(data$"600_750"/data$ef_wetted_area*100)*NCSouN/nb)
	data$d_750=ifelse(data$ef_wetted_area==0,NA,(data$">750"/data$ef_wetted_area*100)*NCSouN/nb)
	data$d=ifelse(data$ef_wetted_area==0,NA,NCSouN/data$ef_wetted_area*100)
	rm(nb)
    data<-data[,-match(c("150","150_300","300_450","450_600","600_750",">750"),colnames(data))]
	return(data)
}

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


#period_year<-c(1984:max(ers$annee))
#period_month<-c(4:11)
#fishingmethod<-"843"
#nbpas<-2
#seuil_wetted_area<-3000
#station_repeuplement<-c('04410033','04180035','04180047','04450013','04030012')
#moyen_prospection<-"A pied"
#objectif_peche<-c(865,864)

#...........................................................
# Choix des stations ou le transport des civelles a été effectué
#annee_transport=c(1997,1998,1998,1998,1999)
#station_repeuplement=c('04410033','04180035','04180047','04450013','04030012')
#summary(subset(ers_full,ers_full$st_id %in% station))  
analyse_extraction<-function(data,
		period_year,
		period_month,
		fishingmethod,
		nbpas,
		seuil_wetted_area,
		station_repeuplement,
		moyen_prospection,
		objectif_peche){
	data<-data[data$ef_fishingmethod%in%fishingmethod&
					data$ef_nbpas%in%nbpas&
					!is.na(data$ef_nbpas)&
					(data$annee%in%period_year)&
					(data$month%in%period_month)&
					#(!data$test_lotG=="FALSE"|is.na(data$test_lotG))&
					!is.na(data$ef_wetted_area)&
					data$ef_wetted_area<=seuil_wetted_area&
					!data$st_id %in% station_repeuplement&
					data$moyenprospection%in%moyen_prospection&
					#!data$op_cd_objectifpeche %in%objectif_peche&
					!is.na(data$cs_nbdams)
			&!is.na(data$cs_heightp)
			,]
	return(data)
}

#Déjà pris en compte dans effort (ef_wetted_area)
#data[data$methode_prospection=="complète","effort"]=data[data$methode_prospection=="complète","surface_station"]
#data[data$methode_prospection=="partielle sur berges","effort"]=data[data$methode_prospection=="partielle sur berges","longueur_station"]*2 #0,5m de la berge + 1,5m d'efficacité
#data[data$methode_prospection=="Stratifiée par Points (grand milieu)","effort"]=data[data$methode_prospection=="Stratifiée par Points (grand milieu)","surface_station"] # (Belliard et al., 2007)

#**********************************************************#
#     Extraction des données 2 : complète, partielle sur berges, stratifiée par points (grand milieu)  #
#   Dans main_RHT_Analyse2
#**********************************************************#
# Sélection des données avec
# méthode prospection = complete, partielle sur berges, stratifiée par points (op_cd_methodeprospection%in%c(843,845,1611)avec 2 passages (uniquement)
# annee>1983
# month = avril à novembre
# lotG = True
# ef_wetted_area connu
# ef_wetted_area <3000m
# sans les stations où il y a du transport
# moyen de prospection = "A pied" op_cd_moyenprospection=
# sans objectif de pêche = sauvetage ou recuperation/Transfert

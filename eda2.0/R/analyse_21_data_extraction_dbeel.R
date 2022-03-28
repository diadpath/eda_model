#Extraction des données ERS_full et ERS
# avec la function analyse_2_data_extraction_dbeel
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################




cat("launching analyse_2_data_extraction_dbeel")
Ndata<-dim(ers_full)[1]
ers_full$N<-rep(1,Ndata)

#Identifiant unique (sans trous dans la série des identifiants)
Num<-max(ers_full$ob_id)
for(i in 1:Ndata){
	Num[i]<-which(ers_full$ob_id[i]==ers_full$ob_id[!(duplicated(ers_full$ob_id))])
}
ers_full$Num<-Num

#Nombre de fois où le gid a été suivi sur la période d'étude
Suivi<-tapply(ers_full$N,ers_full$ob_id,sum)
Suivi<-data.frame(ob_id=names(Suivi),Suivi=Suivi)
ers_full<-merge(ers_full,Suivi,all.x=T)

CVlameeau<-tapply(ers_full$ef_fished_width,ers_full$ob_id,sd,na.rm=T)/tapply(ers_full$ef_fished_width,ers_full$ob_id,mean,na.rm=T)
CVlameeau<-data.frame(op_id=names(CVlameeau),CVlameeau=CVlameeau)
ers_full<-merge(ers_full,CVlameeau,all.x=T)

if (!is.null(ers_full$op_cs_largeurlameeau)){
CVlameeaustrahler<-tapply(ers_full$op_cs_largeurlameeau,ers_full$st_id|ers_full$strahlermax,sd,na.rm=T)/tapply(ers_full$op_cs_largeurlameeau,ers_full$st_id*ers_full$strahlermax,mean,na.rm=T)
}
#...........................................................
#  Calculating the percentage of NA values
nas=apply(ers_full,2,function(X)sum(is.na(X)))/nrow(ers_full)
nas=nas[nas>0]
round(nas*100)

ers_full<-ers_full[!is.na(ers_full$ob_starting_date),]
ers_full$annee<-as.numeric(strftime(as.POSIXlt(ers_full$ob_starting_date),format="%Y"))
#...........................................................
#Creating the variable month
ers_full$month<-strftime(as.POSIXlt(ers_full$ob_starting_date),format="%m")


# strftime(ers_full$ob_starting_date, format="%m")


#...........................................................
#Creating the variable week
ers_full$week<-as.numeric(strftime(as.POSIXlt(ers_full$ob_starting_date), format="%U"))

#...........................................................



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
remove_na_fromdam<-function(data){
	data$cs_nbdams[is.na(data$cs_nbdams)]<-0
	data$c_height[is.na(data$c_height)]<-0
	data$c_score[is.na(data$c_score)]<-0
	data$cs_score[is.na(data$cs_score)]<-0
	data$cs_height[is.na(data$cs_height)]<-0
	data$nbdams[is.na(data$nbdams)]<-0
	return(data)
}
ers_full<-remove_na_fromdam(ers_full)
ccm<-remove_na_fromdam(ccm)
# see in main_ccm_spain where further treatment on densities was enacted
ers_full<-ers_full[!is.na(ers_full$d),]
ers_full$d<-ers_full$d*100 # densities are given per 100 m²
ers<-ers_full






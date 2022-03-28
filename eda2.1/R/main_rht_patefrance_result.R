#
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand, Céline Jouanin
###############################################################################
# 384 ouvrages 100 supprimés de l'étude et 138 considérés comme pas bons 26 rajoutés
source("EDACCM/init.r")
library(RColorBrewer)
source("EDARHT/function_PATE.R")
# ci dessous chargment des données à partir des données sauvegardées dans BaseEdaRHTpate.R
#load(file=str_c(datawd,"/dataEDArht/baseEdaRHTpate.Rdata"))
## la table charge le Rdata avec le mauvais champs @table 
## je le change
#baseEdaRHTpate@table<-"pate_france"

Repartition<-select.list(c("EDA","Homogene"),title="Select the type of distribution",multiple=FALSE)

## chargement des données avec la nouvelle table
#baseEdaRHTpate<-loaddb(baseEdaRHTpate)# 3447 lines # 3287 sans les ouvrages fils
#save(baseEdaRHTpate,file=str_c(datawd,"/dataEDArht/baseEdaRHTpatefrance.Rdata"))
load((file=str_c(datawd,"/dataEDArht/baseEdaRHTpatefrance3.Rdata")))
nrow(baseEdaRHTpatefrance@data) # 114376

if(Repartition=="Homogene"){
ugacourt<-substr(baseEdaRHTpatefrance@data$uga,1,4)
tablelength<-round(tapply(baseEdaRHTpatefrance@data$length_km[!is.na(baseEdaRHTpatefrance@data$uga)],baseEdaRHTpatefrance@data$uga[!is.na(baseEdaRHTpatefrance@data$uga)],sum),2)
tablepred<-round(tapply(baseEdaRHTpatefrance@data$pred[!is.na(baseEdaRHTpatefrance@data$uga)],baseEdaRHTpatefrance@data$uga[!is.na(baseEdaRHTpatefrance@data$uga)],sum),2)
baseEdaRHTpatefrance@data$predinit<-baseEdaRHTpatefrance@data$pred
baseEdaRHTpatefrance@data$pred<-(baseEdaRHTpatefrance@data$length_km*tablepred[baseEdaRHTpatefrance@data$uga])/tablelength[baseEdaRHTpatefrance@data$uga]
}

baseEdaRHTpatefrance@data<-baseEdaRHTpatefrance@data[baseEdaRHTpatefrance@data$elev_mean<1000,]
nrow(baseEdaRHTpatefrance@data)# 109873
baseEdaRHTpatefrance@datapate<-baseEdaRHTpatefrance@datapate[baseEdaRHTpatefrance@datapate$id_drain%in%baseEdaRHTpatefrance@data$id_drain,]
nrow(baseEdaRHTpatefrance@datapate) #2776
#2776 sans les ouvrages fils et les ouvrages à plus de 1000m

# certains ouvrages ne sont pas projettés sur le rht
#object@datapate<-object@datapate[!(is.na(object@datapate$id_drain)),]
t1<-Sys.time()
baseEdaRHTpate<-upstream_segments(baseEdaRHTpate) # matrix upstream segments
print(Sys.time()-t1)  #1.19 hours

t1<-Sys.time()
baseEdaRHTpatefrance<-upstream_segments(baseEdaRHTpatefrance) # matrix upstream segments
print(Sys.time()-t1)  #1.23 hours


# modif = sans les ouvrages fils et les ouvrages à plus de 1000m 
baseEdaRHTpatefrance@traveled_segments<-baseEdaRHTpatefrance@traveled_segments[baseEdaRHTpatefrance@traveled_segments%in%baseEdaRHTpatefrance@data$id_drain]

#save(baseEdaRHTpate,file=str_c(datawd,"/dataEDArht/baseEdaRHTpatefrance2.Rdata"))
# réintégration des données de mortalité
#load(file=str_c(datawd,"/dataEDArht/baseEdaRHTpatefinal.Rdata"))
#datapateold<-baseEdaRHTpate@datapate
#load(file=str_c(datawd,"/dataEDArht/baseEdaRHTpatefrance2.Rdata"))
## ci dessous tous les ouvrages identifiés dans pate bassins versants ne sont pas dans le ROE projettés, y a des NA
##sum(is.na(ma)) # 26
#mean(datapateold$mortalite) # 0.11
#median(datapateold$mortalite) # 0.06
# j'applique la même mortalité pour tous les ouvrages
#baseEdaRHTpate@datapate$mortalite<-0.06

#TODO Ne prendre que les segments inférieurs à 1000m d'altitude (voir rapport PGA)

t1<-Sys.time()
baseEdaRHTpatefrance<-segment_mortality(baseEdaRHTpatefrance,0.06)
print(Sys.time()-t1)  #6.3
save(baseEdaRHTpatefrance,file=str_c(datawd,"/dataEDArht/baseEdaRHTpatefrance4.Rdata"))
load(file=str_c(datawd,"/dataEDArht/baseEdaRHTpatefrance4.Rdata"))
nrow(baseEdaRHTpatefrance@datapate)
baseEdaRHTpatefrance@datapate$uga<-baseEdaRHTpatefrance@data$uga[match(baseEdaRHTpatefrance@datapate$id_drain,baseEdaRHTpatefrance@data$id_drain)]
nrow(baseEdaRHTpatefrance@datapate)
#baseEdaRHTpatefrance<-new("BaseEdaRHTpatefrance",
#		baseODBC="baseODBCrht",
#		schema="rht",
#		table="pate_france",
#		prkey="id_drain",
#		zonegeo="France",
#		joinschema="rht",
#		jointable="rhtvs2_roev2_nbdams",
#		traveled_segments=vector())
#baseEdaRHTpatefrance@datapate<-object@datapate
#baseEdaRHTpatefrance@data<-object@data
#baseEdaRHTpatefrance@rhtmortalities<-object@rhtmortalities
#baseEdaRHTpatefrance@traveled_segments<-object@traveled_segments
#baseEdaRHTpatefrance@datadam <-object@datadam

mort_per_seg<-100*round(1-mean(baseEdaRHTpatefrance@data$survie_finale_par_segment,na.rm=TRUE),3)
morttot<-round(sum(baseEdaRHTpatefrance@data$mortalite_totale))
prodtot<-round(sum(baseEdaRHTpatefrance@data$pred))
ugacourt<-substr(baseEdaRHTpatefrance@data$uga,1,4)
mortuga<-tapply(baseEdaRHTpatefrance@data$mortalite_totale,ugacourt,function(X) round(sum(X)))
produga<-tapply(baseEdaRHTpatefrance@data$pred,ugacourt,function(X) round(sum(X)))
mort_per_seg<-round(1-mean(baseEdaRHTpatefrance@data$survie_finale_par_segment,na.rm=TRUE),2)
mort_per_seg_uga<-tapply(baseEdaRHTpatefrance@data$survie_finale_par_segment,
		ugacourt,
		function(X) 100*round(1-mean(X, na.rm=T),3))
seg_amont<-baseEdaRHTpatefrance@data$id_drain%in%baseEdaRHTpatefrance@traveled_segments 
prodam<-sum(baseEdaRHTpatefrance@data[seg_amont,"pred"])
prodav<-prodtot-prodam
pprodav<-prodav/prodtot   #% ang aval de la première turbine france (EDA:80.9)
prodamuga<-tapply(baseEdaRHTpatefrance@data[seg_amont,"pred"],ugacourt[seg_amont],function(X) round(sum(X)))
prodavuga<-produga-prodamuga
pprodavuga<-prodavuga/produga

save(baseEdaRHTpatefrance,file=str_c(datawd,"/dataEDArht/baseEdaRHTpatefrance3.Rdata"))
#load(str_c(datawd,"/dataEDArht/baseEdaRHTpatefrance3.Rdata"))
x11();map(baseEdaRHTpatefrance,bv="Fra",id_roe=NULL) # plante

# passage à la classe BaseEdaRHTpatefrance : je suis obligé de modifier certaines méthodes, mais pas toutes....
#baseEdaRHTpatefrance<-new("BaseEdaRHTpatefrance",
#		baseODBC="baseODBCrht",
#		schema="rht",
#		table="pate_france",
#		prkey="id_drain",
#		zonegeo="France",
#		joinschema="rht",
#		jointable="rhtvs2_roev2_nbdams",
#		traveled_segments=vector())
#baseEdaRHTpatefrance@data<-baseEdaRHTpate@data
#baseEdaRHTpatefrance@datadam<-baseEdaRHTpate@datadam
#baseEdaRHTpatefrance@rhtmortalities<-data.frame()
#baseEdaRHTpatefrance@datapate<-baseEdaRHTpate@datapate
#baseEdaRHTpatefrance@traveled_segments<-baseEdaRHTpate@traveled_segments
#save(baseEdaRHTpatefrance,file=str_c(datawd,"/dataEDArht/baseEdaRHTpatefrance4.Rdata"))

model_mod<-new("BaseEda",
		baseODBC="baseODBCrht",
		schema="rht",
		table="model_mod",
		prkey="mod_id")


# rht.model_mod table de description des modèles
resultmodel<-new("BaseEda",
		baseODBC="baseODBCrht",
		schema="rht",
		table="resultmodel",
		prkey="res_id")
#..................................................#
# ECRITURE DES MORTALITES EN NOMBRE PAR SEGMENTS
#..................................................#
#model_mod<-loaddb(model_mod)
# Pour insérer les données attention de rajouter "'"
#11/04/2012  tous les id_drain y compris ceux >=1000m (cedric)  model 28
#04/05/2012 id-drain <1000m model 30
model_mod@data<-data.frame("mod_name"="'mortalite aux ouvrages altitude<1000m'",
		"mod_date"="'04/05/2012'",
		"mod_description"="'Test mortalité aux ouvrages médiane =0.06'",
		"mod_location"="'France'",
		"mod_formula"="''")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location","mod_formula")
insert_into(model_mod,rescolumns) # 28


# vérifier l'identifiant ici 28
rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(baseEdaRHTpatefrance@data[,c("id_drain","mortalite_totale")],"res_mod_id"=30)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns,display=TRUE)


#..................................................#
# ECRITURE DES SURVIES
#..................................................#
#11/04/2012  tous les id_drain y compris ceux >=1000m (cedric)  model 29
#04/05/2012 id-drain <1000m model 31
model_mod@data<-data.frame("mod_name"="'Survies par segments altitude<1000m'",
		"mod_date"="'11/04/2012'",
		"mod_description"="'Test survies par segments pour une mortalite mediane de =0.06'",
		"mod_location"="'France'",
		"mod_formula"="''")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location","mod_formula")
insert_into(model_mod,rescolumns) # 29



# vérifier l'identifiant ici 29
rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(baseEdaRHTpatefrance@data[,c("id_drain","survie_finale_par_segment")],"res_mod_id"=31)
resultmodel@data$survie_finale_par_segment[is.na(resultmodel@data$survie_finale_par_segment)]<-1
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns,display=TRUE)

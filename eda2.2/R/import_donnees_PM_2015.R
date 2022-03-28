# import_donnees_PM_2015.R
# script d'import et traitement des données supplémentaires anguilles au niveau national
# ecriture des données déjà dans le serveur
# Sauvegarde initiale des données
# ##############################################
# E:\base>pg_dump -U postgres -h w3.eptb-vilaine.fr -f "eda_rsa.sql" --schema rsa --verbose eda2.1
###################################################
# Author: cedric.briand
###############################################################################

obj<-ls(all=TRUE)
obj<-obj[!obj%in%c("passworddistant","passwordlocal")]

rm(list=obj) # nettoyage complet sauf passwords
getUsername <- function(){
  name <- Sys.info()[["user"]]
  return(name)
}

if(getUsername() == 'cedric.briand') setwd("C:/workspace/EDA/")
rivernetwork<-"RHT"
source("EDACCM/init.r")
graphics.off() 
require(sqldf)
require(RPostgreSQL)
require(stacomirtools)
require(stringr)
require('Hmisc')
require(graphics)
library(RColorBrewer)
require(ggplot2)
require(tidyverse)
require(purrrlyr)
require(Hmisc)
require(stargazer)
require(data.table)
options(warn=-1)
options(sqldf.RPostgreSQL.user = "postgres", 
	sqldf.RPostgreSQL.password = passwordlocal,
	sqldf.RPostgreSQL.dbname = "eda2.2",
	sqldf.RPostgreSQL.host = "localhost",#  1.100.1.6
	sqldf.RPostgreSQL.port = 5432)
t<-tryCatch(sqldf("select gid from rht.rhtvs2 limit 1"),error=function(e) e)
is_simple_error <- function(x) inherits(x, "simpleError")
if (is_simple_error(t)) stop("distant call using w3.eptb-vilaine.fr failed, check connection to the database")


baseODBCccm[1]<-"eda2"
baseODBC[1]<-"ouvragelb"
baseODBCdbeel[1]<-"dbeel"
baseODBCrht[1]<-"eda2rht"

setwd("C:/workspace/EDA/rapport2.2.1")
ddatawd<-"C:/workspace/EDAdata/rapport2.2.1/data/"
imgwd<-"C:/workspace/EDAdata/rapport2.2.1/images/"
edawd="C:/workspace/EDA/"
wd<-getwd()
########################
# ATTENTION FICHIERS SUR DD EXTERNE
##########################


# choix de la version à charger
rapport<-"2018" #"2012" "2015" "2009" données céline
secteur<-"France"
sourcedatawd <- "F:/IAV/eda/peche_anguille_pm/"
sourcedatawd <- "F:/IAV/eda/peche_anguille_pm_2015/"
# pour les données tardives relancer le script avec
sourcedatawd <- "E:/IAV/eda/peche_anguille_pm_2015/donnees_tardives/"
# en cours de script in manquait des stations de basse normandie envoyées par PM
sourcedatawd <- "E:/IAV/eda/peche_anguille_pm_2015/donnees_suplBN/"
sourcedatawd <- "F:/IAV/eda/peche_anguille_pm_2015/gdl_final/"
lf<-list.files(path=sourcedatawd,recursive=TRUE,include.dirs= FALSE,no..=TRUE)


lf <- lf[!grepl("/",lf)] # retire les sous repertoires
#####################################"
# STATIONS
#######################################
# liste des fichiers station
lfsta <- lf[grepl("Station",lf)]
# passe de vector a tibble
lfsta <- tibble(lfsta)
# fonction pour rectifier les tableaux
rectify_colnames<-function(data,dataname,mycolnames=c("sta_id",
		"sta_cod",
		"sta_lib",
		"sta_x93",
		"sta_y93")){
  colnames(data)<-mycolnames # rectifie les colonnes
  loc<-gsub("station_","",dataname) # récupère le préfixe de sta_id
  data[,"sta_zone"]<-loc # remplit la zone
  data <- data[!is.na(data$sta_x93),]
  data$sta_cod <- as.character(data$sta_cod)
  return(data) 
}
# par ligne, on récupère le nom, on importe un dataframe dans chaque ligne
sta_per_row<-lfsta %>% by_row(..f=function(this_row){readr::read_delim(paste0(sourcedatawd,as.character(this_row)),delim=";",locale=locale("fr",encoding="WINDOWS-1252"))
    }) %>% rename(data=.out)
# récupération du nom à inserer dans une des colonnes et application de la
# fonction rectify column.
sta_per_row_rectified<- sta_per_row  %>% by_row(..f=function(this_row){
          #browser()
          noms<-gsub("Station","",this_row[1])
          noms<-gsub(".csv","",noms)
          noms<-gsub("_RSA","",noms)
          noms<-gsub("_IAA","",noms)
          noms<-gsub("_PSA","",noms)
          noms<-gsub("-","",noms)
          noms<-gsub("_","",noms)
          noms<-tolower(noms)
          rectify_colnames(data=unnest(this_row[2]),noms)})%>%
    rename(rectified_data=.out)
# On colle toutes les lignes des tableaux contenus dans la troisième colonne 
# 
station <- bind_rows(unnest(sta_per_row_rectified[,"rectified_data"]))

station<-station[!is.na(station$sta_id),c(1:6)]
str(station)# 630 stations # 54 pour les données tardives  # 34 BN
length(unique(station$sta_cod)) # 630
station$sta_id
#######################
# vérification par rapport aux données en base
######################
stab <- sqldf("select * from rsa.station")
sum(station$sta_cod%in%stab$sta_code) # 0

merge(stab,station,by=c("sta_id","sta_zone")) #  0 lignes
station$sta_cod[duplicated(station$sta_cod)] # "0

sqldf("insert into rsa.station select * from station")
sqldf("select count (*) from rsa.station") # 1467 # 1504
sqldf("update rsa.station set geom=ST_GeomFromText('POINT('||sta_x93||' '||sta_y93||')',2154) where geom is null");
sqldf("update rsa.station set sta_code=sta_zone||'_'||sta_id;")
################################
# Opération
################################

lfo<-lf[grep('Opera',lf)]
loc<-tolower(gsub("RSA","",gsub("PSA","",gsub("-","",gsub(".csv","",gsub("Operation_","",lfo))))))
operation<-list()

for (i in 1:length(lfo)){  operation[[i]]<-readr::read_delim(str_c(sourcedatawd,lfo[i]),delim=";")
}
rectify_colnames<-function(datalist,mycolnames=c( "op_id","op_cod","op_sta_id","op_date","op_typ")){
  for (i in 1:length(datalist)){
	data<-datalist[[i]]
	if ("N_sta"%in%colnames(data))	data<-data[,-match("N_sta",colnames(data))]
	colnames(data)<-mycolnames 
	data[,"op_zone"]<-loc[i] # remplit la zone
	data<-data[!is.na(data$op_id),]
	datalist[[i]]<-data # retour à l'envoyeur
  }
  return(datalist)
}
operation<-rectify_colnames(operation)
lapply(operation,ncol)
operation<-reshape::merge_all(operation)
operation<-operation[order(operation$op_zone,operation$op_id),]
nrow(operation) # 1136
operation$op_date[nchar(operation$op_date)==4] <- str_c("01/01/", operation$op_date[nchar(operation$op_date) == 4]) # DATE MISE AU PREMIER JANVIER
operation$op_date<-as.Date(strptime(operation$op_date,format="%d/%m/%Y"))
duplicated(operation$op_code)


sqldf("insert into rsa.operation select * from operation")
# correction de deux stations bretonnes
# nrow(operation) OK
################################
# Opération filles Opération_INV
################################
lfoi<-lf[grep('Op-INV',lf)]
# lfoi <- c("Op-INV_RSA-GDL.csv","Op-INV_RSA-VIL.csv")
# lfoi <- "Op-INV_RSA-LCV-MP.csv"
loc<-tolower(gsub("RSA","",gsub("PSA","",gsub("-","",gsub(".csv","",gsub("Op-INV_","",lfoi))))))
op_inv<-list()
for (i in 1:length(lfoi)){
  op_inv[[i]]<-read.table(str_c(sourcedatawd,lfoi[i]),sep=";",header=T)
}
rectify_colnames<-function(datalist,mycolnames=c("inv_id",
		"inv_op_id",
		"inv_long",
		"inv_larg",
		"inv_npas",
		"inv_p1",
		"inv_p2",
		"inv_p3")){
  for (i in 1:length(datalist)){
	data<-datalist[[i]]
	colnames(data)<-mycolnames 
	data[,"inv_zone"]<-loc[i] # remplit la zone
	data<-data[!is.na(data$inv_op_id),]
	datalist[[i]]<-data # retour à l'envoyeur
  }
  return(datalist)
}
op_inv<-rectify_colnames(op_inv)
op_inv<-reshape::merge_all(op_inv)
op_inv[op_inv==-9]<-NA
nrow(op_inv) # 163

op_inv_ex<-sqldf("select * from rsa.op_inv ")
# lesquels sont dans les deux
common_op_inv<-inner_join(op_inv,op_inv_ex,by=c("inv_id","inv_zone"))
anti_join_op_inv<-anti_join(op_inv,common_op_inv,by=c("inv_id","inv_zone"))
sqldf("insert into rsa.op_inv select * from anti_join_op_inv")

sqldf("insert into rsa.op_inv select * from op_inv")
#
################################
# Opération filles Opération_IAA
################################
lfop_iaa<-lf[grep('Op-IAA',lf)]
lfop_iaa<-lf[grep('Op_IAA',lf)] # pour la Loire oubliée
loc<-tolower(gsub("RSA","",gsub("PSA","",gsub("-","",gsub(".csv","",gsub("Op-IAA_","",lfop_iaa))))))
op_iaa<-list()
for (i in 1:length(lfop_iaa)){
  op_iaa[[i]]<-read.table(str_c(sourcedatawd,lfop_iaa[i]),sep=";",header=T)
}
rectify_colnames<-function(datalist,mycolnames=colnames(op_iaa[[1]])){
  for (i in 1:length(datalist)){
	data<-datalist[[i]]
	colnames(data)<-mycolnames 
	data[,"iaa_zone"]<-loc[i] # remplit la zone
	data<-data[!is.na(data$iaa_id),]
	datalist[[i]]<-data # retour à l'envoyeur
  }
  return(datalist)
}
op_iaa<-rectify_colnames(op_iaa)
lapply(op_iaa,ncol)
op_iaa<-reshape::merge_all(op_iaa)
op_iaa$iaa_vue[op_iaa$iaa_vue==-9]<-NA
nrow(op_iaa) # 553 # 308 (suppl 2015)v# 279 LOGRAMI

op_iaa_ex<-sqldf("select * from rsa.op_iaa ")
# lesquels sont dans les deux
common_op_iaa<-inner_join(op_iaa,op_iaa_ex,by=c("iaa_id","iaa_zone"))
anti_join_op_iaa<-anti_join(op_iaa,common_op_iaa,by=c("iaa_id","iaa_zone"))
# LOIRE anti_join_op_iaa$iaa_zone<-'lcvlogrami'
sqldf("insert into rsa.op_iaa select * from anti_join_op_iaa")



sqldf("insert into rsa.op_iaa select * from op_iaa")


################################
# Opération filles Op-EPAB (rien en 2015)
################################
lfop_epab<-lf[grep('Op-EPAB',lf)]
loc<-tolower(gsub("RSA","",gsub("PSA","",gsub("-","",gsub(".csv","",gsub("Op-EPAB_","",lfop_epab))))))
op_epab<-list()
for (i in 1:length(lfop_epab)){
  op_epab[[i]]<-readr::read_delim(str_c(sourcedatawd,lfop_epab[i]),delim=";")
}
rectify_colnames<-function(datalist,mycolnames=c("epab_id","epab_op","epab_npnt","epab_ang","epab_vue") ){
  for (i in 1:length(datalist)){
    #browser()
	data<-datalist[[i]]
    data <- data[,!grepl("X",colnames(data))]
	colnames(data)<-mycolnames 
	data[,"epab_zone"]<-loc[i] # remplit la zone
	data<-data[!is.na(data$epab_id),]
	datalist[[i]]<-data # retour à l'envoyeur
  }
  return(datalist)
}

op_epab<-rectify_colnames(op_epab)
op_epab<-reshape::merge_all(op_epab)
op_epab$epab_vue[op_epab$epab_vue=="-9"]<-NA
op_epab$epab_vue[op_epab$epab_vue=="nr"]<-NA
op_epab$epab_vue<-as.numeric(op_epab$epab_vue)
nrow(op_epab) # 92

op_epab_ex<-sqldf("select * from rsa.op_epab ")
# lesquels sont dans les deux
common_op_epab<-inner_join(op_epab,op_epab_ex,by=c("epab_id","epab_zone"))
anti_join_op_epab<-anti_join(op_epab,common_op_epab,by=c("epab_id","epab_zone"))
sqldf("insert into 		 select * from anti_join_op_epab")


sqldf("insert into rsa.op_epab select * from op_epab")

################################
# Opération filles Op-EPAP (rien en 2015) (sauf données suppl)
################################
lfop_epap<-lf[grep('Op-EPAP',lf)]
loc<-tolower(gsub("RSA","",gsub("PSA","",gsub("-","",gsub(".csv","",gsub("Op-EPAP_","",lfop_epap))))))
op_epap<-list()
for (i in 1:length(lfop_epap)){
  op_epap[[i]]<-readr::read_delim(str_c(sourcedatawd,lfop_epap[i]),delim=";")
}
rectify_colnames<-function(datalist,mycolnames=c("epap_id","epap_op_id","epap_npnt","epap_ang","epap_vue")){
  for (i in 1:length(datalist)){
    #browser()
	data<-datalist[[i]]
    data <- data[,!grepl("X",colnames(data))]
	colnames(data)<-mycolnames 
	data[,"epap_zone"]<-loc[i] # remplit la zone
	data<-data[!is.na(data$epap_id),]
	datalist[[i]]<-data # retour à l'envoyeur
  }
  return(datalist)
}
op_epap<-rectify_colnames(op_epap)
op_epap<-reshape::merge_all(op_epap)
op_epap$epap_vue[op_epap$epap_vue==-9]<-NA

nrow(op_epap) # 22 #2 (suppl 2015)


op_epap_ex<-sqldf("select * from rsa.op_epap where epap_zone='gdl'")
# lesquels sont dans les deux
common_op_epap<-inner_join(op_epap,op_epap_ex,by=c("epap_id","epap_zone"))
anti_join_op_epap<-anti_join(op_epap,common_op_epap,by=c("epap_id","epap_zone"))
sqldf("insert into rsa.op_epap select * from anti_join_op_epap")

sqldf("insert into rsa.op_epap select * from op_epap")

################################
# Opération filles Op-PCBGP (rien en 2015)
################################
lfop_pcbgp<-lf[grep('Op-PCBGP',lf)]
loc<-tolower(gsub("RSA","",gsub("PSA","",gsub("-","",gsub(".csv","",gsub("Op-PCBGP_","",lfop_pcbgp))))))
op_pcbgp<-list()
for (i in 1:length(lfop_pcbgp)){
  op_pcbgp[[i]]<-readr::read_delim(str_c(sourcedatawd,lfop_pcbgp[i]),delim=";")
}
rectify_colnames<-function(datalist,mycolnames=colnames(op_pcbgp[[1]])){
  for (i in 1:length(datalist)){
	data<-datalist[[i]]
    data <- data[,!grepl("X",colnames(data))]
	colnames(data)<-mycolnames 
	data[,"pcbgp_zone"]<-loc[i] # remplit la zone
	data<-data[!is.na(data$pcbgp_id),]
	datalist[[i]]<-data # retour à l'envoyeur
  }
  return(datalist)
}
op_pcbgp<-rectify_colnames(op_pcbgp)
op_pcbgp<-reshape::merge_all(op_pcbgp)
op_pcbgp[op_pcbgp==-9]<-NA

nrow(op_pcbgp) # 8 OK

op_pcbgp_ex<-sqldf("select * from rsa.op_pcbgp ")
# lesquels sont dans les deux
common_op_pcbgp<-inner_join(op_pcbgp,op_pcbgp_ex,by=c("pcbgp_id","pcbgp_zone"))
anti_join_op_pcbgp<-anti_join(op_pcbgp,common_op_pcbgp,by=c("pcbgp_id","pcbgp_zone"))
sqldf("insert into rsa.op_pcbgp select * from anti_join_op_pcbgp")

sqldf("insert into rsa.op_pcbgp select * from op_pcbgp")

################################
# Opération filles Op-PCBGB
################################
lfop_pcbgb<-lf[grep('Op-PCBGB',lf)]
loc<-tolower(gsub("RSA","",gsub("PSA","",gsub("-","",gsub(".csv","",gsub("Op-PCBGB_","",lfop_pcbgb))))))
op_pcbgb<-list()
for (i in 1:length(lfop_pcbgb)){
  op_pcbgb[[i]]<-readr::read_delim(str_c(sourcedatawd,lfop_pcbgb[i]),delim=";")
}
rectify_colnames<-function(datalist,mycolnames=colnames(op_pcbgb[[1]])){
  for (i in 1:length(datalist)){
	data<-datalist[[i]]
    data <- data[,!grepl("X",colnames(data))]
	colnames(data)<-mycolnames 
	data[,"pcbgb_zone"]<-loc[i] # remplit la zone
	data<-data[!is.na(data$pcbgb_id),]
	datalist[[i]]<-data # retour à l'envoyeur
  }
  return(datalist)
}
op_pcbgb<-rectify_colnames(op_pcbgb)
op_pcbgb<-reshape::merge_all(op_pcbgb)
op_pcbgb[op_pcbgb==-9]<-NA

nrow(op_pcbgb) # 27

op_pcbgb_ex<-sqldf("select * from rsa.op_pcbgb ")
# lesquels sont dans les deux
common_op_pcbgb<-inner_join(op_pcbgb,op_pcbgb_ex,by=c("pcbgb_id","pcbgb_zone"))
anti_join_op_pcbgb<-anti_join(op_pcbgb,common_op_pcbgb,by=c("pcbgb_id","pcbgb_zone"))
sqldf("insert into rsa.op_pcbgb select * from anti_join_op_pcbgb")
sqldf("insert into rsa.op_pcbgb select * from op_pcbgb")

################################
# Anguilles
################################
lfanguille<-lf[grep('Anguille',lf)]
# lfanguille <- c( "Anguille_RSA-VIL.csv","Anguille_PSA-BN.csv")
loc<-tolower(gsub("IAA","",(gsub("RSA","",gsub("PSA","",gsub("-","",gsub(".csv","",gsub("Anguille_","",lfanguille))))))))
anguille<-list()
for (i in 1:length(lfanguille)){
  anguille[[i]]<-readr::read_delim(str_c(sourcedatawd,lfanguille[i]),delim=";")
}
rectify_colnames<-function(datalist,mycolnames=colnames(anguille[[1]])){
  for (i in 1:length(datalist)){
	data<-datalist[[i]]
	colnames(data)<-mycolnames 
	data[,"ang_zone"]<-loc[i] # remplit la zone
	data<-data[!is.na(data$ang_id),]
	datalist[[i]]<-data # retour à l'envoyeur
  }
  return(datalist)
}
anguille<-rectify_colnames(anguille)
#lapply(anguille,function(X)ncol(X))
anguille<-reshape::merge_all(anguille)
anguille<-anguille[order(anguille$ang_zone,anguille$ang_id),]
anguille[anguille==-9]<-NA
anguille[anguille=="nr"]<-NA
anguille$ang_pds<-as.numeric(anguille$ang_pds)
nrow(anguille) # 40982
tapply(anguille$ang_id,anguille$ang_zone,function(X) length(X))
#bn  rmc 
#8983  128

head(old_ang)
setDT(old_ang)
old_ang[ang_zone=="vil",][order(ang_zone),]
setDT(anguille)
anguille[ang_zone=="vil",][order(ang_zone),]

ang_ex<-sqldf("select * from rsa.anguille_ang ")
# lesquels sont dans les deux
common_ang<-inner_join(anguille,ang_ex,by=c("ang_id","ang_zone"))
anti_join_ang<-anti_join(anguille,common_ang,by=c("ang_id","ang_zone"))
sqldf("insert into rsa.anguille_ang select * from anti_join_ang")
sqldf("insert into rsa.anguille_ang select * from op_ang")

sqldf("insert into rsa.anguille_ang select * from anguille")



# TABLE DE JOINTURE

sqldf("
		DROP TABLE IF EXISTS rsa.rsa_rht;
		CREATE TABLE rsa.rsa_rht as (
		SELECT distinct on (sta_code) sta_code, id_drain, min(distance) as distance, geom FROM (
		SELECT sta_code, id_drain ,CAST(distance(r.the_geom, st_transform(geom,3035)) as  decimal(15,1)) as distance,st_transform(geom,3035) as geom
		FROM rsa.station As s
		INNER JOIN  rht.rhtvs2 r ON ST_DWithin(r.the_geom, st_transform(geom,3035),300)
		WHERE s.geom IS NOT NULL
		ORDER BY sta_code) AS sub 
		GROUP BY sta_code, distance,id_drain, geom
		);--12381
		alter table rsa.rsa_rht add column id serial;
		-- mise à jour de la table geometry_columns
		/*
		INSERT INTO geometry_columns(f_table_catalog, f_table_schema, f_table_name, f_geometry_column, coord_dimension, srid, \"type\")
		SELECT '', 'rsa', 'rsa_rht', 'the_geom', ST_CoordDim(geom), ST_SRID(geom), GeometryType(geom)
		FROM rsa.rsa_rht LIMIT 1;
		*/
		-- creation d'index, clé primaire, et constraintes qui vont bien
		alter table rsa.rsa_rht add CONSTRAINT enforce_dims_geom CHECK (ndims(geom) = 2);
		alter table rsa.rsa_rht add  CONSTRAINT enforce_geotype_geom CHECK (geometrytype(geom) = 'POINT'::text OR geom IS NULL);
		alter table rsa.rsa_rht add  CONSTRAINT enforce_srid_geom CHECK (srid(geom) = 3035);
		alter table rsa.rsa_rht ADD CONSTRAINT pk_id PRIMARY KEY(id);
		CREATE INDEX indexrsa_rht ON rsa.rsa_rht
		USING GIST ( geom GIST_GEOMETRY_OPS );
		")

sqldf("
		DROP VIEW IF EXISTS rsa.view_electrofishing;
		CREATE OR REPLACE VIEW rsa.view_electrofishing AS 
		WITH subope AS (
		(        (        (        (         SELECT op_inv.inv_op_id AS op_id, op_inv.inv_zone AS op_zone, op_inv.inv_long AS op_longueur, op_inv.inv_larg AS op_cs_largeurlameeau, op_inv.inv_npas AS op_nbrpassage, op_inv.inv_p1 AS nbp1, op_inv.inv_p2 AS nbp2, op_inv.inv_p3 AS nbp3, COALESCE(op_inv.inv_p1, 0) + COALESCE(op_inv.inv_p2, 0) + COALESCE(op_inv.inv_p3, 0) AS totalnumber, NULL::integer AS vue, NULL::integer AS op_nbrsondage
		FROM rsa.op_inv
		UNION 
		SELECT op_epab.epab_op_id AS op_id, op_epab.epab_zone AS op_zone, NULL::numeric AS op_longueur, NULL::numeric AS op_cs_largeurlameeau, NULL::integer AS op_nbrpassage, op_epab.epab_ang AS nbp1, NULL::integer AS nbp2, NULL::integer AS nbp3, op_epab.epab_ang AS totalnumber, op_epab.epab_vue AS vue, op_epab.epab_npnt AS op_nbrsondage
		FROM rsa.op_epab)
		UNION 
		SELECT op_epap.epap_op_id AS op_id, op_epap.epap_zone AS op_zone, NULL::numeric AS op_longueur, NULL::numeric AS op_cs_largeurlameeau, NULL::integer AS op_nbrpassage,  op_epap.epap_ang AS nbp1, NULL::integer AS nbp2, NULL::integer AS nbp3, op_epap.epap_ang AS totalnumber, op_epap.epap_vue AS vue, op_epap.epap_npnt AS op_nbrsondage
		FROM rsa.op_epap)
		UNION 
		SELECT op_pcbgb.pcbgb_op_id AS op_id, op_pcbgb.pcbgb_zone AS op_zone, op_pcbgb.pcbgb_long AS op_longueur, op_pcbgb.pcbgb_larg AS op_cs_largeurlameeau, op_pcbgb.pcbgb_npas AS op_nbrpassage, op_pcbgb.pcbgb_p1 AS nbp1, op_pcbgb.pcbgb_p2 AS nbp2, op_pcbgb.pcbgb_p3 AS nbp3, COALESCE(op_pcbgb.pcbgb_p1, 0) + COALESCE(op_pcbgb.pcbgb_p2, 0) + COALESCE(op_pcbgb.pcbgb_p3, 0) AS totalnumber, NULL::integer AS vue, NULL::integer AS op_nbrsondage
		FROM rsa.op_pcbgb)
		UNION 
		SELECT op_pcbgp.pcbgp_op_id AS op_id, op_pcbgp.pcbgp_zone AS op_zone, op_pcbgp.pcbgp_long AS op_longueur, op_pcbgp.pcbgp_larg AS op_cs_largeurlameeau, op_pcbgp.pcbgp_npas AS op_nbrpassage, op_pcbgp.pcbgp_p1 AS nbp1, op_pcbgp.pcbgp_p2 AS nbp2, op_pcbgp.pcbgp_p3 AS nbp3, COALESCE(op_pcbgp.pcbgp_p1, 0) + COALESCE(op_pcbgp.pcbgp_p2, 0) + COALESCE(op_pcbgp.pcbgp_p3, 0) AS totalnumber, NULL::integer AS vue, NULL::integer AS op_nbrsondage
		FROM rsa.op_pcbgp)
		UNION 
		SELECT op_iaa.iaa_op_id AS op_id, op_iaa.iaa_zone AS op_zone, NULL::numeric AS op_longueur, NULL::numeric AS op_cs_largeurlameeau, 1 AS op_nbrpassage, op_iaa.iaa_ang AS nbp1, NULL::integer AS nbp2, NULL::integer AS nbp3, op_iaa.iaa_ang AS totalnumber, op_iaa.iaa_vue AS vue, op_iaa.iaa_npnt AS op_nbrsondage
		FROM rsa.op_iaa
		)
		SELECT station.sta_id, 
		operation.op_id,
		station.sta_lib, 
		station.sta_zone, 
		st_x(st_transform(station.geom, 3035)) AS sta_x, 
		st_y(st_transform(station.geom, 3035)) AS sta_y, 
		date_part('year'::text, operation.op_date) AS annee, 
		operation.op_date AS ope_datedebut, 
		CASE
		WHEN operation.op_typ::text = 'epap'::text THEN 'EPA'::text
		WHEN operation.op_typ::text = 'epab'::text THEN 'EPA'::text
		WHEN operation.op_typ::text = 'iaa'::text THEN 'indice abondance anguille'::text
		WHEN operation.op_typ::text = 'inv'::text THEN 'complète'::text
		WHEN operation.op_typ::text = 'pcbgb'::text THEN 'partielle sur berges'::text
		WHEN operation.op_typ::text = 'pcbgp'::text THEN 'partielle sur berges'::text
		ELSE NULL::text
		END AS methodeprospection, 
		CASE
		WHEN operation.op_typ::text = 'epap'::text THEN 'A pied'::text
		WHEN operation.op_typ::text = 'epab'::text THEN 'En bateau'::text
		WHEN operation.op_typ::text = 'iaa'::text THEN 'A pied'::text
		WHEN operation.op_typ::text = 'inv'::text THEN 'A pied'::text
		WHEN operation.op_typ::text = 'pcbgb'::text THEN 'En bateau'::text
		WHEN operation.op_typ::text = 'pcbgp'::text THEN 'A pied'::text
		ELSE NULL::text
		END AS moyenprospection, operation.op_cod AS op_numero, subope.op_longueur, subope.op_cs_largeurlameeau, subope.op_nbrpassage, subope.nbp1, subope.nbp2, subope.nbp3, subope.totalnumber, subope.vue, subope.op_nbrsondage
		FROM rsa.station
		JOIN rsa.operation ON operation.op_sta_id = station.sta_id AND operation.op_zone::text = station.sta_zone::text
		JOIN subope ON subope.op_id = operation.op_id AND subope.op_zone::text = operation.op_zone::text;
		
		ALTER TABLE rsa.view_electrofishing
		OWNER TO postgres;
		")

rsa<-sqldf("select * from rsa.view_electrofishing")
rsa$op_code<-str_c(rsa$sta_zone,"_",rsa$op_id)
ang<-sqldf("select * from rsa.anguille_ang")
ang$op_code<-str_c(ang$ang_zone,"_",ang$ang_op_id)
# correction des données
ang<-ang[!is.na(ang$ang_taille),]
head(ang$ang_taille[order(ang$ang_taille)],50)
tail(ang$ang_taille[order(ang$ang_taille)],50)
ang[ang$ang_taille<50,]
ang[ang$ang_taille>800,]
###################################################
# Recherche des problèmes de correspondance entre anguilles et lots
################################################"
setDT(ang)
setkeyv(ang,c("ang_lot","ang_zone"))
print(ang[ang_eff>1,],500)
ang[ang_lot%in%c("I","S","L"),]
ang[,.N,keyby=c("ang_lot","ang_zone")]
setkey(rsa,op_code)
rsa[.("adr_98","adr_99","adr_100"),]
setkeyv(epab,c("epab_op_id","epab_zone"))
setkey(epab)
epab[epab_zone=="adr"]
setkey(epab,epab_zone)
epab["adr"]
setkey(epap,epap_zone)
epap["adr"]
###################################################
# Correction des tailles d'anguilles RUNONCE
################################################"
require(data.table)
setDT(ang)
ang[ang_taille<40&ang_zone=="bzh",]
ang[ang_taille<50,] 
ang[ang_op_id==115&ang_zone=="gdl",]
ang[ang_op_id==2&ang_zone=="lcvlogrami",]
sqldf("update rsa.anguille_ang set ang_taille=10*ang_taille where 
		 ang_taille<40")


sqldf("update rsa.anguille_ang set ang_taille=62 where 
		ang_zone='bzh' 
		and ang_taille=42")
print(ang[ang_taille<60&ang_zone=="bzh",],400)    
sqldf("update rsa.anguille_ang set ang_taille=361 where 
		ang_taille=3610")

#^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
# STRUCTURE DE TAILLE
#^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
# ci dessous fonction pour faire l'histogramme des valeurs
# 50-80 = inférieur à 80
# 800-900 = supérieur à 800
# sinon classes de 10 mm
# A lancer pour constituer le fichier rsa qui sert aux diagnostics ci dessous
############################### A Lancer ############################
rsa0<-sqldf("select * from rsa.view_electrofishing")
rsa0$op_code<-str_c(rsa0$sta_zone,"_",rsa0$op_id)
ang<-sqldf("select * from rsa.anguille_ang")
ang$op_code<-str_c(ang$ang_zone,"_",ang$ang_op_id)
# pour les lots R, on a mis un effectif qui correspond à un vrai effectif dans la classe de taille
# pour cette raison il faut traiter différemment les lots I et les lots S dans la fonction
# et mettre l'effectif à un quand on traite les classes de taille
fun=function(size,count,lot){
 #if ("I"%in%lot) browser()
  count[lot%in%c("I","S")&count==0]<-1
  count[lot%in%c("I","S")&count>1]<-1
  mycut<-cut(size,breaks=c(0,150,300,450,600,750,1500),right=FALSE)
  v<-tapply(count,mycut,sum)
  v[is.na(v)]<- 0
  return(v)
}
# tapply applique la fonction à toutes les valeurs unique l'index (ici à chaque opération)
dftail <- 
    ang%>% 
    group_by(op_code)  %>%   
    by_slice(~fun(.x$ang_taille,.x$ang_eff,.x$ang_lot)) %>%
    rename(hist=.out)%>%
    mutate(names=purrr:::map(hist,~factor(names(.x),levels=names(.x)))) %>%
    unnest %>%
    spread(names, hist)

#str(tail)

colnames(dftail)<-c("op_code","<150",paste(c(150,300,450,600),"-",c(300,450,600,750),sep=""),">750")
rsa<-merge(rsa0,dftail,by="op_code",all.x=TRUE,all.y=FALSE)
rsa<-rsa[order(rsa$sta_zone,rsa$sta_id),c(2,1,3:ncol(rsa))]
rsa$sommepois <- rowSums(rsa[,c("<150","150-300","300-450","450-600","600-750",">750")],na.rm=TRUE)
rsa$sommepas <- rowSums(rsa[,c("nbp1","nbp2","nbp3")],na.rm=T)
# vu la requete sommepas est équivalent à totalnumber 
save(rsa,ang,file=str_c(ddatawd,"data_rsa_ang.Rdata"))
############################### Fin lancement ############################


############################### scripts variés de diagnostic (le premier utilisé systématiquement ############################
setDT(rsa);ex(rsa[sommepois!=totalnumber,c("op_id","sta_zone","ope_datedebut","op_numero","moyenprospection","totalnumber","sommepas","sommepois","nbp1","nbp2","nbp3")][order(sta_zone,op_id,ope_datedebut),])
# coller dans excel

setDT(rsa)
setDT(ang)
print(inv[inv$inv_zone=='vil',])
operation[,.N,by = .(op_zone) ]
ang[,.N,by = .(ang_zone) ]
print(rsa[sta_zone=='ap',c("op_id","sta_lib","ope_datedebut","op_numero","moyenprospection","totalnumber","sommepas","sommepois")][order(op_id,ope_datedebut),],)
rsa[order(op_id),]

print(rsa[sommepois!=totalnumber,c("op_id","sta_zone","ope_datedebut","op_numero","moyenprospection","totalnumber","sommepas","sommepois")][order(sta_zone,op_id,ope_datedebut),],265)

print(rsa[sta_zone!='ap'&sommepois!=totalnumber,c("op_id","sta_zone","ope_datedebut","op_numero","moyenprospection","totalnumber","sommepas","sommepois","nbp1","nbp2","nbp3"  )][order(sta_zone,op_id,ope_datedebut),],265)
print(rsa[sta_zone=='adr'& sommepois!=totalnumber,c("op_id","sta_lib","ope_datedebut","op_numero","moyenprospection","totalnumber","sommepas","sommepois")][order(op_id,ope_datedebut),],265)
print(rsa[sta_zone=='adr'& sommepois!=totalnumber,][order(op_id,ope_datedebut),],265)
print(rsa[sta_zone=='adr',][order(op_id,ope_datedebut),],200)
# vérification est ce que j'ai bien rentré epap  la dernière fois
epap <- sqldf("select * from rsa.op_epap")
setDT(epap)
epap[
    epap_zone=="adr",]
operation <- setDT(sqldf("select * from rsa.operation"))
operation[
    op_zone=="adr",]
inv <- setDT(sqldf("select * from rsa.op_inv"))
inv[inv_zone=="adr",]
ang[ang_op_id==244&ang$ang_zone=="bzh", ]
ang[ang_op_id==189&ang$ang_zone=="vil", ]
ang[ang_op_id==200&ang$ang_zone=="vil", ]
ang[ang_lot=='I',.N,by = .(ang_zone) ]
ang[,.N,by = .(ang_zone,ang_lot) ]
ang[,.N,by = .(ang_zone) ]
ang[ang_op_id==1&ang$ang_zone=="bzh", ]
ang[ang_op_id==1&ang$ang_zone=="adr", ]
ang[ang_zone=="adr"& ang_op_id==89, ]
print(ang[ang_zone=="bzh"& ang_op_id==529, ],115)
sum(ang[ang_zone=="bzh"& ang_op_id==529 &ang_lot=="R","ang_eff" ])
sqldf("select * from rsa.op_inv where inv_op_id=89 ")
sqldf("update rsa.op_inv set inv_p2=5 where inv_op_id=89 and inv_zone='adr'")
ang[ang_zone=="adr"& ang_op_id==98, ]
sqldf("select * from rsa.op_epap where epap_op_id=98 and epap_zone='adr'")
sqldf("update rsa.op_inv set epap_ang=68 where epap_op_id=98 and epap_zone='adr'")
# diagnostic Lot L manquants
oo <- sqldf("select * from rsa.anguille_ang  where ang_op_id=245 and ang_zone='gdl';")
setDT(oo)
oo[,sum(ang_eff),keyby=.(ang_pas,ang_nlot,ang_lot)]
oo[,sum(ang_eff),keyby=.(ang_pas)]

#####################"
# Synthèse des données par type de table
####################

epap <- setDT(sqldf("select op_epap.*, extract(year from operation.op_date) as annee from rsa.op_epap join rsa.operation on (epap_op_id,epap_zone)=(op_id,op_zone)"))
epab <- setDT(sqldf("select op_epab.*, extract(year from operation.op_date) as annee  from rsa.op_epab join rsa.operation on (epab_op_id,epab_zone)=(op_id,op_zone)"))
inv <- setDT(sqldf("select op_inv.*, extract(year from operation.op_date) as annee  from rsa.op_inv join rsa.operation on (inv_op_id,inv_zone)=(op_id,op_zone)"))
iaa<-setDT(sqldf("select op_iaa.*, extract(year from operation.op_date) as annee   from rsa.op_iaa join rsa.operation on (iaa_op_id,iaa_zone)=(op_id,op_zone)"))
pcbgb<-setDT(sqldf("select op_pcbgb.*, extract(year from operation.op_date) as annee   from rsa.op_pcbgb join rsa.operation on (pcbgb_op_id,pcbgb_zone)=(op_id,op_zone)"))
pcbgp<-setDT(sqldf("select op_pcbgp.*, extract(year from operation.op_date) as annee from rsa.op_pcbgp join rsa.operation on (pcbgp_op_id,pcbgp_zone)=(op_id,op_zone)"))
operation <- setDT(sqldf("select * from rsa.operation"))

epaps<-epap[,.N,by = .(epap_zone,annee) ]
epaps[,type:="EPA à pied"]
setnames(epaps,"epap_zone","zone")
epabs<-epab[,.N,by = .(epab_zone,annee) ]
epabs[,type:="EPA en bateau"]
setnames(epabs,"epab_zone","zone")
invs<-inv[,.N,by = .(inv_zone,annee) ]
invs[,type:="Inventaire"]
setnames(invs,"inv_zone","zone")
iaas <- iaa[,.N,by = .(iaa_zone,annee) ]
iaas[,type:="Indice d'abondance anguille"]
setnames(iaas,"iaa_zone","zone")
pcbgbs <- pcbgb[,.N,by = .(pcbgb_zone,annee)]
pcbgbs[,type:="Pêche en berge en bateau"]
setnames(pcbgbs,"pcbgb_zone","zone")
pcbgps <- pcbgp[,.N,by = .(pcbgp_zone,annee) ]
pcbgps[,type:="Pêche en berge à pied"]
setnames(pcbgps,"pcbgp_zone","zone")
res<-rbind(epaps,epabs,invs,iaas,pcbgbs,pcbgps)
res_wide<-tidyr::spread(res,annee,N)
res_wide$total<-rowSums(res_wide[,3:ncol(res_wide)],na.rm=T)
write.table(res_wide,file=str_c(ddatawd,"nb_epa.csv"),sep=";")
res_wide<-as.data.frame(res_wide)
Encoding(res_wide$type)
res_wide$type<-enc2utf8(res_wide$type)
png(file=str_c(imgwd,"operation_rsa.png"))
ggplot(res)+geom_col(aes(x=annee,y=N,fill=type))+viridis::scale_fill_viridis(discrete=TRUE)+facet_wrap(~zone)
dev.off()

#################################
######################################################
# préparation des corrections PM
# Voir import_données_rsa.sql
# Répartition des anguilles manquante du lot L à partir des lots S
# note en fonction des cas il peut être utile d'entrer dans la fonction en mettant brower()
# ou on exit browser().
# Par exemple pour un lot ou il y avait des lots S sans taille (-9) et j'ai utilisé les lots N
# pour recalculer les tailles.
# le script créee un table avec les lots de groupe et une table avec les anguilles individuelles
# sur laquelle il fait un histogramme. Les deux tables correspondent et sont jointes par
# passage / code operation / num de lot (on peut éventuellement dans certains cas virer le num de lot de la 
# jointure.
########################################################

require(tidyverse)

vec_op_id <- c(870,855,437,438,456,850,869,851,815,868,856,845,848,853,857,522,546,599,605,615,649,
529,587,521,545,518,520,589,586,590)
op<-sqldf("select ang_op_id  from rsa.anguille_ang where ang_lot='L' group by ang_op_id order by ang_op_id")
vec_op_id<-op$ang_op_id


listang <- sqldf(str_c("select * from rsa.anguille_ang where ang_op_id in (",str_c(vec_op_id,collapse=','),") and ang_zone='gdl'"))
maxid <- sqldf("select max(ang_id) from rsa.anguille_ang")
listang<-listang[!is.na(listang$ang_taille)|listang$ang_lot=='L',]

# fonction d'histogramme par classe de 10 sur la gamme de taille
fn<-function(x) hist(x, breaks=seq(min(plyr::round_any(x, 10,f=floor)),plyr::round_any(max(x),10,f=ceiling),by=10),
      plot=FALSE)

group_sample <-    
    listang%>%     
    filter(ang_lot=='L')%>%
    select (ang_eff,ang_op_id,ang_pas,ang_nlot)


individual_sample <- 
    listang%>% 
    filter(ang_lot=='S') %>%
    select (ang_taille,ang_op_id,ang_pas,ang_zone,ang_nlot)%>%
    group_by(ang_op_id,ang_pas,ang_zone,ang_nlot)  %>%   
    by_slice(~fn(.x$ang_taille)) %>%
    rename(hist=.out)

reassigned_sample<- inner_join(individual_sample,group_sample,by=c("ang_op_id","ang_pas","ang_nlot"))  %>%
    by_row(..f=function(this_row){
          #on.exit(browser())
          # dans un lot L les effectifs sont de zéro pour chaque lot S puis un effectif global
          # avec la gamme des tailles...
          eff_a_reclasser <- pull(this_row["ang_eff"])-sum(this_row["hist"][[1]][[1]]$counts)
          # calcul des fréquences redressées
          vec <-this_row["hist"][[1]][[1]]$counts/sum(this_row["hist"][[1]][[1]]$counts)*eff_a_reclasser
          # avec les arrondis, les effectifs peuvent différer, on va devoir
          # calculer l'écart entre sommes arrondies et sommes
          roundvec <- round(vec)
          sumvec <- sum(vec)
          sumroundvec <- sum(roundvec)
          # ecart entre sommes arrondies et sommes
          rr <- round(sumroundvec-sumvec)
          # creation du jeu de données ressemblant au tableau de départ (moins id première colonne)
          df <- data.frame("ang_op_id"=pull(this_row["ang_op_id"]),
              "ang_pas"=pull(this_row["ang_pas"]),
              "ang_taille"=this_row["hist"][[1]][[1]]$mids-5,
              "ang_lot"="R",
              "ang_eff"=roundvec,
              "ang_nlot"=pull(this_row["ang_lot"]),
              "ang_zone"=pull(this_row["ang_zone"]),
              "ang_last_udpate"=NA) 
          # dans certains cas très peu d'anguille et roundvec =0
          # alors on a besoin de lignes dans df, et on garde les lignes
          # forcément il va en rajouter...
          # sinon on ne veut pas de valeurs nulles parce que ça conduit à enlever des effectifs sur 
          # certaines lignes et donne des effectifs négatifs
         
          # si on en a plus après avoir arrondi
          set.seed(123) # pour avoir toujours le même reclassement
          if (rr >0) {           
            # on enlève aléatoirement une anguille par lot
            df<-df[df$ang_eff>0,] # pour pas avoir des lignes negatives
            sss <- sample(1:nrow(df),rr)
            df[sss,"ang_eff"]<-df[sss,"ang_eff"]-1
            # randomly remove lines
            cat(sprintf("Operation : %s, effectif à reclasser : %i \n à partir d'une stucture en taille basée sur %i valeurs \n problème d'arrondi => %i valeurs enlevées au hasard dans une des classes de taille de la distribution\n-----------\n",pull(this_row["ang_op_id"]),eff_a_reclasser,sum(this_row["hist"][[1]][[1]]$counts),rr))
            df<-df[df$ang_eff>0,] # on vire les lignes devenues 0
          } else if (rr <0){
            # on ajoute une anguille par lot au hasard sur certains des lots
            sss<-sample(1:nrow(df),-rr, replace=FALSE)
            df[sss,"ang_eff"]<-df[sss,"ang_eff"]+1
            cat(sprintf("Operation :%s, effectif à reclasser : %i  \n  à partir d'une stucture en taille basée sur %i valeurs\n problème d'arrondi => %i valeurs ajoutées au hasard dans une des classes de taille de la distribution\n-----------\n",pull(this_row["ang_op_id"]),eff_a_reclasser,sum(this_row["hist"][[1]][[1]]$counts),-rr))
            # après avoir ajouté les anguilles on vire les lignes nulles
            df<-df[df$ang_eff>0,]
          } else {
            cat(sprintf("Operation :%s, effectif à reclasser : %i  \n  à partir d'une stucture en taille basée sur %i valeurs\n l'arrondi ne pose pas de problèmes d'effectif\n-----------\n",pull(this_row["ang_op_id"]),eff_a_reclasser,sum(this_row["hist"][[1]][[1]]$counts)))
            df<-df[df$ang_eff>0,]      
          }
                 stopifnot(round(sum(df$ang_eff))==round(sumvec))
          return(df)          
        }) %>%
    rename(table=.out)

to_reinsert <- bind_rows(reassigned_sample$table)
to_reinsert <-cbind("ang_id"=seq(from=pull(maxid)+1,by=1,length.out=nrow(to_reinsert)),
    to_reinsert)
to_reinsert <- to_reinsert[,-ncol(to_reinsert)]
# ATTENTION VERIFIER ZONE EN FIN DE REQUETE !!
sqldf("insert into rsa.anguille_ang(ang_id , ang_op_id , ang_pas , ang_taille , ang_lot , ang_eff , ang_nlot , ang_zone ) select * from to_reinsert") 
sqldf(paste0("update rsa.anguille_ang set ang_eff=1 where ang_eff=0 and ang_lot='S' and ang_op_id in ",stacomiR::vector_to_listsql(vec_op_id)," and ang_zone='gdl'"))

sqldf("create table rsa.temp_anguille_lotL (like rsa.anguille_ang)")
sqldf(paste0("Insert into rsa.temp_anguille_lotL select * from rsa.anguille_ang where  ang_lot='L' and ang_op_id in ",stacomiR::vector_to_listsql(vec_op_id)," and ang_zone='gdl'"))
sqldf(paste0("delete from rsa.anguille_ang where  ang_lot='L' and ang_op_id in ",stacomiR::vector_to_listsql(vec_op_id)," and ang_zone='gdl'"))



######################################
# CALCUL DES DENSITES DE CARLE ET STRUBB
######################################
#Confidence intervals are computed using standard large-sample normal distribution theory. 
#Note that the confidence intervals for the 2- and 3-pass srsaial cases are only approximately correct if the estimated population size is greater than 200.
#If the estimated population size is between 50 and 200 then a 95% CI behaves more like a 90% CI.
load(file=str_c(ddatawd,"data_rsa_ang.Rdata"))
rsa$NCS<-NA
rsa$LCI<-NA
rsa$UCI<-NA
rsa$p<-NA
require(FSA)
for (i in 1:nrow(rsa)){
  if (!is.na(rsa$nbp2[i])){
	if (is.na(rsa$nbp3[i])){
	  if (rsa$nbp2[i]<rsa$nbp1[i]){
		p<-removal(c(rsa$nbp1[i],rsa$nbp2[i]),method="Zippin")
		rsa$Nzip[i]<-p$est["No"]
		rsa$pzip[i]<-p$est["p"]
		rsa$LCIzip[i]<-confint(p)[1,1]
		rsa$UCIzip[i]<-confint(p)[1,2]	
	  } else {
		rsa$Nzip[i]<-NA
	  }
	} else{
	  p<-removal(c(rsa$nbp1[i],rsa$nbp2[i],rsa$nbp3[i]),method="Zippin")
	  rsa$Nzip[i]<-p$est["No"]
	  rsa$pzip[i]<-p$est["p"]
	  rsa$LCIzip[i]<-confint(p)[1,1]
	  rsa$UCIzip[i]<-confint(p)[1,2]
	}		
  }
}
for (i in 1:nrow(rsa)){
  if (!is.na(rsa$nbp2[i])){
	p<-removal(c(rsa$nbp1[i],rsa$nbp2[i]),method="CarleStrub")
	rsa$NCS[i]<-p$est["No"]
	rsa$p[i]<-p$est["p"]
	rsa$LCI[i]<-confint(p)[1,1]
	rsa$UCI[i]<-confint(p)[1,2]
	
  } else {rsa$NCS[i]<-NA
  }
}
rsa$densCS<-rsa$NCS/(rsa$op_cs_largeurlameeau*rsa$op_longueur)
rsa$densZip<-rsa$Nzip/(rsa$op_cs_largeurlameeau*rsa$op_longueur)
rsa$eff=rsa$nbp1/rsa$NCS # Effpectif du premier passage divisé par le nombre total trouvé

load(paste(datawd,"/dataEDAcommun/t_densite_final26_oct_2017.Rdata",sep=""))
# MISE AU FORMAT t_densite_final
# Variables qui ne sont pas dans t_densite_final....
rsa_varsupl<-rsa[,c("op_code",
		"op_id",
		"op_numero",
		"sta_zone",
		"nbp1",
		"nbp2",
		"nbp3",
		"vue",
		"LCI",
		"UCI",
		"p",
		"Nzip",
		"pzip",
		"LCIzip",
		"UCIzip",
		"densCS",
		"densZip")]
save(rsa_varsupl, file=str_c(datawd,"/dataEDAcommun/rsa_varsupl-2017.Rdata"))
# load(str_c(datawd,"/dataEDAcommun/rsa_varsupl-2017.Rdata"))
rsa$st_codecsp<-str_c(rsa$sta_zone,"_",rsa$sta_id)
rsa<-rsa[,-match(c(
			"op_id",
			"op_numero",
			"sta_zone",
			"nbp2",
			"nbp3",
			"vue",
			"LCI",
			"UCI",
			"p",
			"Nzip",
			"pzip",
			"LCIzip",
			"UCIzip",
			"densCS",
			"densZip"),colnames(rsa))]


unique(rsa$moyenprospection)
rsa$op_cd_moyenprospection<-NA
rsa$op_cd_moyenprospection[rsa$moyenprospection=="A pied"]<-853
rsa$op_cd_moyenprospection[rsa$moyenprospection=="En bateau"]<-854

rsa$op_cd_methodeprospection<-NA
rsa$op_cd_methodeprospection[rsa$methodeprospection=="complète"]<-843
rsa$op_cd_methodeprospection[rsa$methodeprospection=="partielle sur berges"]<-848
rsa$op_cd_methodeprospection[rsa$methodeprospection=="EPA"]<-845
rsa$op_cd_methodeprospection[rsa$methodeprospection=="indice abondance anguille"]<-9999

rsa$op_cd_objectifpeche<-NA
rsa$op_listeespecescibl<-"ANG"
rsa$op_surfaceechantillon<-rsa$op_cs_largeurlameeau*rsa$op_longueur
rsa$nbtotalclasstail<-rowSums(rsa[,c("<150","150-300","300-450","450-600","600-750",">750")],na.rm=TRUE)


rsa<-chnames(rsa,c("op_code","sta_id","sta_lib","sta_x","sta_y"),
	c("op_numero","st_id","st_lieudit","st_abcisse","st_ordonnee"))
rsa<-chnames(rsa,c("ope_datedebut"),
	c("op_datedebut"))

rsa<-chnames(rsa,c("nbp1","totalnumber","<150","150-300","300-450","450-600","600-750","NCS","eff"),
	c("pa_effectif","ot_effectif","150","150_300","300_450","450_600","600_750","ot_effectifestim","ot_efficacite"))
colnames(t_densite_final)[!colnames(t_densite_final)%in%colnames(rsa)]
rsa$op_listeespecescibles<-NA
rsa$ot_estestime<-NA
rsa$effort<-NA
rsa<-rsa[,colnames(t_densite_final)]
# !!!!!!!!!!!!!!!!!!!!!!!! ATTENTION !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
# j'ai des lignes avec des NA ou il n'y a pas d'anguille => erreur majeure dans eda2.2.1
# je les mets à zero
nrow(rsa[rsa$ot_effectif==0,c("150","150_300","300_450","450_600","600_750",">750")]) # 361
rsa[rsa$ot_effectif==0,c("150","150_300","300_450","450_600","600_750",">750")]<-0
save(rsa, file=str_c(datawd,"/dataEDAcommun/rsa-2017.Rdata"))
#load(file=str_c(datawd,"/dataEDAcommun/rsa-2017.Rdata"))
#rsa[rsa$st_codecsp =='lcvlogrami_64',] 
###############################################"
# Modification de t_densite_final (voir script traitement_oracle.R
###############################################


###############################################"
# Réimport des données de températures du CRU
###############################################
cru<-read.table("H:/IAV/eda/CRU/temp_cru_2000.csv",sep=";",header=TRUE)
sqldf("alter table rht.rhtvs2 add column temp_cru_2000 numeric")
sqldf("update rht.rhtvs2 set temp_cru_2000= cru.temp_cru_2000 from cru where cru.id_drain=rhtvs2.id_drain")

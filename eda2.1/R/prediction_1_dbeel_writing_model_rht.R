# Writing models in resultmodel and model_mod into postgre
# FRANCE RHT
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################


##############################################
# ECRITURE DU MODELE RHT DANS LA BASE
##############################################
# help command with the data base
#delete from rht.resultmodel;
#delete from rht.model_mod;
#alter sequence  rht.model_mod_mod_id_seq restart with 1;

# rht.resultmodel table de résultats des modèles
# rht.model_mod table de description des modèles

#http://trac.eptb-vilaine.fr:8066/trac/wiki/Model%20Results
#CREATE TABLE rht.model_mod
#(
#			mod_id serial NOT NULL,
#mod_name character varying(30) NOT NULL,
#mod_date date,
#mod_description text NOT NULL,
#mod_location character varying(25), -- Geographical area to which the model is applied, should be consistent with europe.wso
#mod_formula text,
#CONSTRAINT model_mod_pkey PRIMARY KEY (mod_id),
#CONSTRAINT model_mod_mod_name_key UNIQUE (mod_name)
#);
#DROP TABLE IF EXISTS rht.resultmodel;
#CREATE TABLE rht.resultmodel
#(
#			res_id serial NOT NULL,
#res_id_drain integer,
#res_value double precision,
#res_mod_id integer,
#CONSTRAINT resultmodel_pkey PRIMARY KEY (res_id),
#CONSTRAINT c_fk_res_mod_id FOREIGN KEY (res_mod_id)
#REFERENCES rht.model_mod (mod_id) MATCH SIMPLE
#ON UPDATE NO ACTION ON DELETE NO ACTION
#);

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
# ECRITURE DU MODELE DE DENSITE
#..................................................#
#model_mod<-loaddb(model_mod)
# Pour insérer les données attention de rajouter "'"
form<-formula(md)
form<-paste("'",as.character(form)[2],as.character(form)[1],as.character(form)[3],"'")
model_mod@data<-data.frame("mod_name"="'France density model 4'",
		"mod_date"="'25/01/2012'",
		"mod_description"="'Modele RHT premier enregistrement'",
		"mod_location"="'France'",
		"mod_formula"=form)
rescolumns<-c("mod_name","mod_date","mod_description","mod_location","mod_formula")
insert_into(model_mod,rescolumns)

#md1 13/01/2012

# vérifier l'identifiant ici 1 -15 -19 -23
rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","pred_d")],"res_mod_id"=23)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns,display=FALSE)

#..................................................#
# ECRITURE DU MODELE DE PRESENCE ABSENCE
#..................................................#
#model_mod<-loaddb(model_mod)
# Pour insérer les données attention de rajouter "'"
form<-formula(mpa)
form<-paste("'",as.character(form)[2],as.character(form)[1],as.character(form)[3],"'")
model_mod@data<-data.frame("mod_name"="'France RHT presence absence model4'",
		"mod_date"="'25/01/2012'",
		"mod_description"="'Modele RHT France mpa '",
		"mod_location"="'France'",
		"mod_formula"=form
)
rescolumns<-c("mod_name","mod_date","mod_description","mod_location","mod_formula")
insert_into(model_mod,rescolumns)
#INSERT INTO rht.model_mod(mod_name,mod_date,mod_description,mod_location,mod_formula) VALUES ('France RHT presence absence model','13/12/2011','Modele RHT France mpa ','France',' d != 0 ~ as.factor(annee) + s(month, 3) + as.factor(uga) + s(ef_wetted_area, 3) + s(tjuil_moy, 3) + s(distance_source, 3) + s(p_up_urban, 3) + s(elev_mean, 3) + s(cs_nbdams, 3) + s(distance_sea, 3) ');

# vérifier l'identifiant dans la table ici =2 - 16

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","pred_mpa")],"res_mod_id"=24)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)


#..................................................#
# ECRITURE DU MODELE COMBINE
#..................................................#
model_mod@data<-data.frame("mod_name"="'RHT modèle complet mdxmpa 4'",
		"mod_date"="'25/01/2012'",
		"mod_description"="'meilleur modèle pour France mdxmpa'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
#INSERT INTO rht.model_mod(mod_name,mod_date,mod_description,mod_location) VALUES ('RHT modèle complet mdxmpa','13/12/2011','Meilleur modèle pour France mdxmpa','France');

# vérifier l'identifiant dans la table ici =3  - 17 

rescolumns<-c("res_id_drain" ,	
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","mdxmpa")],"res_mod_id"=25)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#..................................................#
#Abondance
#..................................................#
model_mod@data<-data.frame("mod_name"="'Abondance 4'",
		"mod_date"="'25/01/2012'",
		"mod_description"="'Abondance'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =7  - 18

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","abondance")],"res_mod_id"=26)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)


#..................................................#
# LARGEURS
#..................................................#
model_mod@data<-data.frame("mod_name"="'Largeur'",
		"mod_date"="'13/01/2012'",
		"mod_description"="'Largeur france'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
#INSERT INTO rht.model_mod(mod_name,mod_date,mod_description,mod_location,mod_formula) VALUES ('Largeur','13/12/2011','Largeur France ','France');

# vérifier l'identifiant dans la table ici =4

rescolumns<-c("res_id_drain" ,	
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","largeur")],"res_mod_id"=4)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#..................................................#
# SURFACES EN EAU en km
#..................................................#
model_mod@data<-data.frame("mod_name"="'Surface en eau'",
		"mod_date"="'13/12/2011'",
		"mod_description"="'Surfaces en eau France'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =5

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","riverareakm")],"res_mod_id"=5)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#..................................................#
#ID DRAIN selectionnés dans ERS
#..................................................#
rht$ersdata[rht$id_drain%in%ers$id_drain]<-2
rht$ersdata[is.na(rht$ersdata)]<-1

model_mod@data<-data.frame("mod_name"="'ERS id_drain'",
		"mod_date"="'13/01/2012'",
		"mod_description"="'Id drain selectionnées dans ERS'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =6

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","ersdata")],"res_mod_id"=6)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#..................................................#
#Exutoire
#..................................................#
rht$exutoire<-as.numeric(rht$facade)
model_mod@data<-data.frame("mod_name"="'Exutoire2'",
		"mod_date"="'27/01/2012'",
		"mod_description"="'Exutoire'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =8 -27

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","exutoire")],"res_mod_id"=27)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#..................................................#
#p_urban
#..................................................#
model_mod@data<-data.frame("mod_name"="'p_urban'",
		"mod_date"="'13/01/2012'",
		"mod_description"="'p_urban'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =9

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","p_urban")],"res_mod_id"=9)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#..................................................#
#p_up_urban
#..................................................#
model_mod@data<-data.frame("mod_name"="'p_up_urban'",
		"mod_date"="'13/01/2012'",
		"mod_description"="'p_up_urban'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =10

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","p_up_urban")],"res_mod_id"=10)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)


#..................................................#
#p_agricultural
#..................................................#
model_mod@data<-data.frame("mod_name"="'p_agricultural'",
		"mod_date"="'13/01/2012'",
		"mod_description"="'p_agricultural'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =11

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","p_agricultural")],"res_mod_id"=11)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#..................................................#
#p_up_agricultural
#..................................................#
model_mod@data<-data.frame("mod_name"="'p_up_agricultural'",
		"mod_date"="'13/01/2012'",
		"mod_description"="'p_up_agricultural'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =12

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","p_up_agricultural")],"res_mod_id"=12)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#..................................................#
#p_unimpact
#..................................................#
model_mod@data<-data.frame("mod_name"="'p_unimpact'",
		"mod_date"="'13/01/2012'",
		"mod_description"="'p_unimpact'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =13

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","p_unimpact")],"res_mod_id"=13)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)


#..................................................#
#p_up_no_impact
#..................................................#
model_mod@data<-data.frame("mod_name"="'p_up_no_impact'",
		"mod_date"="'13/01/2012'",
		"mod_description"="'p_up_no_impact'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =14

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht[,c("id_drain","p_up_no_impact")],"res_mod_id"=14)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#..................................................#
# MODELE SANS IMPACT ANTHROPIQUES #
#..................................................#
#Modèle de Présence-absence (sans impact anthropique)
#..................................................#
#model_mod<-loaddb(model_mod)
# Pour insérer les données attention de rajouter "'"
form<-formula(mpa)
form<-paste("'",as.character(form)[2],as.character(form)[1],as.character(form)[3],"'")
model_mod@data<-data.frame("mod_name"="'France RHT presence absence model without impact'",
		"mod_date"="'27/07/2012'",
		"mod_description"="'Modele RHT France mpa sans impact '",
		"mod_location"="'France'",
		"mod_formula"=form
)
rescolumns<-c("mod_name","mod_date","mod_description","mod_location","mod_formula")
insert_into(model_mod,rescolumns)
#INSERT INTO rht.model_mod(mod_name,mod_date,mod_description,mod_location,mod_formula) VALUES ('France RHT presence absence model','13/12/2011','Modele RHT France mpa ','France',' d != 0 ~ as.factor(annee) + s(month, 3) + as.factor(uga) + s(ef_wetted_area, 3) + s(tjuil_moy, 3) + s(distance_source, 3) + s(p_up_urban, 3) + s(elev_mean, 3) + s(cs_nbdams, 3) + s(distance_sea, 3) ');

# vérifier l'identifiant dans la table ici =32

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht0[,c("id_drain","pred_pa")],"res_mod_id"=32)  #rht0 without impact
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#..................................................#
# Modèle de densité (sans impacts anthropiques)
#..................................................#
# Pour insérer les données attention de rajouter "'"
form<-formula(md)
form<-paste("'",as.character(form)[2],as.character(form)[1],as.character(form)[3],"'")
model_mod@data<-data.frame("mod_name"="'France density model without impact'",
		"mod_date"="'27/07/2012'",
		"mod_description"="'Modele RHT france densite sans impact'",
		"mod_location"="'France'",
		"mod_formula"=form)
rescolumns<-c("mod_name","mod_date","mod_description","mod_location","mod_formula")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant ici 33
rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht0[,c("id_drain","pred_d")],"res_mod_id"=33)  #rht0 without impact
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns,display=FALSE)

#..................................................#
# Modèle combiné (delta-gamma) sans impacts anthropiques
#..................................................#
model_mod@data<-data.frame("mod_name"="'RHT modèle complet without impacts'",
		"mod_date"="'27/07/2012'",
		"mod_description"="'meilleur modèle France mdxmpa sans impact'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
#INSERT INTO rht.model_mod(mod_name,mod_date,mod_description,mod_location) VALUES ('RHT modèle complet mdxmpa','13/12/2011','Meilleur modèle pour France mdxmpa','France');

# vérifier l'identifiant dans la table ici =34

rescolumns<-c("res_id_drain" ,	
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht0[,c("id_drain","pred_d_pa")],"res_mod_id"=34)  #rht0 without impact
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

#..................................................#
#Abondance
#..................................................#
model_mod@data<-data.frame("mod_name"="'Abondance without impact'",
		"mod_date"="'27/07/2012'",
		"mod_description"="'Abondance sans impact'",
		"mod_location"="'France'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =35

rescolumns<-c("res_id_drain" ,
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(rht0[,c("id_drain","pred_abondance")],"res_mod_id"=35)  #rht0 without impact
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)
# Writing models in resultmodel and model_mod into postgre
# ANGLIAN
# Author: Celine.Jouanin
###############################################################################

##############################################
# ECRITURE DU MODELE MEUSE DANS LA BASE
##############################################
# help command with the data base
#delete from ccm21.resultmodel;
#delete from ccm21.model_mod;
#alter sequence  ccm21.model_mod_mod_id_seq restart with 1;

### Pour supprimer les lignes d'un modèle dans postgresql:
#sqldf("delete from rht.resultmodel where res_mod_id=x")
#sqldf("delete from rht.model_mod where mod_id=x")
# avec x, le numéro du modèle qu'on crée dans ce script plus bas


# ccm21.resultmodel table de résultats des modèles
# ccm21.model_mod table de description des modèles
model_mod<-new("BaseEda",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="model_mod",
		prkey="mod_id")


# ccm21.model_mod table de description des modèles
resultmodel<-new("BaseEda",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="resultmodel",
		prkey="res_id")
# ECRITURE DU MODELE DE DENSITE
#model_mod<-loaddb(model_mod)
# Pour insérer les données attention de rajouter "'"
form<-formula(md)
form<-paste("'",as.character(form)[2],as.character(form)[1],as.character(form)[3],"'")
model_mod@data<-data.frame("mod_name"="'Meuse density model'",
		"mod_date"="'25/06/2014'",
		"mod_description"="'best density model for Meuse basin part france and belgium'",
		"mod_location"="'Meuse'",
		"mod_formula"=form)
rescolumns<-c("mod_name","mod_date","mod_description","mod_location","mod_formula")
insert_into(model_mod,rescolumns)


# vérifier l'identifiant

rescolumns<-c("res_wso1_id" ,
		"res_riversegmentgid" ,		
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(ccm[,c("wso1_id","gid","pred_d")],"res_mod_id"=2)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)

# ECRITURE DU MODELE DE PRESENCE ABSENCE
#model_mod<-loaddb(model_mod)
# Pour insérer les données attention de rajouter "'"
form<-formula(mpa)
form<-paste("'",as.character(form)[2],as.character(form)[1],as.character(form)[3],"'")
model_mod@data<-data.frame("mod_name"="'Meuse presence absence model'",
		"mod_date"="'25/06/2014'",
		"mod_description"="'Best presence absence model for Meuse basin part france and belgium'",
		"mod_location"="'Meuse'",
		"mod_formula"=form
)
rescolumns<-c("mod_name","mod_date","mod_description","mod_location","mod_formula")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =2

rescolumns<-c("res_wso1_id" ,
		"res_riversegmentgid" ,		
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(ccm[,c("wso1_id","gid","pred_pa")],"res_mod_id"=3)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)


# ECRITURE DU MODELE COMBINE
ccm$pred_d_pa<-ccm$pred_d*ccm$pred_pa
model_mod@data<-data.frame("mod_name"="'Meuse full model'",
		"mod_date"="'25/06/2014'",
		"mod_description"="'Best model for Meuse basin'",
		"mod_location"="'Meuse'")
rescolumns<-c("mod_name","mod_date","mod_description","mod_location")
insert_into(model_mod,rescolumns)
# vérifier l'identifiant dans la table ici =3

rescolumns<-c("res_wso1_id" ,
		"res_riversegmentgid" ,		
		"res_value",
		"res_mod_id")
resultmodel@data<-cbind(ccm[,c("wso1_id","gid","pred_d_pa")],"res_mod_id"=4)
colnames(resultmodel@data)<-rescolumns
insert_into(resultmodel,rescolumns)
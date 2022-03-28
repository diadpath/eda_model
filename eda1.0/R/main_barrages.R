# Nom fichier :        main_barrages   
# Projet :             edacommun/barrages
# Organisme :          IAV
# Auteur :             Cédric Briand
# Contact :            cedric.briand@lavilaine.com
# Date de creation :   30/07/2007 10:58:37
# Compatibilite :      R 2.6.0
# Etat :               devt en cours
# Description         
###################################################### 

# lancer init.R


######################################################  
#   Chargement des vues et des tables
######################################################   




choix=select.list(c("oui","non"),preselect="non",multiple=FALSE
                                        ,title="veux-tu faire le calcul des relations ouvrages ?")
  if  (choix=="oui"){
# le fichier commence par aller chercher les vues et tables de la base de donnée
# Il récupère trois vues et la table ouvrage
#  barglobal > t_ouvrage_ouv
#  notesglobal > v_ouv_fba ... Les champs sont contraints au format numérique
#  passeglobal >  v_ouv_passe ... Pour renseigner sur l'existence d'une passe à poissons  
#  suprglobal >  v_ouv_nao  ... Permet de renseigner les ouvrages suprimés
#  denglobal  >  v_ouv_den   ... Renseigne sur le dénivelé à franchir

  sql=paste("select * from t_ouvrage_ouv ")
  barglobal=fn_sql_0(sql,baseODBC=baseODBCbar,uid=uid,pwd=pwd,silent=FALSE)[[1]]
  if (class(barglobal)!="data.frame") stop("problème au chargement de la table ouvrage")
  barglobal=killfactor(barglobal)
  sql=paste("select * from v_ouv_fba")
  notesglobal=fn_sql_0(sql,baseODBC=baseODBCbar,uid=uid,pwd=pwd)[[1]]
  notesglobal=killfactor(notesglobal)
  #on vire les champs à problème
   notesglobal$fba_valeurnote=as.numeric(as.character(notesglobal$fba_valeurnote))
  
  choix=tk_select.list(c("oui","non"),preselect="non",multiple=FALSE
                      ,title="passage a des notes positives ?")
  if  (choix=="oui") {
  source("EDAcommun/prg/barrages/funmodifnoteglobal.r")
  notesglobal=fumodifnoteglobal(notesglobal)
  }
  if (class(notesglobal)!="data.frame") stop("problème au chargement de la vue v_ouv_fba")
  sql=paste("select * from v_ouv_nao")
  suprglobal=fn_sql_0(sql,baseODBC=baseODBCbar,uid=uid,pwd=pwd)[[1]]
  suprglobal=killfactor(suprglobal)
  if (class(suprglobal)!="data.frame") stop("problème au chargement de la vue v_ouv_nao")
  sql=paste("select * from v_ouv_den")
  denglobal=fn_sql_0(sql,baseODBC=baseODBCbar,uid=uid,pwd=pwd)[[1]]
  if (class(denglobal)!="data.frame") stop("problème au chargement de la vue v_ouv_den")
  denglobal$den_denivele=as.numeric(as.character(denglobal$den_denivele))
  denglobal$den_denivele[denglobal$den_denivele==-98]=NA
  denglobal=killfactor(denglobal)
  sql=paste("select * from v_ouv_passe")
  passeglobal=fn_sql_0(sql,baseODBC=baseODBCbar,uid=uid,pwd=pwd)[[1]]
   if (class(passeglobal)!="data.frame") stop("problème au chargement de la vue v_ouv_passe")
  
  passeglobal$fba_valeurnote[passeglobal$fba_valeurnote<(-10)]<-NA
  passeglobal$fba_valeurnote[passeglobal$fba_valeurnote>(10)]<-NA
  passeglobal=passeglobal[passeglobal$fba_valeurnote<3,]
  passeglobal=killfactor(passeglobal)
 # jointure des scores avec les dénivelés pour recréer les scores
 
 # Les traitements sur la Loire permettent de recalculer le score ("score2"=expertise-hauteur+ denivelée)
# La note de hauteur est recalculée par rapport au denivelé


  
   notesglobal1=merge(denglobal, notesglobal, by = "ouv_id")
  # Correction des scores sur la Loire
  # toutes les notes ont été passées en expertise
  # table dont les lignes (score2) vont devoir être rajoutés à notesglobal
  index=as.character(notesglobal1$ouv_zone_geo)=="BV Loire" & notesglobal1$fba_tyn_typenote=="EXPERTISE"
  notesglobalscore2=notesglobal1[index,]
  rm(notesglobal1)
  notesglobalscore2$fba_valeurnote[notesglobalscore2$fba_valeurnote<(-10)]<-NA
  notesglobalscore2$fba_valeurnote[notesglobalscore2$fba_valeurnote>10]<-NA  
  # passage à des valeurs positives  (c'est le traitement que nous avons fait avec Gaelle
  # comme score = hauteur+BERGE+DIVERSITE+PROFIL+RUGOSITE et qu'il faut ajouter c(0.5,1,1,1) pour passer à des notes positives
  # j'ajoute 3.5
  notesglobalscore2$fba_valeurnote=notesglobalscore2$fba_valeurnote+3.5
  notesglobalscore2$fba_tyn_typenote="SCORE2"
  
  notesglobalscore2$haut=NA
  notesglobalscore2[notesglobalscore2$den_denivele<=0.5 & !is.na(notesglobalscore2$den_denivele),"haut"]<-1
  notesglobalscore2[notesglobalscore2$den_denivele>0.5 & notesglobalscore2$den_denivele<=1& !is.na(notesglobalscore2$den_denivele),"haut"]<-2
  notesglobalscore2[notesglobalscore2$den_denivele>1 & notesglobalscore2$den_denivele<=2& !is.na(notesglobalscore2$den_denivele),"haut"]<-3
  notesglobalscore2[notesglobalscore2$den_denivele>2 &!is.na(notesglobalscore2$den_denivele),"haut"]<-4
  
  #pour voir le résultat de l'opération qui suit décommenter (fba_valeur_note est remplacé par la nouvelle valeur)
#  tt=round(notesglobalscore2$fba_valeurnote-notesglobalscore2$haut+ notesglobalscore2$den_denivele,2)
#  ttt=cbind("valeurnote"=notesglobalscore2$fba_valeurnote,"result"=tt,"hauteur"=notesglobalscore2$haut,"denivelé"=notesglobalscore2$den_denivele)
#  fix(ttt)
  # la valeur mini est maintenant 1.65 (j'ai modifié toutes les notes pour ramener à des valeurs >0)
  notesglobalscore2$fba_valeurnote= 
  round(notesglobalscore2$fba_valeurnote-notesglobalscore2$haut+ notesglobalscore2$den_denivele,2)
# ajout de ces lignes (sans la dernière colonne hauteur) à la table notes
notesglobal=rbind(notesglobal,notesglobalscore2[,-((ncol(notesglobalscore2)-1):ncol(notesglobalscore2))])
   # import = 
import=notesglobalscore2[,c("fba_id","fba_ouv_id","fba_tax_code","fba_valeurnote","fba_tyn_typenote",
           "fba_datedebut","fba_datefin" ,"fba_commentaire")]
           hist(import$fba_valeurnote)
   import$fba_id=(1:nrow(import))+9172
hist(import$fba_valeurnote,breaks=40)
hist(import$fba_valeurnote,xlim=c(0,20))
   channel <-odbcConnect(baseODBCbar,uid ,pwd ,case = "tolower",believeNRows = FALSE)        
  sqlSave(channel, import, tablename = "t_franchisbar_fba",rownames = FALSE , fast = FALSE)        
   odbcClose(channel)
   
write.table(import, file="EDAcommun/sql/t_franchisbar_fbapierre")

#canal=odbcConnectAccess("EDAcommun/data/Cedric_bd1.mdb")
#barrages_france=sqlFetch("channel"=canal,"new_obstacles_uniques")
#write.table(
#                    barrages_france[,c(
#                     "X","Y", "ID_final", "ID_base_new", "Code_ouvrage", "Bassin" ,                      
#                    "Auteur", "Nom_obstacle","X_proj", "Y_proj" ,"hauteur_chute" , "cours_eau", 
#                    "Id_BDCARTHAGE", "Id_BDCARTHAGE_Noeud_Initial","Id_BDCARTHAGE_Noeud_Final",    
#                    "Code_Hydrographique","Toponyme1","Code_Entité_Surfacique","Code_Hydrographique_Cours_Eau" "PkHg_Point"                    "Dist_Pt_Pro" "X","Y","ID_final","Bassin","hauteur_chute","Id_BDCARTHAGE","Id_BDCARTHAGE_Noeud_Initial","Id_BDCARTHAGE_Noeud_Final")],
#                  dec=".",quote=TRUE,
#                  file="C:/temp/t_obstaclefr_ofr1.csv",sep=";",row.names=FALSE,col.names=FALSE,eol="\n"
#                  )
#odbcClose(canal)
#
#noeudglobal=killfactor(noeudglobal)
## source("corresp_barrages.r")
##chargement de barglobal    (Le fichier de base créé par Hélène)
#load("EDAcommun/data/liste_corresp_barrages.RData")
#
#

######################################################  
#TRAITEMENTS DES DONNES DE GAELLE
######################################################  
    # on est passé à des notes positives
notesglobal[notesglobal$fba_tyn_typenote=="SCORE2"&notesglobal$"ouv_zone_geo"=="Bretagne",]
    
source("EDAv0/prog/fntablenote.r")
tablenote<-as.data.frame(matrix(data=NA,nrow=1,ncol=10))
colnames(tablenote)=c("efface","denivele","hauteur", "profil","rugosite",
                          "berge","diversite","score","expertise","passe")
pechecourante=data.frame("OP_DATEDEBUT"=strptime("01/01/2006 00:00:00",format="%d/%m/%Y %H:%M:%S"))
barglobal=barglobal[barglobal$ouv_zone_geo=="Bretagne",]   

for (i in 1:nrow(barglobal)){
    progress(i, nrow(barglobal))
       tablenote[i,]<-fntablenote(
              ouv_id=as.character(barglobal$ouv_id[i]),
               tablenote,
               notesglobal,
               suprglobal,
               denglobal,
               pechecourante)
   rownames(tablenote)[i]=barglobal$ouv_id[i]
   } 
tablenote$score=rowSums(tablenote[,c("denivele","profil","rugosite","berge","diversite")],na.rm=T)
hist(tablenote$score,100)
sum(tablenote$efface, na.rm=TRUE)/nrow(tablenote)  # 26 % de barrages effacé
tablenote1<-tablenote   # sauv
#tablenote<-tablenote1
### Traitement des effacés et des passes


      vecteurNA=colSums(is.na(tablenote))
      # traitement des barrages effacés
      tablenote$efface[is.na(tablenote$efface)]=FALSE
      denivefface=  tablenote$denivele[  tablenote$efface]
      if (sum(denivefface[denivefface>0],na.rm=TRUE)>0) {
        warnings(paste("le denivelé des barrages effacés devrait être nul, barrages ",
                rownames(  tablenote[
                 tablenote$efface &   tablenote$denivele>0 & !is.na(  tablenote$denivele),])))
      }
      sum(tablenote$efface &   tablenote$denivele>0 & !is.na(  tablenote$denivele)&!is.na(  tablenote$efface))
      # 193 barrages effacés qui n'ont pas un dénivelé nul
      
      tablenote$denivele[tablenote$efface]=0

      # vecteur de réindexation (on vire les ouvrages de hauteur nulle)
      reindex= #& is.na(tablenote$denivele)
      tablenote[tablenote$denivele==0 & !is.na(tablenote$denivele) ,"score"]=0
      # pour virer les passes
      tablenote[tablenote$passe,"score"]=0

hist(tablenote$score,100)
# même structure que tout à l'heure mais beaucoup moins d'ouvrages

t_franchisbar_fba=data.frame(
      "fba_id"=seq(from=11473,by=1,length.out=nrow(tablenote)),
      "fba_ouv_id"=rownames(tablenote),
      "fba_tax_code"=rep(2038,nrow(tablenote)),
      "fba_valeur"=tablenote$score,
      "fba_typenote"=rep("SCORE2",nrow(tablenote)),
      "fba_datedebut"=rep(NA,nrow(tablenote)),
      "fba_datefin"=rep(NA,nrow(tablenote)))   
write.table(t_franchisbar_fba,file="EDAcommun/sql/t_franchisbar_fbapierremarrie.txt",sep=";",row.names=FALSE)
channel <-odbcConnect(baseODBCbar,uid ,pwd ,case = "tolower",believeNRows = FALSE)        
sqlSave(channel, t_franchisbar_fba, tablename = "franchisbar_pierremarie",rownames = FALSE , fast = TRUE)        
odbcClose(channel)
          
   

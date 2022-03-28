# Import_donnes_wama.R
# Author: cedric.briand
# ATTENTION LA BASE WAMA A ETE DEPLACEE SUR LE SERVEUR 
# LES VUES SONT DANS LA BASE EDA 2.2 dans le schéma base_mai
###############################################################################
if(!require("dplyr")) install.packages("dplyr") ; require("dplyr") # data treatment
if(!require("purrr")) install.packages("purrr") ; require("purrr") # data treatment
if(!require("purrrlyr")) install.packages("purrrlyr") ; require("purrrlyr") # data treatment
if(!require("sqldf")) install.packages("sqldf") ; require("sqldf") # database
if(!require("RPostgreSQL")) install.packages("RPostgreSQL") ; require("RPostgreSQL") # database
if(!require("stacomirtools")) install.packages("stacomirtools") ; require("stacomirtools") # stacomirtools
open_in_excel <- function(some_df){
  tFile<-paste("C:/temp/",gsub("\\\\","",tempfile(fileext=paste0(substitute(some_df), ".csv"),tmpdir="")),sep="")
  write.table(some_df, tFile, row.names=F, sep=";", quote=F)
  system(paste('open -a \"/ProgramData/Microsoft/Windows/Start Menu/Programs/Microsoft Office/Microsoft Excel 2010\"', tFile))
}
require(formatR) #tidy_source()
#######################################
# script R de calcul des données
#######################################

#voir sql_tests_bd_aggreg_2017.sql pour scripts exploratoires


obj<-ls(all=TRUE)
obj<-obj[!obj%in%c("passworddistant","passwordlocal")]

rm(list=obj) # nettoyage complet sauf passwords
getUsername <- function(){
  name <- Sys.info()[["user"]]
  return(name)
}

if(getUsername() == 'cedric.briand') setwd("C:/workspace/EDA/")

options(sqldf.RPostgreSQL.user = "postgres", 
	sqldf.RPostgreSQL.password = passwordlocal,
	sqldf.RPostgreSQL.dbname = "eda2.2",
	sqldf.RPostgreSQL.host = "localhost",
	sqldf.RPostgreSQL.port = 5432)


ddatawd<-"C:/workspace/EDAdata/rapport2.2.1/data/"
imgwd<-"C:/workspace/EDA/sweave/images/"
edawd="C:/workspace/EDA/"
wd<-getwd()


# ====REQUETE DE CREATION DES VUES ET CHARGEMENT =====================
sqldf("DROP VIEW if exists base_mai.vue_operation_anguille;
        CREATE  VIEW base_mai.vue_operation_anguille AS (
          
        SELECT id_libelle_wama_objectif as op_cd_objectifpeche, -- TODO trouver
        case 	when operation.id_wama_methode_prospection = 114 then 847 -- ambiance
	        when operation.id_wama_methode_prospection = 116 then 851 -- autre
	        when operation.id_wama_methode_prospection = 124 then 843 -- complète
	        when operation.id_wama_methode_prospection = 119 then 848 -- stratifiée par EPA / EPA
	        when operation.id_wama_methode_prospection = 120 then 846 -- statifiée par faciès/ faciès
	        when operation.id_wama_methode_prospection = 121 then 845 -- Partielle sur berge 
	        when operation.id_wama_methode_prospection = 122 then 844 -- Partielle sur toute la largeur
	        when operation.id_wama_methode_prospection = 115 then 850 -- Partielle sur toute la largeur
	        when operation.id_wama_methode_prospection = 118 then 1611 -- Stratifiée par point (grand milieu)
	        when operation.id_wama_methode_prospection = 117 then 849 -- traits / stratifiée par traits
        end as op_cd_methodeprospection, 
        case    when operation.id_wama_moyen_prospection = 126 then 852 -- non renseigné
	        when operation.id_wama_moyen_prospection = 127 then 853 --  a pied 
	        when operation.id_wama_moyen_prospection = 128 then 854 -- en bateau
	        when operation.id_wama_moyen_prospection = 125 then 855 -- mixte (à cheval!)
        end as op_cd_moyenprospection,
        operation.code_operation AS op_numero,
        operation.id_national_operation, -- celui là le je le rajoute car c'est l'identifiant dans les tables poissons, à virer
        extract(year from date_operation) as annee,
        date_operation as op_datedebut,
        NULL as op_listeespecescibles, -- !! PAS TROUVE
        case when longueur_pechee=999 then NULL else longueur_pechee end as op_longueur,
        sub_nbrpassage.op_nbrpassage as op_nbrpassage, 
        (coalesce(operation.nb_points_representatifs,0)+coalesce(nb_points_complementaires,0)) as op_nbrsondage, --verifier ?
        case when largeur_lame_d_eau=999 then NULL else largeur_lame_d_eau end as op_cs_largeurlameeau,
        surface_calculee as op_surfaceechantillon,
         NULL as st_id, -- REM je suppose que celui là c'était un code bd_map.
         station.code_sandre_station as st_codecsp,   -- De toutes façons c'est celui là que j'utilise        
        nom_wama_point as st_lieudit,-- REM station.nom pas cohérent avec le lieu dit de bd_map, c'est plus le nom de la station ici   
         -- pour les coordonnées je prends d'abord wama, puis sandre (si wama est null ou -9 mais quand sandre !=0), puis bd_carthage    
         case  when x_l93_wama is not null 
		and x_l93_wama!=(-9)::double precision 
		then x_l93_wama
               when (x_l93_wama is null or x_l93_wama=(-9)::double precision) and 
		x_l93_sandre	is not null and
	    x_l93_sandre!=0 
	    then x_l93_sandre
               when (x_l93_wama is null or x_l93_wama=(-9)::double precision) and 
	    (x_l93_sandre is null or x_l93_sandre=0) 
	    then x_l93_bd_carthage
         end as st_abcisse,  
         case  when y_l93_wama is not null 
		and y_l93_wama!=(-9)::double precision 
		then y_l93_wama
               when (y_l93_wama is null or y_l93_wama=(-9)::double precision) and 
		y_l93_sandre	is not null and
	    y_l93_sandre!=0 
	    then y_l93_sandre
               when (y_l93_wama is null or y_l93_wama=(-9)::double precision) and 
	    (y_l93_sandre is null or y_l93_sandre=0) 
	    then y_l93_bd_carthage
         end as st_ordonnee
         FROM base_mai.station 
         JOIN base_mai.point_prelevement_metier on point_prelevement_metier.code_sandre_station=station.code_sandre_station
         JOIN base_mai.operation ON point_prelevement_metier.id_point_metier = operation.id_point_metier     
             -----------------------------------------------------
             -- Premier objectif de pêche
             -- ci dessous il peut y avoir des doublons, cette reguete ne renvoit que le premier code de la liste
             -- voir TRAVAIL SUR LES OBJECTIFS OPERATION pour comprendre
             ------------------------------------------------------------
          LEFT JOIN 
	    (
	    SELECT distinct on (id_national_operation) *  from 
		(SELECT * from 
		base_mai.objectifs_operation
		ORDER BY id_national_operation,objectifs_operation
		) AS sub_objectifs_ordonnes
	    ) AS sub_objectifs_distincts     
             ON operation.id_national_operation=sub_objectifs_distincts.id_national_operation
             ---------------------------------------------------------------
             -- Nombre de passage
             -- calcul du nombre de passage, on fait l'hypothèse qu'il n'y a pas eu de passage sans poissons dans la base
             -- les nb de passages de wama ne sont pas reportés dans la base temporaire.
             -----------------------------------------------------------------
           LEFT JOIN 
	    (
		SELECT max(num_passage) as op_nbrpassage, id_national_operation 
		FROM base_mai.lots_poissons 
		GROUP BY id_national_operation 
	    ) AS sub_nbrpassage	
             ON sub_nbrpassage.id_national_operation=sub_objectifs_distincts.id_national_operation
              );--12285  
        ")

ope<-sqldf("select * from base_mai.vue_operation_anguille")


sqldf("CREATE OR REPLACE VIEW base_mai.vue_passage_anguille as (
        SELECT sub_effectif.id_national_operation,nbp1,nbp2,nbp3, ot_effectif FROM (
	        -- tous les passages	
		select sum(effectif_lot) as ot_effectif, id_national_operation
		from base_mai.lots_poissons 
		where code_sandre_taxon='2038'
		group by id_national_operation 
	        ) AS sub_effectif
	        FULL OUTER JOIN (
	        -- passage 1
		select sum(effectif_lot) as nbp1, id_national_operation
		from base_mai.lots_poissons 
		where code_sandre_taxon='2038'
		and num_passage=1
		group by id_national_operation
	        ) AS sub_nbp1
	        ON sub_effectif.id_national_operation=sub_nbp1.id_national_operation
	        FULL OUTER JOIN (
	        -- passage 2
		select sum(effectif_lot) as nbp2, id_national_operation
		from base_mai.lots_poissons 
		where code_sandre_taxon='2038'
		and num_passage=2
		group by id_national_operation 
	        ) AS sub_nbp2
	        ON sub_effectif.id_national_operation=sub_nbp2.id_national_operation
	        FULL OUTER JOIN (
	        --passage 3
	        select sum(effectif_lot) as nbp3, id_national_operation
		from base_mai.lots_poissons 
		where code_sandre_taxon='2038'
		and num_passage=3
		group by id_national_operation 
	        ) AS sub_nbp3
	        ON sub_effectif.id_national_operation=sub_nbp3.id_national_operation
	        ); --5626 lignes")


pass <- sqldf("select * from base_mai.vue_passage_anguille")
#head(pass)
# ====CALCUL DES DENSITES CARLE ET STRUBB AVEC FSA =====================
require(FSA)
pass$NCS <- NA
pass$LCI <- NA
pass$UCI <- NA
pass$p <- NA
pass$pzip<-NA
pass$LCIzip<-NA
pass$UCIzip<-NA
pass$nbp1[is.na(pass$nbp1)]<-0
pass$nbp2[is.na(pass$nbp2)]<-0
pass$nbp3[is.na(pass$nbp3)]<-0
str(pass)
for (i in 1:nrow(pass)){
  if (!is.na(pass$nbp2[i])){
	if (is.na(pass$nbp3[i])){
	  if (pass$nbp2[i]<pass$nbp1[i]){
		p<-removal(c(pass$nbp1[i],pass$nbp2[i]),method="Zippin")
		pass$Nzip[i]<-p$est["No"]
		pass$pzip[i]<-p$est["p"]
		pass$LCIzip[i]<-confint(p)[1,1]
		pass$UCIzip[i]<-confint(p)[1,2]	
	  } else {
		pass$Nzip[i]<-NA
	  }
	} else{
	  p<-removal(c(pass$nbp1[i],pass$nbp2[i],pass$nbp3[i]),method="Zippin")
	  pass$Nzip[i]<-p$est["No"]
	  pass$pzip[i]<-p$est["p"]
	  pass$LCIzip[i]<-confint(p)[1,1]
	  pass$UCIzip[i]<-confint(p)[1,2]
	}		
  }
}
for (i in 1:nrow(pass)){
  if (!is.na(pass$nbp2[i])){
	p<-removal(c(pass$nbp1[i],pass$nbp2[i]),method="CarleStrub")
	pass$NCS[i]<-p$est["No"]
	pass$p[i]<-p$est["p"]
	pass$LCI[i]<-confint(p)[1,1]
	pass$UCI[i]<-confint(p)[1,2]
	
  } else {pass$NCS[i]<-NA
  }
}
# Jointure du tableau operation et des effectif par passage
#
opas<-merge(ope,pass,by="id_national_operation",all.x=TRUE,all.y=FALSE)
# nrow(pas) 5626 nrow(ope) 12285 nrow(opas) 12285 
opas$densCS<-opas$NCS/(opas$op_cs_largeurlameeau*opas$op_longueur)
opas$densZip<-opas$Nzip/(opas$op_cs_largeurlameeau*opas$op_longueur)
# efficacite
opas$eff=opas$nbp1/opas$NCS # Effectif du premier passage divisé par le nombre total trouvé


# ==========CALCUL DE LA STRUCTURE EN TAILLE ================
# Récupération des données de taille calcul de la structure en taille
########################## LOTS N - (N+)########################

seq_cut<-seq(from=10,to=1300,by=10)
lotN<-sqldf("
         select 
         id_national_operation, 
         id_mesure_individuelle,
         lots_poissons.id_lot_poissons,
         taille_poisson,
         poids_poisson,
         mesure_reelle,
         effectif_lot
         from base_mai.lots_poissons 
         join base_mai.mesure_individuelle on mesure_individuelle.id_lot_poissons=lots_poissons.id_lot_poissons 
         where code_sandre_taxon='2038' 
         and type_lot='N+'
         ;")
hist(lotN$taille_poisson)
range(lotN$taille_poisson)
lotN$taille_poisson[lotN$taille_poisson<50]
lotN[lotN$taille_poisson==1,] # tout pourri (1 et -9 pour le poids, mesure reelle TRUE)
lotN[lotN$id_lot_poissons==102134,] # 9 poissons entre 165 et 510 plutot 300-510
lotN[lotN$taille_poisson==1,"taille_poisson"]<-400

lotN[lotN$taille_poisson==5.12,]
lotN[lotN$id_lot_poissons==223256,]
lotN[lotN$taille_poisson==5.12,"taille_poisson"]<-512
# je corrige
lotN$taille_poisson[lotN$taille_poisson<50]<-lotN$taille_poisson[lotN$taille_poisson<50]*10
lotN$taille_poisson[lotN$taille_poisson>1000]
lotN[lotN$taille_poisson==1530,]
lotN[lotN$taille_poisson==1200,]
lotN[lotN$id_lot_poissons==221744,] # 4 très grosses anguilles ?
lotN[lotN$id_lot_poissons==149723,]# le poids est aussi très grand, ça ne peut pas être une anguille
lotN<-lotN[lotN$id_mesure_individuelle!= 2292006,]# le poids est aussi très grand, ça ne peut pas être une anguille

# coupure par 10 mm
lotN$classtail10<-cut(lotN$taille_poisson, breaks= seq_cut,right=FALSE)

########################## LOTS I #########################

lotI<-sqldf("
        select 
        id_national_operation, 
        id_mesure_individuelle,
        lots_poissons.id_lot_poissons,
        taille_poisson,
        poids_poisson,
        mesure_reelle,
        effectif_lot
        from base_mai.lots_poissons 
        join base_mai.mesure_individuelle on mesure_individuelle.id_lot_poissons=lots_poissons.id_lot_poissons 
        where code_sandre_taxon='2038' 
        and type_lot='I'
        ;")

hist(lotI$taille_poisson)
range(lotI$taille_poisson)
lotI$taille_poisson[lotI$taille_poisson<50]
lotI[lotI$taille_poisson==44,] # tout pourri (1 et -9 pour le poids, mesure reelle TRUE)
lotI[lotI$id_lot_poissons==72710,] # On a vraiment des petites 
# je corrige
lotI[lotI$taille_poisson==44,"taille_poisson"]<-74 # touche au dessus du 4

# coupure par 10 mm
lotI$classtail10<-cut(lotI$taille_poisson, breaks= seq_cut,right=FALSE)

######################### LOTS L #########################
lotL <- sqldf("
        select 
        id_national_operation, 
        id_mesure_individuelle,
        lots_poissons.id_lot_poissons,
        taille_poisson,
        poids_poisson,
        mesure_reelle,
        effectif_lot
        from base_mai.lots_poissons 
        join base_mai.mesure_individuelle on mesure_individuelle.id_lot_poissons=lots_poissons.id_lot_poissons 
        where code_sandre_taxon='2038' 
        and type_lot='L'
        ;")
# le reclassement a déjà été effectué
hist(lotL$taille_poisson)
range(lotL$taille_poisson)
lotL$taille_poisson[lotL$taille_poisson < 50]
lotL[lotL$taille_poisson == 41, ]


lotL[lotL$id_lot_poissons == 30975, ]  # On a vraiment des petites 
# je corrige
lotL[lotL$taille_poisson == 45, "taille_poisson"] <- 75
lotL[lotL$taille_poisson == 41, "taille_poisson"] <- 71  # un doigt qui a glissé


# coupure par 10 mm
lotL$classtail10<-cut(lotL$taille_poisson, breaks= seq_cut,right=FALSE)

######################### LOTS G #########################
lotG <- sqldf("
        select 
        id_national_operation, 
        id_mesure_individuelle,
        lots_poissons.id_lot_poissons,
        taille_poisson,
        poids_poisson,
        mesure_reelle,
        effectif_lot
        from base_mai.lots_poissons 
        join base_mai.mesure_individuelle on mesure_individuelle.id_lot_poissons=lots_poissons.id_lot_poissons 
        where code_sandre_taxon='2038' 
        and type_lot='G'
        ;")
# hist(lotL$taille_poisson)
range(lotG$taille_poisson) # OK

# coupure par 10 mm
lotG$classtail10<-cut(lotG$taille_poisson, breaks= seq_cut,right=FALSE)

############################## CALCUL FINAL ###############################
lot <- rbind(lotN,lotI,lotL,lotG)
fun = function(X) {
  h = hist(x = X, breaks = c(0, 150, 300, 450, 600, 750, 1300), plot = FALSE, right = FALSE)
  v = h$counts  # comptage des éléments par classe
  return(v)
}
# plutot que la classe, je veux la taille arrondie à 10 cm
# seq_cut est la séquence qui forme les elements de la classe
lot$t <- seq_cut[as.numeric(lot$classtail10)]
# pour vérifier
hist(lot$t)
range(lot$t)
lot[is.na(lot$t), ]
# ci dessous on coupe chaque groupe 'id_national_operation', produit une liste,
# on récupère cette liste à l'intérieur on en refait un dataframe, puis on
# recolle le début (les opération) et la fin (la matrice des structures en
# taille)
freq_taille <- select(lot, id_national_operation, t) %>% slice_rows("id_national_operation") %>% 
    by_slice(map, fun, .to = "ls_str")
freq_taille2 <- as.data.frame(matrix(unlist(freq_taille$ls_str), ncol = 6, byrow = TRUE))
dftail <- cbind(freq_taille[, c(1)], freq_taille2)

# ci dessous fonction pour faire l'histogramme des valeurs


colnames(dftail)[c(2:7)]<-c("150",paste(c(150,300,450,600),"_",c(300,450,600,750),sep=""),">750")
dftail$effectif_total_reclasse <- rowSums(dftail[2:7])

wama<-merge(opas,dftail,by="id_national_operation",all.x=TRUE,all.y=FALSE)
wama$ot_effectif
#
#ex(wama[wama$effectif_total_reclasse!=wama$ot_effectif&!is.na(wama$effectif_total_reclasse),])
# deux stations en 2005 je ne vais pas m'énerver
#colnames(wama)





funremplace_val_manq_autres_stations=function(data,nomcolonnearemplacer,nomcolonnestation){
  # calcul des médianes sur toutes ope des stations
  med=tapply(data[,nomcolonnearemplacer],data[,nomcolonnestation],median,na.rm=TRUE)
  med=med[!is.na(med)]
  # recherche de la correpondance entre les numéros de station
  # des lignes sans valeur et les medianes
  index=match(as.numeric(as.character(data[,nomcolonnestation]))[is.na(data[,nomcolonnearemplacer])],as.numeric(names(med)))
  # quelles données sont remplacables
  index2=!is.na(index)
  print(paste("nombre de valeurs remplacées =", sum(!is.na(index))," sur",length(index)))
  data[,nomcolonnearemplacer][is.na(data[,nomcolonnearemplacer])][index2]<-med[index[index2]]
  return( data)
}

#remplace les surfaces manquantes
wama<-funremplace_val_manq_autres_stations(wama,"op_surfaceechantillon", "st_codecsp")
# [1] "nombre de valeurs remplacées = 473  sur 836"
#crée un champ effort pour relativiser le nb de poisson pris
# l'effort de pêche pour les pêches complètes est la surface de la station
# pêches completes (843)
##------------------------------- Petit bricolage des données -------------------------------------------
# manque deux op_cd_methodprospection

lesnumeros<-wama[is.na(wama$op_cd_methodeprospection),"op_numero"]
wama[wama$op_numero%in%lesnumeros,]
# recherche des lignes dans t_densite_final
datawd<-"C:/workspace/EDAdata"
load(paste(datawd,"/dataEDAcommun/t_densite_final23-juin-2014.Rdata",sep=""))
t_densite_final[t_densite_final$op_numero%in%lesnumeros,]
wama[wama$op_numero==79990003457,"op_cd_methodeprospection"]<-843 # pêche complete
wama[wama$op_numero==19010001759,"op_cd_methodeprospection"]<-843 # pêche complete ? Je ne sais pas en fait c'est en seine maritime, largeur 7,
# ça ressemble à la rivière d'à côté
wama[wama$op_cd_methodeprospection==843,"effort"]=wama[wama$op_cd_methodeprospection==843,"op_surfaceechantillon"]
# l'effort de pêche pour les pêches partielles sur berges correspond à deux fois la longueur #0,5m de la berge + 1,5m d'efficacité
wama[wama$op_cd_methodeprospection==845,"effort"]=wama[wama$op_cd_methodeprospection==845,"op_longueur"]*2 
# l'effort de pêche pour les pêches stratifiées par points correspond à la surface rapportée sur la station # (Belliard et al., 2007)	
wama[wama$op_cd_methodeprospection==1611,"effort"]=wama[wama$op_cd_methodeprospection==1611 ,"op_surfaceechantillon"] # (Belliard et al., 2007)
#NB : par points (grand milieu) : surface du point = 12.5 m²	

cols_to_apply <-c("ot_effectif",colnames(dftail)[2:7])
cols_to_change <- match(cols_to_apply,colnames(wama))
wama[,cols_to_change]<-lapply(wama[,cols_to_change],function(x) {x[is.na(x)]=0 ;return(x)})



# petit travail sur les catégories de lots pour voir
#lot_poisson <- sqldf("select * from base_mai.lots_poissons")
#tableau_N_typelot<-tapply(lot_poisson$effectif_lot,list(lot_poisson$id_national_operation,lot_poisson$type_lot),sum)
#tableau_N_typelot[is.na(tableau_N_typelot)] <- 0
#barplot(tableau_N_typelot)

wama$ot_estestime <- "O" # pas utilisé
wama$ot_effectifestim <- wama$NCS
wama$ot_efficacite <- wama$eff
wama$pa_effectif <- wama$nbp1

wama$'nbtotalclasstail' <- NA # pas utilisé
load(paste(datawd,"/dataEDAcommun/t_moyenprospection.Rdata",sep=""))
t_moyenprospection<-chnames(t_moyenprospection,"cd_libl","moyenprospection")
wama=merge(wama,t_moyenprospection,by="op_cd_moyenprospection",all.x=TRUE,all.y=FALSE)

#chargement des méthodes de prospection
load(paste(datawd,"/dataEDAcommun/methodeprospection.Rdata",sep=""))
methodeprospection<-chnames(methodeprospection,"cd_libl","methodeprospection")
wama=merge(wama,methodeprospection,by="op_cd_methodeprospection",all.x=TRUE,all.y=FALSE)

vec_col_t_densite_final <-
    c(
        'op_cd_objectifpeche',
        'op_cd_methodeprospection',
        'op_cd_moyenprospection',
        'op_numero',
        'annee',
        'op_datedebut',
        'op_listeespecescibles',
        'op_longueur',
        'op_nbrpassage',
        'op_nbrsondage',
        'op_cs_largeurlameeau',
        'op_surfaceechantillon',
        'st_id', 
        'st_codecsp',
        'st_lieudit', 
        'st_abcisse',
        'st_ordonnee',
        'ot_effectif',
        'ot_effectifestim',
        'ot_efficacite',
        'ot_estestime',
        'pa_effectif',
         '150',
        '150_300',
        '300_450',
        '450_600',
        '600_750', 
        'nbtotalclasstail',
        'moyenprospection',
        'methodeprospection',      
        'effort',
        '>750')
which(!vec_col_t_densite_final%in%colnames(wama))
t_densite_final_2017<-wama[,vec_col_t_densite_final]
which(!vec_col_t_densite_final%in%colnames(t_densite_final))    
#vec_col_t_densite_final[c(7)]
#vec_col_t_densite_final[c(29,30,32)]
 # jonction avec l'ancien tableau de données
load(paste(datawd,"/dataEDAcommun/t_densite_final23-juin-2014.Rdata",sep=""))
test <- as.numeric(t_densite_final_2017$op_numero)%in%t_densite_final$op_numero
table(test,t_densite_final_2017$annee)

t_densite_final<-rbind(t_densite_final_2017[!test,],t_densite_final)
save(t_densite_final, file=str_c(datawd,"/dataEDAcommun/t_densite_final26_oct_2017.Rdata"))

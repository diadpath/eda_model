#aggrégation des données de base pour former un unique jeu de données

#chargement de BDMAP et mise en forme
load(paste(datawd,"/dataEDAcommun/t_densite17-juillet.Rdata"))

#chargement des moyens de prospection
load(paste(datawd,"/dataEDAcommun/t_moyenprospection.Rdata"))
t_densite=merge(t_densite,t_moyenprospection,by.x="OP_CD_MOYENPROSPECTION",by.y="OP_CD_MOYENPROSPECTION")

#chargement des méthodes de prospection
load(paste(datawd,"/dataEDAcommun/methodeprospection.Rdata"))
t_densite=merge(t_densite,methodeprospection,by.x="OP_CD_METHODEPROSPECTION",by.y="OP_CD_METHODEPROSPECTION")

 load("EDAcommun\\data\\BDMAP\\t_objectifpeche.Rdata")
 t_densite=merge(t_densite,t_objectifpeche ,by.x="OP_CD_OBJECTIFPECHE",by.y="OP_CD_OBJECTIFPECHE")

#pour s'assurer que le code CSP est bien en character
vclasse="character"
names(vclasse)="ST_CODECSP"
#chargement du contexte
contxt=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_contexte.txt",header=TRUE,sep="\t",colClasses=vclasse)

#chargement de la distance source
source=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_distancesource.txt",header=TRUE,sep="\t",dec=",",colClasses=vclasse)
source$distance_source_station=source$MEAS

#chargement des barrages

barrages=read.table("EDALB/data/noeud_2km/noeud_source_bar4_pred.txt",header=TRUE,sep=" ")

#merge(bar4,troncons_source,by.x="Id_BDCARTHAGE",by.y="nouveau_noeud_aval",suffixes=c("","TR"))


#chargement des températures
temperatureBio01=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_temperatureBio01.txt",header=TRUE,sep="\t",colClasses=vclasse)
temperatureBio01$bio01=temperatureBio01$RASTERVALU
temperatureBio08=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_temperatureBio08.txt",header=TRUE,sep="\t",colClasses=vclasse)
temperatureBio08$bio08=temperatureBio08$RASTERVALU
temperatureBio09=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_temperatureBio09.txt",header=TRUE,sep="\t",colClasses=vclasse)
temperatureBio09$bio09=temperatureBio09$RASTERVALU
temperatureBio10=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_temperatureBio10.txt",header=TRUE,sep="\t",colClasses=vclasse)
temperatureBio10$bio10=temperatureBio10$RASTERVALU
temperatureBio11=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_temperatureBio11.txt",header=TRUE,sep="\t",colClasses=vclasse)
temperatureBio11$bio11=temperatureBio11$RASTERVALU

temperature=merge(temperatureBio01,temperatureBio08,by="ST_CODECSP",suffixes=c("",".y"))
temperature=merge(temperature,temperatureBio09,by="ST_CODECSP",suffixes=c("",".y"))
temperature=merge(temperature,temperatureBio10,by="ST_CODECSP",suffixes=c("",".y"))
temperature=merge(temperature,temperatureBio11,by="ST_CODECSP",suffixes=c("",".y"))

temperature=temperature[,c("ST_CODECSP","bio01","bio08","bio09","bio10","bio11")]

#chargement des altitudes et pentes
altitude=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_altitude.txt",header=TRUE,sep="\t",colClasses=vclasse)
altitude$altitude=altitude$RASTERVALU
pente=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_pentepourcentage.txt",header=TRUE,sep="\t",colClasses=vclasse)
pente$pente=pente$RASTERVALU                         
alt_pente=merge(altitude,pente,by="ST_CODECSP",suffixes=c("",".y"))

#chargement des distances mer
dist_mer=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_distancemer.txt",header=TRUE,sep="\t",colClasses=vclasse)
dist_mer$distance_mer=dist_mer$MEAS

#chargement des distances mer
dist_source=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_distancesource.txt",header=TRUE,sep="\t",colClasses=vclasse)
dist_source$distance_source=dist_source$MEAS

#chargement des pêcheurs amateurs
peche_am=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_pecheamateur.txt",header=TRUE,sep="\t",colClasses=vclasse)

#chargement des pêcheurs pro
peche_pro=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_pechepro2.txt",header=TRUE,sep="\t",colClasses=vclasse)

#chargement pêche civelle
peche_civelle=read.table("EDALB/data/extraction_parametre_Marion/station_v2LB_pechecivelle.txt",header=TRUE,sep="\t",colClasses=vclasse)
peche_civelle$civelle_pro=peche_civelle$profession
peche_civelle$civelle_amateur=peche_civelle$amateur

#fonction pour virer les doublons ou triplons
f_station=function(x)
{
  st_doublon=table(x$ST_CODECSP)
  st_unique=names(st_doublon[st_doublon==1])
  return(x[x$ST_CODECSP %in% st_unique,])
}

#aggrégation
total=merge(t_densite,temperature,by="ST_CODECSP")
#total=merge(total,source,by="ST_CODECSP")
total=merge(total,contxt,by="ST_CODECSP")
total=merge(total,alt_pente,by="ST_CODECSP")
total=merge(total,f_station(dist_mer),by="ST_CODECSP")
#total=merge(total,dist_source,by="ST_CODECSP")
total=merge(total,peche_am,by="ST_CODECSP")
total=merge(total,peche_pro,by="ST_CODECSP")
total=merge(total,peche_civelle,by="ST_CODECSP")

#chargements des tronçons
troncons_source=read.table("EDAcommun/data/amorce_mer/bassin final/source/troncon_parcouru_source.txt",header=TRUE,sep="\t")
#
#total=merge(total,troncons_source,by.x="ID_TRHYD.x",by.y="Id_BDCARTHAGE")
#
#total=merge(total,barrages,by.x="nouveau_noeud_aval",by.y="Id_BDCARTHAGE")
#

#formatage des noms des champs

total$code_station=total$ST_CODECSP
total$code_operation=total$OP_NUMERO
total$date=total$OP_DATEDEBUT
total$annee=total$ANNEE
total$methode_prospection=total$CD_LIBL.y
total$moyen_prospection=total$CD_LIBL.x
total$cgenelin=total$CGENELIN.x
total$objectif_peche=total$CD_LIBL
total$longueur_station=total$OP_LONGUEUR
total$largeur_station=total$OP_CS_LARGEURLAMEEAU
total$profondeur=total$OP_CS_PROFMOYEN
total$surface_station=total$OP_SURFACEECHANTILLON
total$nbr_passage=total$OP_NBRPASSAGE
total$effectif=total$ot_effectif
total$estime=total$ot_effectifESTIM
total$domaine_piscicole=total$domaine
total$qualite_ROM_2002=total$ETAT2002
total$X=total$X.x
total$Y=total$Y.y
total$pro_fluviaux=total$pro_long
total$noeud_mer=total$noeud_mer.x
total$bassin = total$bassin.x
total$domaine_piscicole=total$DOMAINE
total$qualite_ROM_2002=total$ETAT2002
total$nb_150=total$"150"
total$nb_150_300=total$"150_300"
total$nb_300_450=total$"300_450"
total$nb_450_600=total$"450_600"
total$nb_600_750=total$"600_750"
total$nb_750_900=total$"750_900"
total$nb_900=total$"900"
total$distance_mer=total$distance_mer.x

#"X","Y","noeud_mer","bassin","distance_source","nb_barrages"
#simplifie le jeu de données pour n'avoir que les champs nécessaire
ers_full=total[,c("code_station","code_operation","date","annee","methode_prospection","moyen_prospection","objectif_peche","longueur_station","largeur_station","surface_station","profondeur","effectif","estime","nb_150","nb_150_300","nb_300_450","nb_450_600","nb_600_750","nb_750_900","nb_900","bio01","bio08","bio09","bio10","bio11","altitude","pente","amat_ligne","amat_engin","distance_mer","domaine_piscicole","cgenelin","qualite_ROM_2002","pro_fluviaux","civelle_pro","civelle_amateur")]

save(ers_full,file="EDALB/data/extraction_parametre_Marion/jeu_donnee_complet.RData")

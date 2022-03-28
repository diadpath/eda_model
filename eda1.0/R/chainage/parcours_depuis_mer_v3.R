# Nom fichier :        parcours_depuis_mer_v3.R
# Projet :             EDA/EDAcommun
# Version :            3.0
# Organisme :          ONEMA
# Auteur :             Laurent Beaulaton
# Contact :            laurent.beaulaton@onema.fr
# Date de creation :    30/03/2009 09:52:56
# Description :         parcours du réseau depuis la mer pour le calcul des distances mer (et BV)
# Data needed
# Packages needed :     
# remarques : v3 avec BDCarthage 2008 et utilisation des zone hydro, ..., Cogepomi
#
#**********************************************************************

############
#### chargement des données
#troncons_coursdo=read.table("EDAcommun/data/chainage/parcours_mer_v3/donnees de base/troncons_coursdo.txt",header=TRUE,sep=";",as.is=TRUE)
#troncons_zhyd=read.table("EDAcommun/data/chainage/parcours_mer_v3/donnees de base/troncons_zhyd.txt",header=TRUE,sep=";",as.is=TRUE)
#noeuds_mer=read.table("EDAcommun/data/chainage/parcours_mer_v3/donnees de base/noeuds_mer.txt",header=TRUE,sep=";",as.is=TRUE)
#noeuds_zhyd=read.table("EDAcommun/data/chainage/parcours_mer_v3/donnees de base/noeuds_zhyd.txt",header=TRUE,sep=";",as.is=TRUE)
#noeuds_cogepomi=read.table("EDAcommun/data/chainage/parcours_mer_v3/donnees de base/noeuds_cogepomi.txt",header=TRUE,sep=";",as.is=TRUE)
#
#### mise en forme des données
## construction de la table cogepomi
#cogepomi=read.table("EDAcommun/data/chainage/parcours_mer_v3/donnees de base/cogepomi.txt",header=TRUE,sep=";",as.is=TRUE)
#cogepomi$index=1:dim(cogepomi)[1]
## construction de la table region
#region=read.table("EDAcommun/data/chainage/parcours_mer_v3/donnees de base/rhyd.txt",header=TRUE,sep=";",as.is=TRUE)
#region$index=1:dim(region)[1]
## construction de la table secteur
#secteur=read.table("EDAcommun/data/chainage/parcours_mer_v3/donnees de base/shyd.txt",header=TRUE,sep=";",as.is=TRUE)
#secteur$index=1:dim(secteur)[1]
## construction de la table sous_secteur
#sous_secteur=read.table("EDAcommun/data/chainage/parcours_mer_v3/donnees de base/sshyd.txt",header=TRUE,sep=";",as.is=TRUE)
#sous_secteur$index=1:dim(sous_secteur)[1]
## construction de la table zone hydrographique
#zone_hydro=unique(data.frame(ZHYD=noeuds_zhyd$ZONHYDRO,libelle=noeuds_zhyd$LIBELLE))
#zone_hydro$index=1:dim(zone_hydro)[1]
##construction de la table noeuds
#noeuds=merge(noeuds_mer[,c("ID_SOM","SITUATION","DMER")],noeuds_zhyd[,c("ID_SOM","ZONHYDRO","SSHYD","SHYD","RHYD","Distance")],by="ID_SOM")
#noeuds=merge(noeuds,noeuds_cogepomi[,c("ID_SOM","CODE_REGIO")],by="ID_SOM",all=TRUE)
##!!!!!!!!!!!!!!! 9 pas de cogepomi !!!!!!!!!!!!!!!
##noeuds[is.na(noeuds$CODE_REGIO),]
##200019151 --> RM
##300000278 --> SN
##300019430 --> SN
##300019753 --> SN
##300037613 --> SN
##401001365 --> B
##401001392 --> B
##429000946 --> L
##432001752 --> L
#noeuds$index=1:dim(noeuds)[1]
##construction de la table troncon
#troncons=merge(troncons_coursdo[,c("ID_TRHYD","ETAT","NATURE","POSITION_","SMILHYDRO","CGENELIN","TOPONYME1","ID_SOM_I","ID_SOM_F","CLASSE","LENGTH")],troncons_zhyd[,c("ID_TRHYD","ZONHYDRO","SSHYD","SHYD","RHYD","Distance")],by="ID_TRHYD")
#
##doublement des troncons
#troncons_inv=troncons
#troncons_inv$ID_SOM_I=troncons$ID_SOM_F
#troncons_inv$ID_SOM_F=troncons$ID_SOM_I
#troncons=ajout_data(troncons,troncons_inv)
#troncons$index=1:dim(troncons)[1]
#
####corrections
#noeuds[noeuds$SITUATION=="ras","DMER"]=NA
#noeuds[noeuds$ID_SOM=="437000561","SITUATION"]="ras" #correction erreur
##cogepomi voir + haut
#noeuds[noeuds$ID_SOM==200019151,"CODE_REGIO"]="RM"
#noeuds[noeuds$ID_SOM==300000278,"CODE_REGIO"]="SN"
#noeuds[noeuds$ID_SOM==300019430,"CODE_REGIO"]="SN"
#noeuds[noeuds$ID_SOM==300019753,"CODE_REGIO"]="SN"
#noeuds[noeuds$ID_SOM==300037613,"CODE_REGIO"]="SN"
#noeuds[noeuds$ID_SOM==401001365,"CODE_REGIO"]="B"
#noeuds[noeuds$ID_SOM==401001392,"CODE_REGIO"]="B"
#noeuds[noeuds$ID_SOM==429000946,"CODE_REGIO"]="L"
#noeuds[noeuds$ID_SOM==432001752,"CODE_REGIO"]="L"
####formatage
#noeuds[noeuds$SITUATION != "ras","noeud_mer"]=noeuds[noeuds$SITUATION != "ras","ID_SOM"]
#noeuds[noeuds$SITUATION != "ras","niveau"]=0
#troncons$noeud_mer=NA
#troncons$niveau=NA
#troncons$DMER_aval=NA
#
####selection
#troncons_selec=troncons[troncons$ETAT!="4" & troncons$NATURE!="4" & !(troncons$POSITION_ %in% c("2","3","4")) & !(troncons$SMILHYDRO %in% c("H","J","K","L","M","N")),]
#
#save(noeuds, troncons, troncons_selec,cogepomi,region, secteur, sous_secteur, zone_hydro ,file="EDAcommun/data/chainage/parcours_mer_v3/donnees de base/noeuds_troncon_depart.RData")
#load(file="EDAcommun/data/chainage/parcours_mer_v3/donnees de base/noeuds_troncon_depart.RData")
#
#
####### mise au point des fonctions
### permet de selectionner les troncons à partir des noeuds
#selec_troncon_depuis_noeuds=function(troncons_depart,noeuds_selec)
#{
#  troncon_selec=troncons_depart[troncons_depart$ID_SOM_I %in% noeuds_selec$ID_SOM & troncons_depart$ID_SOM_F %in% noeuds_selec$ID_SOM,]
#  return(troncon_selec)
#}
#
### permet de parcourir 1 niveau vers l'amont
#parcours_amont=function(noeuds_a_parcourir,noeuds_a_traiter,troncons_a_traiter,niveau_actuel)
#{
#  for(noeuds_parcouru in 1:dim(noeuds_a_parcourir)[1])
#  {
#    noeud_mer_actuel=noeuds_a_parcourir[noeuds_parcouru,"noeud_mer"]
#    distance_actuelle=noeuds_a_parcourir[noeuds_parcouru,"DMER"]
#    
#    #repérage des troncons parcourus
#    troncon_parcouru=sort(troncons_a_traiter[troncons_a_traiter$ID_SOM_F == noeuds_a_parcourir[noeuds_parcouru,"ID_SOM"],"index"])
#    if(length(troncon_parcouru)==0) next
#    #selectionne ceux pour lesquels la Dmer va être créée ou améliorée
#    troncon_parcouru=troncon_parcouru[is.na(troncons_a_traiter[troncons_a_traiter$index %in% troncon_parcouru,"DMER_aval"]) | troncons_a_traiter[troncons_a_traiter$index %in% troncon_parcouru,"DMER_aval"]>distance_actuelle]
#    if(length(troncon_parcouru)==0) next
#    
#    #assignation du noeud mer et du niveau au troncon
#    troncons_a_traiter[troncons_a_traiter$index %in% troncon_parcouru,c("noeud_mer","niveau","DMER_aval")]=data.frame(noeud_mer_actuel,niveau_actuel,distance_actuelle)
#    #repérage du noeud amont
#    noeuds_amont=sort(noeuds_a_traiter[match(troncons_a_traiter[troncons_a_traiter$index %in% troncon_parcouru,"ID_SOM_I"],noeuds_a_traiter$ID_SOM),"index"])
#    #selectionne les noeud amont qui sont améliorés (par rapport à DMER)
#    #stopifnot(length(troncon_parcouru)==length(unique(noeuds_amont)))
#    noeuds_amont_selec=is.na(noeuds_a_traiter[noeuds_a_traiter$index %in% noeuds_amont,"DMER"]) | noeuds_a_traiter[noeuds_a_traiter$index %in% noeuds_amont,"DMER"]>distance_actuelle+tapply(troncons_a_traiter[troncons_a_traiter$index %in% troncon_parcouru,"LENGTH"],troncons_a_traiter[troncons_a_traiter$index %in% troncon_parcouru,"ID_SOM_I"],min)[as.character(noeuds_a_traiter[noeuds_a_traiter$index %in% noeuds_amont,"ID_SOM"])]/1000
#    noeuds_amont=noeuds_amont[noeuds_amont_selec]
#    troncon_parcouru_noeud_amont=troncon_parcouru[noeuds_amont_selec]
#    if(length(noeuds_amont)==0) next
#    
#    if(sum(table(noeuds_amont)>1)>0)  #2troncons partent du même points et arrivent au même point
#    {
#      noeud_fautif=as.numeric(names(table(noeuds_amont)[table(noeuds_amont)>1])) #nom du noeud amont fautif
#      stopifnot(length(noeud_fautif)==1)
#      #selectionne le trajet le plus court
#      noeuds_en_cause=noeuds_amont==noeud_fautif
#      troncons_a_garder=which.min(troncons_a_traiter[troncons_a_traiter$index %in% troncon_parcouru_noeud_amont[noeuds_en_cause],"LENGTH"])
#      
#      noeuds_a_garder=!noeuds_en_cause
#      noeuds_a_garder[noeuds_en_cause][troncons_a_garder]=TRUE
#      noeuds_amont=noeuds_amont[noeuds_a_garder]
#      troncon_parcouru_noeud_amont=troncon_parcouru_noeud_amont[noeuds_a_garder]
#    }
#    
#    stopifnot(length(unique(noeuds_amont))==length(troncons_a_traiter[troncons_a_traiter$index %in% troncon_parcouru_noeud_amont,"LENGTH"]))
#    
#    #assignation du noeud mer, du niveau et de la distance mer au noeud amont 
#    noeuds_a_traiter[noeuds_a_traiter$index %in% noeuds_amont,c("noeud_mer","niveau","DMER")]=data.frame(noeud_mer_actuel,niveau_actuel+1,round(distance_actuelle+troncons_a_traiter[troncons_a_traiter$index %in% troncon_parcouru_noeud_amont,"LENGTH"]/1000,digits=4))
#  }
#  
#  result=list(noeuds_amont=noeuds_a_traiter,troncons_amont=troncons_a_traiter)
#  return(result) 
#}
##
###################
## départ du script de parcours
#
#pb=tkProgressBar(title="cogepomi",max=dim(cogepomi)[1])
#for(i_cogepomi in cogepomi$index)
#{
##i_cogepomi=1
#  setTkProgressBar(pb,value=i_cogepomi,label=cogepomi[i_cogepomi,"LIBELLE"])
#  #selection des noeuds et troncons du cogepomi
#  noeuds_cogepomi=noeuds[noeuds$CODE_REGIO==cogepomi[i_cogepomi,"CODE_REGIO"],]
#  troncons_cogepomi=selec_troncon_depuis_noeuds(troncons_selec,noeuds_cogepomi)
#  #selection des noeuds et des troncons hors zhyd
#  noeuds_hors_zhyd=noeuds_cogepomi[noeuds_cogepomi$Distance>0,]
#  troncons_hors_zhyd=selec_troncon_depuis_noeuds(troncons_cogepomi,noeuds_hors_zhyd)
#  #selection des noeuds mer comme point de départ
#  noeuds_a_parcourir=noeuds_hors_zhyd[noeuds_hors_zhyd$SITUATION!="ras",]
#  
#  #parcours
#  encore=TRUE
#  niveau=0
#  while(encore)
#  {
#    result_amont=parcours_amont(noeuds_a_parcourir=noeuds_a_parcourir,noeuds_a_traiter=noeuds_hors_zhyd,troncons_a_traiter=troncons_hors_zhyd,niveau_actuel=niveau)
#    noeuds_hors_zhyd=result_amont$noeuds_amont
#    troncons_hors_zhyd=result_amont$troncons_amont
#    niveau=niveau+1
#    noeuds_a_parcourir=noeuds_hors_zhyd[!is.na(noeuds_hors_zhyd$niveau) & noeuds_hors_zhyd$niveau==niveau,]
#    encore=dim(noeuds_a_parcourir)[1]>0
#  }
#  # réintégration dans N & T
#  noeuds[noeuds_hors_zhyd$index,]=noeuds_hors_zhyd
#  troncons[troncons_hors_zhyd$index,]=troncons_hors_zhyd
#}
#close(pb)
#noeuds[noeuds$Distance>0,"statut"]="fait"
#noeuds[!is.na(noeuds$DMER),"DMER_pos"]="ok"
##write.table(noeuds,file="EDAcommun/data/chainage/parcours_mer_v3/noeuds_niveau0.txt",sep="\t",row.names=FALSE)
##write.table(noeuds[!is.na(noeuds$statut),c("ID_SOM","noeud_mer","DMER","niveau","statut","DMER_pos")],file="EDAcommun/data/chainage/parcours_mer_v3/noeuds_niveau0_fait_2.txt",sep="\t",row.names=FALSE)
##write.table(troncons,file="EDAcommun/data/chainage/parcours_mer_v3/troncons_niveau0.txt",sep="\t",row.names=FALSE)
#
##sauvegarde des resultats
##save(noeuds,troncons,troncons_selec,cogepomi,region,secteur,sous_secteur,zone_hydro,selec_troncon_depuis_noeuds,parcours_amont,file="EDAcommun/data/chainage/parcours_mer_v3/resultat/hors_zhyd.RData")
#
##################
# départ du script de parcours à l'intérieur de zhyd

load("EDAcommun/data/chainage/parcours_mer_v3/resultat/hors_zhyd.RData")
secteur$RHYDRO=substr(secteur$SHYDRO,1,1)
sous_secteur$RHYDRO=substr(sous_secteur$SSHYDRO,1,1)
sous_secteur$SHYDRO=substr(sous_secteur$SSHYDRO,1,2)
zone_hydro$RHYDRO=substr(zone_hydro$ZHYD,1,1)
zone_hydro$SHYDRO=substr(zone_hydro$ZHYD,1,2)
zone_hydro$SSHYDRO=substr(zone_hydro$ZHYD,1,3)

troncons_selec=merge(troncons_selec,noeuds[,c("ID_SOM","ZONHYDRO","Distance","DMER_pos")],by.x="ID_SOM_F",by.y="ID_SOM",suffixes=c("","_aval"))
troncons_selec=merge(troncons_selec,noeuds[,c("ID_SOM","ZONHYDRO","Distance","DMER_pos")],by.x="ID_SOM_I",by.y="ID_SOM",suffixes=c("","_amont"))
#identification des premiers troncons des zhyd
troncons_aval_zhyd=troncons_selec[troncons_selec$Distance_amont==0 & troncons_selec$Distance_aval>0 & troncons_selec$DMER_pos=="ok",]
#rajoute troncon dont noeud aval sont des noeud mer qui sont déjà dans un zhyd
troncons_aval_zhyd=ajout_data(troncons_aval_zhyd,troncons_selec[troncons_selec$ID_SOM_F %in% noeuds[noeuds$SITUATION!="ras" & noeuds$Distance==0,"ID_SOM"],])
#identification entre zhyd
troncons_entre_zhyd=troncons_selec[troncons_selec$ZONHYDRO_amont!=troncons_selec$ZONHYDRO_aval,] 


#extraction des zhyd aval
zhyd_aval=zone_hydro[zone_hydro$ZHYD %in% unique(troncons_aval_zhyd$ZONHYDRO_aval),]

!!! : 100 zonehydro sans échange avec un autre zhydro
length(unique(c(troncons_entre_zhyd$ZONHYDRO_aval,troncons_entre_zhyd$ZONHYDRO_amont)))-dim(zone_hydro)[1]

#selection des ssecteur, secteur et région correspondante
sshyd_aval=sous_secteur[sous_secteur$SSHYDRO %in% unique(zhyd_aval$SSHYDRO),]
shyd_aval=secteur[secteur$SHYDRO %in% unique(zhyd_aval$SHYDRO),]
rhyd_aval=region[region$RHYDRO %in% unique(zhyd_aval$RHYDRO),]

#profondeur du parcours dans les zhyd
parcours_zhyd=1

pbr=tkProgressBar(title="région",max=dim(region)[1])
for(i_region in 1:dim(rhyd_aval)[1])
{
#i_region=1
  setTkProgressBar(pbr,value=i_region,label=paste(i_region," : ",rhyd_aval[i_region,"LIBELLE"],sep=""))

  #sélection et parcours des secteurs de la région
  secteur_selec=shyd_aval[shyd_aval$RHYDRO==rhyd_aval[i_region,"RHYDRO"],]
  pbs=tkProgressBar(title="secteur",max=dim(secteur_selec)[1])
  for(i_secteur in 1:dim(secteur_selec)[1])
  {
  #i_secteur=1
    setTkProgressBar(pbs,value=i_secteur,label=paste(i_secteur," : ",secteur_selec[i_secteur,"LIBELLE"],sep=""))
      ssecteur_selec=sshyd_aval[sshyd_aval$SHYDRO==secteur_selec[i_secteur,"SHYDRO"],]
      pbss=tkProgressBar(title="sous-secteur",max=dim(ssecteur_selec)[1])
      for(i_ssecteur in 1:dim(ssecteur_selec)[1])
      {
      #i_ssecteur=1
        setTkProgressBar(pbss,value=i_ssecteur,label=paste(i_ssecteur," : ",ssecteur_selec[i_ssecteur,"LIBELLE"],sep=""))
        zhyd_selec=zhyd_aval[zhyd_aval$SSHYDRO==ssecteur_selec[i_ssecteur,"SSHYDRO"],]
        pbzh=tkProgressBar(title="zone hydro",max=dim(zhyd_selec)[1])
        for(i_zhyd in 1:dim(zhyd_selec)[1])
        {
          #i_zhyd=1
          setTkProgressBar(pbzh,value=i_zhyd,label=paste(i_zhyd," : ",zhyd_selec[i_zhyd,"libelle"],sep=""))
          
          #selection des troncons et des noeuds
          noeud_zhyd=noeuds[noeuds$ZONHYDRO==zhyd_selec[i_zhyd,"ZHYD"] & noeuds$Distance==0,]
          troncon_zhyd=selec_troncon_depuis_noeuds(troncons_selec,noeud_zhyd)
          
          if (dim(troncon_zhyd)[1]==0)
          {
            cat(zhyd_selec[i_zhyd,"ZHYD"])
            cat("\n")
            next
          }
          #selection des noeuds point de départ
          noeuds_a_parcourir=noeuds[noeuds$ID_SOM %in% troncons_aval_zhyd[troncons_aval_zhyd$ZONHYDRO_amont %in% zhyd_selec[i_zhyd,"ZHYD"],"ID_SOM_F"],]
          
          #ajout des troncons permettant d'entrer dans la zhyd
          troncon_zhyd=ajout_data(troncon_zhyd,troncons_aval_zhyd[troncons_aval_zhyd$ID_SOM_F %in% noeuds_a_parcourir$ID_SOM & troncons_aval_zhyd$ZONHYDRO_amont %in% zhyd_selec[i_zhyd,"ZHYD"],])
          
          #parcours
          encore=TRUE
          niveau=0
          while(encore)
          {
            result_amont=parcours_amont(noeuds_a_parcourir=noeuds_a_parcourir,noeuds_a_traiter=noeud_zhyd,troncons_a_traiter=troncon_zhyd,niveau_actuel=niveau)
            noeud_zhyd=result_amont$noeuds_amont
            troncon_zhyd=result_amont$troncons_amont
            niveau=niveau+1
            noeuds_a_parcourir=noeud_zhyd[!is.na(noeud_zhyd$niveau) & noeud_zhyd$niveau==niveau,]
            encore=dim(noeuds_a_parcourir)[1]>0
          }
          # réintégration dans N & T
          noeud_zhyd$statut=paste("fait_profondeur_",parcours_zhyd,sep="")
          noeud_zhyd[!is.na(noeud_zhyd$DMER),"DMER_pos"]="ok"
          noeuds[noeud_zhyd$index,]=noeud_zhyd
          troncons_selec[troncon_zhyd$index,]=troncon_zhyd          
        }
        close(pbzh)
      }
      close(pbss)
  }
  close(pbs)
}
close(pbr)

write.table(noeuds[!is.na(noeuds$statut),c("ID_SOM","noeud_mer","DMER","niveau","statut","DMER_pos")],file="EDAcommun/data/chainage/parcours_mer_v3/noeuds_niveau1_fait.txt",sep="\t",row.names=FALSE)
#sauvegarde des resultats
#save(noeuds,troncons_selec,cogepomi,region,secteur,sous_secteur,zone_hydro,selec_troncon_depuis_noeuds,parcours_amont,file="EDAcommun/data/chainage/parcours_mer_v3/resultat/zhyd_1.RData")
!! pb troncon 300004613 & 403 000 289 & ...
!! pb dans parcours hors zhyd troncons_selec[troncons_selec$ID_TRHYD %in% "402000890",]
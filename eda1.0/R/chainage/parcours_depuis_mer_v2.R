# Nom fichier :        parcours_depuis_mer_v2.R
# Projet :             EDA/EDAcommun
# Version :            1.0
# Organisme :          ONEMA
# Auteur :             Laurent Beaulaton
# Contact :            laurent.beaulaton@onema.fr
# Date de creation :    07/11/2008 09:16:52
# Description :         parcours du réseau depuis la mer pour le calcul des distances mer (et BV)
# Data needed
# Packages needed :     
# remarques : v2 avec BDCarthage 2008
#
#**********************************************************************

###########
### chargement des données
#troncons=read.table("EDAcommun/data/chainage/parcours_mer_v2/troncons_2008.txt",header=TRUE,sep=";",as.is=TRUE)
#noeuds=read.table("EDAcommun/data/chainage/parcours_mer_v2/noeuds_2008.txt",header=TRUE,sep=";",as.is=TRUE)
#
##corrections
#noeuds[noeuds$SITUATION=="ras","DMER"]=NA
#noeuds[noeuds$ID_SOM=="437000561","SITUATION"]="ras" #correction erreur
#
##formatage
#noeuds[noeuds$SITUATION != "ras","noeud_mer"]=noeuds[noeuds$SITUATION != "ras","ID_SOM"]
#noeuds[noeuds$SITUATION != "ras","niveau"]=0
#troncons$noeud_mer=NA
#troncons$niveau=NA
#troncons$DMER_aval=NA
#
##selection
#troncons_selec=troncons[troncons$ETAT!="4" & troncons$NATURE!="4" & !(troncons$POSITION_ %in% c("2","3","4")) & !(troncons$SMILHYDRO %in% c("H","J","K","L","M","N")),]
#
#troncons_premier_run=troncons_selec[troncons_selec$CLASSE %in% c(1,2) | troncons_selec$NATURE %in% c("Z","7","S"),]
#troncons_premier_run=troncons_premier_run[troncons_premier_run$ETAT!="2" & troncons_premier_run$NATURE!="3",]
#
#noeuds_premier_run=unique(c(troncons_premier_run$ID_SOM_I,troncons_premier_run$ID_SOM_F))
#noeuds_premier_run=noeuds[noeuds$ID_SOM %in% noeuds_premier_run,]
#
#noeuds_mer=noeuds_premier_run[noeuds_premier_run$SITUATION!="ras","ID_SOM"]
#
##doublement des troncons
#troncons_premier_run_inv=troncons_premier_run
#troncons_premier_run_inv$ID_SOM_I=troncons_premier_run$ID_SOM_F
#troncons_premier_run_inv$ID_SOM_F=troncons_premier_run$ID_SOM_I
#troncons_premier_run_inv$TPKH=troncons_premier_run$FPKH
#troncons_premier_run_inv$FPKH=troncons_premier_run$TPKH
#troncons_premier_run=ajout_data(troncons_premier_run,troncons_premier_run_inv)
#
#save(noeuds, troncons, troncons_premier_run,noeuds_mer,noeuds_premier_run ,file="EDAcommun/data/chainage/parcours_mer_v2/noeuds_troncon_total.RData")
#load(file="EDAcommun/data/chainage/parcours_mer_v2/noeuds_troncon_total.RData")
#
##niveau 0
#indice_troncons=1:dim(troncons_premier_run)[1]
#indice_noeuds=1:dim(noeuds_premier_run)[1]
#noeuds_premier_run$index=indice_noeuds
#troncons_premier_run$index=indice_troncons
#
#niveau=0
#noeuds_a_parcourir=noeuds_premier_run[noeuds_premier_run$ID_SOM %in% noeuds_mer,]
#encore=TRUE
#while(encore)
#{
#  cat("\n")
#  cat(niveau)
#  cat("\n\n")
#  for(noeuds_parcouru in 1:dim(noeuds_a_parcourir)[1])
#  {
#    progress(noeuds_parcouru,dim(noeuds_a_parcourir)[1])
##    stopifnot(noeuds_parcouru<26)
#    noeud_mer_actuel=noeuds_a_parcourir[noeuds_parcouru,"noeud_mer"]
#    distance_actuelle=noeuds_a_parcourir[noeuds_parcouru,"DMER"]  
#    #repérage des troncons parcouru
#    troncon_parcouru=indice_troncons[troncons_premier_run$ID_SOM_F == noeuds_a_parcourir[noeuds_parcouru,"ID_SOM"]]
#    if(length(troncon_parcouru)==0) next
#    #selectionne ceux pour lesquels la Dmer va être créée ou améliorée
#    troncon_parcouru=troncon_parcouru[is.na(troncons_premier_run[troncon_parcouru,"DMER_aval"]) | troncons_premier_run[troncon_parcouru,"DMER_aval"]>distance_actuelle]
#    if(length(troncon_parcouru)==0) next
#    
#    #assignation du noeud mer et du niveau au troncon 
#    troncons_premier_run[troncon_parcouru,c("noeud_mer","niveau","DMER_aval")]=data.frame(noeud_mer_actuel,niveau,distance_actuelle)
#    #repérage du noeud amont
#    noeuds_amont=indice_noeuds[match(troncons_premier_run[troncon_parcouru,"ID_SOM_I"],noeuds_premier_run$ID_SOM)]
#    #selectionne les noeud amont qui sont améliorés (par rapport à DMER)
#    noeuds_amont_selec=is.na(noeuds_premier_run[noeuds_amont,"DMER"]) | noeuds_premier_run[noeuds_amont,"DMER"]>distance_actuelle+troncons_premier_run[troncon_parcouru,"LENGTH"]/1000
#    noeuds_amont=noeuds_amont[noeuds_amont_selec]
#    troncon_parcouru_noeud_amont=troncon_parcouru[noeuds_amont_selec]
#    if(length(noeuds_amont)==0) next
#    
#    if(sum(table(noeuds_amont)>1)>0)  #2troncons partent du même points et arrivent au même point
#    {
#      noeud_fautif=as.numeric(names(table(noeuds_amont)[table(noeuds_amont)>1])) #nom du neaud amont fautif
#      stopifnot(length(noeud_fautif)==1)
#      #selectionne le trajet le plus court
#      noeuds_en_cause=noeuds_amont==noeud_fautif
#      troncons_a_garder=which.min(troncons_premier_run[troncon_parcouru_noeud_amont[noeuds_en_cause],"LENGTH"])
#      
#      noeuds_a_garder=!noeuds_en_cause
#      noeuds_a_garder[noeuds_en_cause][troncons_a_garder]=TRUE
#      noeuds_amont=noeuds_amont[noeuds_a_garder]
#      troncon_parcouru_noeud_amont=troncon_parcouru_noeud_amont[noeuds_a_garder]
#    }
#    
#    stopifnot(length(unique(noeuds_amont))==length(troncons_premier_run[troncon_parcouru_noeud_amont,"LENGTH"]))
#    
#    #assignation du noeud mer, du niveau et de la distance mer au noeud amont 
#    noeuds_premier_run[noeuds_amont,c("noeud_mer","niveau","DMER")]=data.frame(noeud_mer_actuel,niveau+1,round(distance_actuelle+troncons_premier_run[troncon_parcouru_noeud_amont,"LENGTH"]/1000,digits=4))
#    #si c'est un troncon d'un cours d'eau --> parcouru du cours d'eau
#    for(i in 1:length(troncon_parcouru_noeud_amont))
#    {
#      if(troncons_premier_run[troncon_parcouru_noeud_amont[i],"CGENELIN"]!=" ")
#      {
#        troncons_coursdo=troncons_premier_run[troncons_premier_run$CGENELIN %in% troncons_premier_run[troncon_parcouru_noeud_amont[i],"CGENELIN"],]
#        #parcours des troncons du coursdo pour extraire ceux qui sont joints (+pb du doublement) --> pk=max pk que 2 fois
#        pk=c(troncons_coursdo$TPKH,troncons_coursdo$FPKH)
#        if(sum(pk==max(pk))==2)
#        {
#          #Pk du noeuds que l'on vient de parcourir
#          pk_actuel=troncons_premier_run[troncon_parcouru_noeud_amont[i],"TPKH"]
#          DMER_actuel=troncons_premier_run[troncon_parcouru_noeud_amont[i],"DMER_aval"] 
#          #selection des cours d'eau avec pk < au pk actuel et coulant dans le bon sens (TPKH>FPKH)
#          troncons_coursdo=troncons_coursdo[troncons_coursdo$TPKH<pk_actuel & troncons_coursdo$TPKH>troncons_coursdo$FPKH,]
#          if(dim(troncons_coursdo)[1]>0) #si jamais il ne reste plus rien dans coursdo
#          {
#            troncons_coursdo$niveau=niveau+1
#            troncons_coursdo$noeud_mer=noeud_mer_actuel
#            troncons_coursdo$DMER_aval=(pk_actuel-troncons_coursdo$TPKH)/1000+DMER_actuel
#            noeuds_coursdo=unique(data.frame(ID_SOM=c(troncons_coursdo$ID_SOM_F,troncons_coursdo$ID_SOM_I),noeud_mer=noeud_mer_actuel,niveau=niveau+1,DMER=c(troncons_coursdo$DMER_aval,troncons_coursdo$DMER_aval+(troncons_coursdo$TPKH-troncons_coursdo$FPKH)/1000),index=match(c(troncons_coursdo$ID_SOM_F,troncons_coursdo$ID_SOM_I),noeuds_premier_run$ID_SOM)))
#            #transfert des résultats dans troncons et noeuds
#            troncons_premier_run[troncons_coursdo$index,]=troncons_coursdo
#            noeuds_premier_run[noeuds_coursdo$index,c("noeud_mer","niveau","DMER")]=noeuds_coursdo[,c("noeud_mer","niveau","DMER")]
#          }
#        }
#      }
#    }
#  }
#  save(troncons_premier_run,noeuds_premier_run,file=paste("EDAcommun/data/chainage/parcours_mer_v2/niveau",niveau,"_fini.RData",sep=""))
# # write.table(troncons_premier_run,file=paste("EDAcommun/data/chainage/parcours_mer_v2/troncons_niveau",niveau,".txt",sep=""),sep="\t",row.names=FALSE)
##  write.table(noeuds_premier_run,file=paste("EDAcommun/data/chainage/parcours_mer_v2/noeuds_niveau",niveau,".txt",sep=""),sep="\t",row.names=FALSE)
#  niveau=niveau+1
#  noeuds_a_parcourir=noeuds_premier_run[!is.na(noeuds_premier_run$niveau) & noeuds_premier_run$niveau==niveau,]
#  encore=dim(noeuds_a_parcourir)[1]>0
#}
#
#write.table(troncons_premier_run,file="EDAcommun/data/chainage/parcours_mer_v2/troncons_niveau.txt",sep="\t",row.names=FALSE)
#write.table(noeuds_premier_run,file="EDAcommun/data/chainage/parcours_mer_v2/noeuds_niveau.txt",sep="\t",row.names=FALSE)
#


#####################################
# second run
#####################################
#
#niveau=205
#load(file=paste("EDAcommun/data/chainage/parcours_mer_v2/niveau",niveau,"_fini.RData",sep=""))
#
##intégration des résultats noeuds au data.frame complet
#noeuds_fait=noeuds_premier_run[!is.na(noeuds_premier_run$DMER),]
#index_noeuds_pr=match(noeuds_fait$ID_SOM,noeuds$ID_SOM)
#noeuds[index_noeuds_pr,c("DMER","noeud_mer","niveau")]=noeuds_premier_run[!is.na(noeuds_premier_run$DMER),c("DMER","noeud_mer","niveau")]
#noeuds[index_noeuds_pr,"SITUATION"]="premier_run"
#
##neuneu=noeuds_premier_run[,c("ID_SOM","noeud_mer")]
##write.table(neuneu,file="EDAcommun/data/chainage/parcours_mer_v2/noeuds_noeuds.txt",sep="\t",row.names=FALSE)
#
#
##transfert aux tronçons
#noeuds1=troncons$ID_SOM_I %in% noeuds[index_noeuds_pr,"ID_SOM"]
#noeuds2=troncons$ID_SOM_F %in% noeuds[index_noeuds_pr,"ID_SOM"]
#index_troncons=(1:dim(troncons)[1])[noeuds1 & noeuds2]
#troncons_fait=troncons[index_troncons,]
#troncons_fait[,c("noeud_aval","DMER_aval","noeud_mer_aval")]=data.frame(troncons_fait$ID_SOM_F,noeuds_fait[match(troncons_fait$ID_SOM_F,noeuds_fait$ID_SOM),c("DMER","noeud_mer")])
#troncons_fait[,c("noeud_amont","DMER_amont","noeud_mer_amont")]=data.frame(troncons_fait$ID_SOM_I,noeuds_fait[match(troncons_fait$ID_SOM_I,noeuds_fait$ID_SOM),c("DMER","noeud_mer")])
##comparaison noeud mer
#sum(!troncons_fait$noeud_mer_aval==troncons_fait$noeud_mer_amont) #-->34 non pas le même noeud_mer
#
##comparaision des Dmer
#sum(!troncons_fait$DMER_aval<=troncons_fait$DMER_amont) #-->808 non dans le mauvais sens
##inversion des troncons
#troncons_fait$nouveau_sens="original"
#troncon_a_inverser=!troncons_fait$DMER_aval<=troncons_fait$DMER_amont
#troncons_fait[troncon_a_inverser,c("noeud_aval","DMER_aval","noeud_mer_aval","noeud_amont","DMER_amont","noeud_mer_amont")]=troncons_fait[troncon_a_inverser,c("noeud_amont","DMER_amont","noeud_mer_amont","noeud_aval","DMER_aval","noeud_mer_aval")]
#troncons_fait[troncon_a_inverser,"nouveau_sens"]="inverse"
#
##formatage des troncons faits + réinocorporation dans le jeu complet
#troncons_fait$SITUATION="premier_run"
#troncons[,c("noeud_aval","DMER_aval","noeud_mer_aval","noeud_amont","DMER_amont","noeud_mer_amont","nouveau_sens","SITUATION")]=NA
#troncons[index_troncons,c("noeud_aval","DMER_aval","noeud_mer_aval","noeud_amont","DMER_amont","noeud_mer_amont","nouveau_sens","SITUATION")]=troncons_fait[,c("noeud_aval","DMER_aval","noeud_mer_aval","noeud_amont","DMER_amont","noeud_mer_amont","nouveau_sens","SITUATION")]
#
##selection des troncons pour le second run
#troncons_selec=troncons$ETAT!="4" & troncons$NATURE!="4" & !(troncons$POSITION_ %in% c("2","3","4")) & !(troncons$SMILHYDRO %in% c("H","J","K","L","M","N"))
#troncons_selec=troncons_selec & troncons$ETAT!="2" & troncons$NATURE!="3"
#troncons_second_run=troncons[troncons_selec,]
##vérifie que tous les premier run sont dans le second
#sum(!(troncons_premier_run$ID_TRHYD  %in% troncons_second_run$ID_TRHYD))
##selection des noeuds pour le second run
#noeuds_second_run=unique(c(troncons_second_run$ID_SOM_I,troncons_second_run$ID_SOM_F))
#noeuds_second_run=noeuds[noeuds$ID_SOM %in% noeuds_second_run,]
#
##selection des amorces
#noeuds_mer=noeuds_second_run[noeuds_second_run$SITUATION!="ras" | !is.na(noeuds_second_run$DMER),"ID_SOM"]
#
##doublement des troncons
#troncons_second_run=troncons_second_run[is.na(troncons_second_run$SITUATION),] #on exclut ceux qui ont été fait lors du premier run
#troncons_second_run_inv=troncons_second_run
#troncons_second_run_inv$ID_SOM_I=troncons_second_run$ID_SOM_F
#troncons_second_run_inv$ID_SOM_F=troncons_second_run$ID_SOM_I
#troncons_second_run_inv$TPKH=troncons_second_run$FPKH
#troncons_second_run_inv$FPKH=troncons_second_run$TPKH
#troncons_second_run=ajout_data(troncons_second_run,troncons_second_run_inv)
#
#save(noeuds, troncons, troncons_second_run,noeuds_mer,noeuds_second_run ,file="EDAcommun/data/chainage/parcours_mer_v2/noeuds_troncon_total.RData")
load(file="EDAcommun/data/chainage/parcours_mer_v2/noeuds_troncon_total.RData")
#table(noeuds_second_run$niveau)
noeuds_second_run$niveau=NA
noeuds_second_run[noeuds_second_run$ID_SOM %in% noeuds_mer,"niveau"]=0
#table(troncons_second_run$SITUATION)

##àtester : amont du suivant 607002070 / non parcouru 607002190
#sum(noeuds_second_run$ID_SOM==607002070)
#noeuds_second_run[noeuds_second_run$ID_SOM==607002070,]
#noeuds_second_run[noeuds_second_run$ID_SOM==607002023,]
#noeuds_second_run[noeuds_second_run$ID_SOM==607002190,]
#troncons_second_run[troncons_second_run$ID_SOM_I==607002070,]
#troncons_second_run[troncons_second_run$ID_SOM_F==607002070,]
#
#
#niveau 0
indice_troncons=1:dim(troncons_second_run)[1]
indice_noeuds=1:dim(noeuds_second_run)[1]
noeuds_second_run$index=indice_noeuds
troncons_second_run$index=indice_troncons

niveau=0
noeuds_a_parcourir=noeuds_second_run[noeuds_second_run$ID_SOM %in% noeuds_mer,]
encore=TRUE
while(encore)
{
  cat("\n")
  cat(niveau)
  cat("\n\n")
  for(noeuds_parcouru in 1:dim(noeuds_a_parcourir)[1])
  {
    progress(noeuds_parcouru,dim(noeuds_a_parcourir)[1])
#    stopifnot(noeuds_parcouru<26)
    noeud_mer_actuel=noeuds_a_parcourir[noeuds_parcouru,"noeud_mer"]
    distance_actuelle=noeuds_a_parcourir[noeuds_parcouru,"DMER"]  
    #repérage des troncons parcouru
    troncon_parcouru=indice_troncons[troncons_second_run$ID_SOM_F == noeuds_a_parcourir[noeuds_parcouru,"ID_SOM"]]
    if(length(troncon_parcouru)==0) next
    #selectionne ceux pour lesquels la Dmer va être créée ou améliorée
    troncon_parcouru=troncon_parcouru[is.na(troncons_second_run[troncon_parcouru,"DMER_aval"]) | troncons_second_run[troncon_parcouru,"DMER_aval"]>distance_actuelle]
    if(length(troncon_parcouru)==0) next
    
    #assignation du noeud mer et du niveau au troncon 
    troncons_second_run[troncon_parcouru,c("noeud_mer","niveau","DMER_aval")]=data.frame(noeud_mer_actuel,niveau,distance_actuelle)
    #repérage du noeud amont
    noeuds_amont=indice_noeuds[match(troncons_second_run[troncon_parcouru,"ID_SOM_I"],noeuds_second_run$ID_SOM)]
    #selectionne les noeud amont qui sont améliorés (par rapport à DMER) et qui n'appartienne pas au premier run
    noeuds_amont_selec=is.na(noeuds_second_run[noeuds_amont,"DMER"]) | (noeuds_second_run[noeuds_amont,"DMER"]>distance_actuelle+troncons_second_run[troncon_parcouru,"LENGTH"]/1000 & noeuds_second_run[noeuds_amont,"SITUATION"]!="premier_run")
    noeuds_amont=noeuds_amont[noeuds_amont_selec]
    troncon_parcouru_noeud_amont=troncon_parcouru[noeuds_amont_selec]
    if(length(noeuds_amont)==0) next
    
    if(sum(table(noeuds_amont)>1)>0)  #2troncons partent du même points et arrivent au même point
    {
      noeud_fautif=as.numeric(names(table(noeuds_amont)[table(noeuds_amont)>1])) #nom du neaud amont fautif
      stopifnot(length(noeud_fautif)==1)
      #selectionne le trajet le plus court
      noeuds_en_cause=noeuds_amont==noeud_fautif
      troncons_a_garder=which.min(troncons_second_run[troncon_parcouru_noeud_amont[noeuds_en_cause],"LENGTH"])
      
      noeuds_a_garder=!noeuds_en_cause
      noeuds_a_garder[noeuds_en_cause][troncons_a_garder]=TRUE
      noeuds_amont=noeuds_amont[noeuds_a_garder]
      troncon_parcouru_noeud_amont=troncon_parcouru_noeud_amont[noeuds_a_garder]
    }
    
    stopifnot(length(unique(noeuds_amont))==length(troncons_second_run[troncon_parcouru_noeud_amont,"LENGTH"]))
    
    #assignation du noeud mer, du niveau et de la distance mer au noeud amont 
    noeuds_second_run[noeuds_amont,c("noeud_mer","niveau","DMER")]=data.frame(noeud_mer_actuel,niveau+1,round(distance_actuelle+troncons_second_run[troncon_parcouru_noeud_amont,"LENGTH"]/1000,digits=4))
    #si c'est un troncon d'un cours d'eau --> parcours du cours d'eau
    for(i in 1:length(troncon_parcouru_noeud_amont))
    {
      if(troncons_second_run[troncon_parcouru_noeud_amont[i],"CGENELIN"]!=" ")
      {
        troncons_coursdo=troncons_second_run[troncons_second_run$CGENELIN %in% troncons_second_run[troncon_parcouru_noeud_amont[i],"CGENELIN"],]
        #parcours des troncons du coursdo pour extraire ceux qui sont joints (+pb du doublement) --> pk=max pk que 2 fois
        pk=c(troncons_coursdo$TPKH,troncons_coursdo$FPKH)
        if(sum(pk==max(pk))==2)
        {
          #Pk du noeuds que l'on vient de parcourir
          pk_actuel=troncons_second_run[troncon_parcouru_noeud_amont[i],"TPKH"]
          DMER_actuel=troncons_second_run[troncon_parcouru_noeud_amont[i],"DMER_aval"] 
          #selection des cours d'eau avec pk < au pk actuel et coulant dans le bon sens (TPKH>FPKH)
          troncons_coursdo=troncons_coursdo[troncons_coursdo$TPKH<pk_actuel & troncons_coursdo$TPKH>troncons_coursdo$FPKH,]
          if(dim(troncons_coursdo)[1]>0) #si jamais il ne reste plus rien dans coursdo
          {
            troncons_coursdo$niveau=niveau+1
            troncons_coursdo$noeud_mer=noeud_mer_actuel
            troncons_coursdo$DMER_aval=(pk_actuel-troncons_coursdo$TPKH)/1000+DMER_actuel
            noeuds_coursdo=unique(data.frame(ID_SOM=c(troncons_coursdo$ID_SOM_F,troncons_coursdo$ID_SOM_I),noeud_mer=noeud_mer_actuel,niveau=niveau+1,DMER=c(troncons_coursdo$DMER_aval,troncons_coursdo$DMER_aval+(troncons_coursdo$TPKH-troncons_coursdo$FPKH)/1000),index=match(c(troncons_coursdo$ID_SOM_F,troncons_coursdo$ID_SOM_I),noeuds_second_run$ID_SOM)))
            #transfert des résultats dans troncons et noeuds
            troncons_second_run[troncons_coursdo$index,]=troncons_coursdo
            noeuds_second_run[noeuds_coursdo$index,c("noeud_mer","niveau","DMER")]=noeuds_coursdo[,c("noeud_mer","niveau","DMER")]
          }
        }
      }
    }
  }
  save(troncons_second_run,noeuds_second_run,file=paste("EDAcommun/data/chainage/parcours_mer_v2/niveau_second_",niveau,"_fini.RData",sep=""))
 # write.table(troncons_second_run,file=paste("EDAcommun/data/chainage/parcours_mer_v2/troncons_niveau_second_",niveau,".txt",sep=""),sep="\t",row.names=FALSE)
#  write.table(noeuds_second_run,file=paste("EDAcommun/data/chainage/parcours_mer_v2/noeuds_niveau_second_",niveau,".txt",sep=""),sep="\t",row.names=FALSE)
  niveau=niveau+1
  noeuds_a_parcourir=noeuds_second_run[!is.na(noeuds_second_run$niveau) & noeuds_second_run$niveau==niveau,]
  encore=dim(noeuds_a_parcourir)[1]>0
}

write.table(troncons_second_run,file="EDAcommun/data/chainage/parcours_mer_v2/troncons_niveau_second_2.txt",sep="\t",row.names=FALSE)
write.table(noeuds_second_run,file="EDAcommun/data/chainage/parcours_mer_v2/noeuds_niveau_second_2.txt",sep="\t",row.names=FALSE)

#intégration des résultats noeuds au data.frame complet
noeuds_fait=noeuds_second_run[!is.na(noeuds_second_run$DMER),]
index_noeuds_pr=match(noeuds_fait$ID_SOM,noeuds$ID_SOM)
noeuds_second_run[!is.na(noeuds_second_run$DMER) & noeuds_second_run$SITUATION=="ras","SITUATION"]="second_run"
noeuds[index_noeuds_pr,c("DMER","noeud_mer","niveau","SITUATION")]=noeuds_second_run[!is.na(noeuds_second_run$DMER),c("DMER","noeud_mer","niveau","SITUATION")]

#transfert aux tronçons
noeuds1=troncons$ID_SOM_I %in% noeuds[index_noeuds_pr,"ID_SOM"]
noeuds2=troncons$ID_SOM_F %in% noeuds[index_noeuds_pr,"ID_SOM"]
index_troncons=(1:dim(troncons)[1])[noeuds1 & noeuds2]
troncons_fait=troncons[index_troncons,]
troncons_fait[,c("noeud_aval","DMER_aval","noeud_mer_aval")]=data.frame(troncons_fait$ID_SOM_F,noeuds_fait[match(troncons_fait$ID_SOM_F,noeuds_fait$ID_SOM),c("DMER","noeud_mer")])
troncons_fait[,c("noeud_amont","DMER_amont","noeud_mer_amont")]=data.frame(troncons_fait$ID_SOM_I,noeuds_fait[match(troncons_fait$ID_SOM_I,noeuds_fait$ID_SOM),c("DMER","noeud_mer")])
#comparaison noeud mer
sum(!troncons_fait$noeud_mer_aval==troncons_fait$noeud_mer_amont) #-->69 non pas le même noeud_mer

#comparaision des Dmer
sum(!troncons_fait$DMER_aval<=troncons_fait$DMER_amont) #-->7186 non dans le mauvais sens
#inversion des troncons
troncons_fait$nouveau_sens="original"
troncon_a_inverser=!troncons_fait$DMER_aval<=troncons_fait$DMER_amont
troncons_fait[troncon_a_inverser,c("noeud_aval","DMER_aval","noeud_mer_aval","noeud_amont","DMER_amont","noeud_mer_amont")]=troncons_fait[troncon_a_inverser,c("noeud_amont","DMER_amont","noeud_mer_amont","noeud_aval","DMER_aval","noeud_mer_aval")]
troncons_fait[troncon_a_inverser,"nouveau_sens"]="inverse"

#formatage des troncons faits + réinocorporation dans le jeu complet
troncons_fait[is.na(troncons_fait$SITUATION),"SITUATION"]="second_run"
troncons[index_troncons,c("noeud_aval","DMER_aval","noeud_mer_aval","noeud_amont","DMER_amont","noeud_mer_amont","nouveau_sens","SITUATION")]=troncons_fait[,c("noeud_aval","DMER_aval","noeud_mer_aval","noeud_amont","DMER_amont","noeud_mer_amont","nouveau_sens","SITUATION")]

#save(noeuds, troncons, troncons_second_run,noeuds_mer,noeuds_second_run ,file="EDAcommun/data/chainage/parcours_mer_v2/noeuds_troncon_total_second_run.RData")
#write.table(noeuds,file="EDAcommun/data/chainage/parcours_mer_v2/noeuds.txt",sep="\t",row.names=FALSE)
write.table(noeuds[,c("ID_SOM","DMER","noeud_mer","niveau")],file="EDAcommun/data/chainage/parcours_mer_v2/noeuds_dmer_2ndrun.txt",sep="\t",row.names=FALSE)
load(file="EDAcommun/data/chainage/parcours_mer_v2/noeuds_troncon_total_second_run.RData")
require(maptools)
noeuds_shp=readShapePoints("E:/Mes documents/Mes dossiers/bd carthage/bd carthage propre france/bdcarthage2008/arcinfo/FranceEntiere/noeuds.shp")
noeuds_shp@data=merge(noeuds_shp@data,noeuds[!is.na(noeuds$DMER),],by="ID_SOM",suffixes=c("","2nd"),all.x=TRUE)
writePointsShape(noeuds_shp,"EDAcommun/data/chainage/parcours_mer_v2/noueds_second_run")
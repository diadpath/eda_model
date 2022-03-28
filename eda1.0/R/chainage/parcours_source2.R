# Nom fichier :        parcours_source2.R
# Projet :             EDA/EDAcommun
# Version :            1.0
# Organisme :          ONEMA
# Auteur :             Laurent BEAULATON
# Contact :            laurent.beaulaton@onema.fr
# Date de creation :    17/07/2008 09:00:23
# Description :         nouvel essai du parcours depuis les sources en partant des parcours mer et des tronçons réorientés, avec calcul des distance source cumulée propres et des rang de strahler
# Data needed
# Packages needed :     
# remarques
#
#**********************************************************************
##
##chargement des noeuds et troncons issu du parcours mer. pour troncon, ils ont été remis dans le bon sens
#noeuds_initial=read.table("EDAcommun/data/chainage/parcours_mer/noeuds_mer_parcouru.txt",header=TRUE,sep="\t")
#troncon_initial=read.table("EDAcommun/data/chainage/parcours_mer/troncon_mer_parcouru.txt",header=TRUE,sep="\t")
#troncon_initial=unique(troncon_initial) #pour enlever les troncon superposé
#troncon_hydro=read.table("EDAcommun/data/chainage/parcours_mer/troncon_hydro.txt",header=TRUE,sep="\t")
#troncon_hydro=troncon_hydro[troncon_hydro$Numéro_Superposition==0,] #élimine les troncons superposé
#troncon_hydro$cours_d_eau=troncon_hydro$Code_Hydrographique_Cours_Eau
#troncon_initial2=merge(troncon_initial,troncon_hydro,by="Id_BDCARTHAGE")
#troncon_initial=troncon_initial2[,c(names(troncon_initial),"cours_d_eau")]
#
##identification des noeuds_mer
#noeuds_mer=noeuds_initial[noeuds_initial$situation %in% c("frontiere","mer"),c("Id_BDCARTHAGE","bassin","noeud_mer")]
#
##calcul du nb de confluence par noeuds
#nb_confluence=as.data.frame(table(troncon_initial$nouveau_noeud_aval))
#names(nb_confluence)=c("noeud","nb_confluence")
#nb_confluence$noeud=as.character(nb_confluence$noeud)
##ajoute les infos sur les confluences aux noeuds
#noeuds=merge(noeuds_initial,nb_confluence,by.x="Id_BDCARTHAGE",by.y="noeud",all.x=TRUE)
#noeuds[is.na(noeuds$nb_confluence),"nb_confluence"]=0
#
##repérage des défluences
#nb_defluence=as.data.frame(table(troncon_initial$nouveau_noeud_amont))
#names(nb_defluence)=c("noeud","nb_defluence")
#nb_defluence$noeud=as.character(nb_defluence$noeud)
##ajoute les infos sur les défluences aux noeuds
#noeuds=merge(noeuds,nb_defluence,by.x="Id_BDCARTHAGE",by.y="noeud",all.x=TRUE)
#noeuds[is.na(noeuds$nb_defluence),"nb_defluence"]=0
#
##formatage
#noeuds$noeud_source=NA
#noeuds$distance_source=NA
#noeuds$distance_source_cumulee=NA
#noeuds$statut=NA #source_vraie, source_canal, normal, defluence, confluence, mer (et frontiere), conflu_deflu
#noeuds$strahler=NA # stocke le rang de strahler pour les troncons aval
#noeuds$niveau_defluence=NA   #niveau de défluence pour les troncon en aval
#noeuds$distance_affluent_defluence=0  #distance source cumulé sur les affluents d'une défluence à transmettre pour les noeuds aval
#noeuds$id_carthage_bis=NA
#noeuds$type_noeud_source=NA #normal ou canal
#
#troncon=merge(troncon_initial,nb_confluence,by.x="nouveau_noeud_aval",by.y="noeud")
##troncon$statut_fluence=NA #principal, principal avec defluence (signifie qu'un bras parallèle existe), defluence ers_full, defluence avec affluent, defluence en attente (deviendra soit principal soit defluene), defluence en attente avec affluent  --> inutile normalement
#troncon$noeud_source=NA # source de la rivière
#troncon$distance_source_aval=NA #en restant sur la rivière, ie à une confluence avec le cours principal, on ne prend pas le principal
#troncon$distance_source_cumulee_aval=NA
#troncon$strahler=NA # rang de Strahler
#troncon$id_carthage_bis=troncon$Id_BDCARTHAGE #permettra de stocker identifiant unique pour tous les troncons d'une même défluence
#troncon$niveau_defluence=1 #permettra de noter niveau de défluence : 1=100%, 2 défluence = 0.5 ...
#troncon$distance_affluent_defluence=0 #distance source cumulé sur les affluents d'une défluence
#troncon$niveau=0 #indique à quelle itération le troncon a été parcouru
#troncon[troncon$cours_d_eau=="","cours_d_eau"]=NA
#troncon$type_noeud_source=NA
#
##identifie les vrai sources
#noeuds_amont=as.data.frame(table(troncon_initial$nouveau_noeud_amont))  #liste des noeud_amont
#names(noeuds_amont)=c("noeuds_amont","nb")
#ttt=merge(noeuds_amont,troncon,by.x="noeuds_amont",by.y="nouveau_noeud_aval",all.x=TRUE) #pour voir si noeud_amont est aussi un noeud_aval
#noeuds_selectionne=ttt[is.na(ttt$Id_BDCARTHAGE),c("noeuds_amont","nb")] #sélectionne ceux qui ne sont jamais noeud aval
#noeuds_source_vraie=as.character(noeuds_selectionne[noeuds_selectionne$nb==1,"noeuds_amont"]) #sélectionne les vrais sources (si plus d'un troncon à l'aval, c'est surement une défluence ou un canal)
#noeuds_source_vraie=noeuds_initial[noeuds_initial$Id_BDCARTHAGE %in% noeuds_source_vraie,c("Id_BDCARTHAGE","bassin","noeud_mer")] #rajoute le n° du bassin et noeud mer
#noeuds_source_canal=as.character(noeuds_selectionne[noeuds_selectionne$nb>1,"noeuds_amont"]) #sélectionne les "fausses" sources (plus d'un troncon à l'aval, c'est surement une défluence ou un canal)
#noeuds_source_canal=noeuds_initial[noeuds_initial$Id_BDCARTHAGE %in% noeuds_source_canal,c("Id_BDCARTHAGE","bassin","noeud_mer")] #rajoute le n° du bassin et noeud mer
#
#
#
##compléte le statut 
#noeuds[noeuds$nb_confluence>1,"statut"]="confluence" 
#noeuds[noeuds$nb_confluence==1,"statut"]="normal"
#noeuds[noeuds$nb_defluence>1,"statut"]="defluence"
##noeuds à la fois defluence et confluence:
#noeuds[noeuds$nb_defluence>1 & noeuds$nb_confluence>1,"statut"]="conflu_deflu"
##source et mer
#noeuds[noeuds$Id_BDCARTHAGE %in% noeuds_source_vraie$Id_BDCARTHAGE,"statut"]="source_vraie"
#noeuds[noeuds$Id_BDCARTHAGE %in% noeuds_source_canal$Id_BDCARTHAGE,"statut"]="source_canal"
#noeuds[noeuds$Id_BDCARTHAGE %in% noeuds_mer$Id_BDCARTHAGE,"statut"]="mer"
##14 restent en NA
#noeuds[is.na(noeuds$statut),"statut"]="na"
##type source
#noeuds[noeuds$statut=="source_vraie","type_noeud_source"]="vraie"
#noeuds[noeuds$statut=="source_canal","type_noeud_source"]="canal"
#
##rempli pour les vraies sources  et canal
#noeuds[noeuds$statut %in% c("source_vraie","source_canal"),c("noeud_source","distance_source","distance_source_cumulee","strahler","niveau_defluence")]=data.frame(noeuds[noeuds$statut %in% c("source_vraie","source_canal"),"Id_BDCARTHAGE"],0,0,1,1)
#
##nettoyage
#rm(nb_confluence,nb_defluence,noeuds_amont,noeuds_selectionne,ttt)
#
#save(noeuds,troncon,noeuds_source_vraie,noeuds_source_canal,noeuds_mer,file="EDAcommun/data/chainage/parcours_source/init_parcours.RData")
load(file="EDAcommun/data/chainage/parcours_source/init_parcours.RData")

noeuds_source=ajout_data(noeuds_source_vraie,noeuds_source_canal)

# fonction qui calcule les rangs de strahler à partir d'une liste des rangs des troncons amont
fun_strahler=function(list_rang)  #rang du troncon amont (A) et du troncon aval(B)
{
  if(length(list_rang)==1)  #si 1 seul troncon --> rang = rang du troncon
  {
    reponse=list_rang
  } else {
    list_rang=sort(list_rang,decreasing=TRUE)[1:2]
    rang_A=list_rang[1]
    rang_B=list_rang[2]
    reponse=ifelse(rang_A==rang_B,rang_A+1,max(rang_A,rang_B))
  }
  return(reponse)
}

options(warn=1)

noeuds_final=noeuds[1,][-1,]
troncons_final=troncon[1,][-1,]
###########################################################################
#parcours bassin par bassin
#création d'une barre de progression pour le bassin !!!! version 2.7.0. de R nécessaire
pb_bassin <- tkProgressBar("bassin en cours", "1/6",1, 6, 1)
for(bassin in 4:4)#c(1,2,3,5,6))
{
setTkProgressBar(pb_bassin,bassin,label=paste(bassin,"/6",sep=""))
#bassin=3
  
  #sélectionne noeuds, troncon ... du bassin examiné
  noeuds_bassin=noeuds[noeuds$bassin==bassin,]
  troncon_bassin=troncon[troncon$bassin==bassin,]
  noeuds_source_bassin=noeuds_source[noeuds_source$bassin==bassin,]

 
  noeuds_mer_bassin=noeuds_mer[noeuds_mer$bassin==bassin,]
  noeuds_mer_bassin$niveau_sortie=NA
  noeuds_mer_bassin$sortie_en_depassement=NA
  #pour stocker les résultats finaux, avec la même structure
  noeuds_bassin_final=noeuds_bassin[1,][-1,]
  troncon_bassin_final=troncon_bassin[1,][-1,]

#  #élimine la Loire (noeud_mer==450 000 129)
  if (bassin==4)
  {
#    noeuds_mer_bassin=noeuds_mer_bassin[-match("450000129",noeuds_mer_bassin$Id_BDCARTHAGE) ,]
    #pour corriger un pb de parcours
    troncon_bassin[troncon_bassin$Id_BDCARTHAGE==412008802,c("nouveau_sens","nouveau_noeud_aval","dmer_aval","nouveau_noeud_amont", "dmer_amont")]=c("modifie manuellement",troncon_bassin[troncon_bassin$Id_BDCARTHAGE==412008802,c("nouveau_noeud_amont", "dmer_amont","nouveau_noeud_aval","dmer_aval")]) 
    noeuds_source_bassin=noeuds_source_bassin[noeuds_source_bassin$Id_BDCARTHAGE!=412008559,]
    troncon_bassin[troncon_bassin$Id_BDCARTHAGE==412008600,c("nouveau_sens","nouveau_noeud_aval","dmer_aval","nouveau_noeud_amont", "dmer_amont")]=c("modifie manuellement",troncon_bassin[troncon_bassin$Id_BDCARTHAGE==412008600,c("nouveau_noeud_amont", "dmer_amont","nouveau_noeud_aval","dmer_aval")]) 
    noeuds_source_bassin=noeuds_source_bassin[noeuds_source_bassin$Id_BDCARTHAGE!=412008266,]
    troncon_bassin[troncon_bassin$Id_BDCARTHAGE==412008036,c("nouveau_sens","nouveau_noeud_aval","dmer_aval","nouveau_noeud_amont", "dmer_amont")]=c("modifie manuellement",troncon_bassin[troncon_bassin$Id_BDCARTHAGE==412008036,c("nouveau_noeud_amont", "dmer_amont","nouveau_noeud_aval","dmer_aval")]) 
    noeuds_source_bassin=noeuds_source_bassin[noeuds_source_bassin$Id_BDCARTHAGE!=412007814,]
    troncon_bassin[troncon_bassin$Id_BDCARTHAGE==450004067,c("nouveau_sens","nouveau_noeud_aval","dmer_aval","nouveau_noeud_amont", "dmer_amont")]=c("modifie manuellement",troncon_bassin[troncon_bassin$Id_BDCARTHAGE==450004067,c("nouveau_noeud_amont", "dmer_amont","nouveau_noeud_aval","dmer_aval")]) 
    noeuds_source_bassin=noeuds_source_bassin[noeuds_source_bassin$Id_BDCARTHAGE!=450002771,]
    troncon_bassin[troncon_bassin$Id_BDCARTHAGE==412004288,c("nouveau_sens","nouveau_noeud_aval","dmer_aval","nouveau_noeud_amont", "dmer_amont")]=c("modifie manuellement",troncon_bassin[troncon_bassin$Id_BDCARTHAGE==412004288,c("nouveau_noeud_amont", "dmer_amont","nouveau_noeud_aval","dmer_aval")]) 
    noeuds_source_bassin=noeuds_source_bassin[noeuds_source_bassin$Id_BDCARTHAGE!=412004143,]
    troncon_bassin[troncon_bassin$Id_BDCARTHAGE==415009043,c("nouveau_sens","nouveau_noeud_aval","dmer_aval","nouveau_noeud_amont", "dmer_amont")]=c("modifie manuellement",troncon_bassin[troncon_bassin$Id_BDCARTHAGE==415009043,c("nouveau_noeud_amont", "dmer_amont","nouveau_noeud_aval","dmer_aval")]) 
    noeuds_source_bassin=noeuds_source_bassin[noeuds_source_bassin$Id_BDCARTHAGE!=415008651,]
    troncon_bassin[troncon_bassin$Id_BDCARTHAGE==415008296,c("nouveau_sens","nouveau_noeud_aval","dmer_aval","nouveau_noeud_amont", "dmer_amont")]=c("modifie manuellement",troncon_bassin[troncon_bassin$Id_BDCARTHAGE==415008296,c("nouveau_noeud_amont", "dmer_amont","nouveau_noeud_aval","dmer_aval")]) 
    noeuds_source_bassin=noeuds_source_bassin[noeuds_source_bassin$Id_BDCARTHAGE!=415008006,]
    troncon_bassin[troncon_bassin$Id_BDCARTHAGE==415001180,c("nouveau_sens","nouveau_noeud_aval","dmer_aval","nouveau_noeud_amont", "dmer_amont")]=c("modifie manuellement",troncon_bassin[troncon_bassin$Id_BDCARTHAGE==415001180,c("nouveau_noeud_amont", "dmer_amont","nouveau_noeud_aval","dmer_aval")]) 
    noeuds_source_bassin=noeuds_source_bassin[noeuds_source_bassin$Id_BDCARTHAGE!=415001163,]
    troncon_bassin[troncon_bassin$Id_BDCARTHAGE==417003323,c("nouveau_sens","nouveau_noeud_aval","dmer_aval","nouveau_noeud_amont", "dmer_amont")]=c("modifie manuellement",troncon_bassin[troncon_bassin$Id_BDCARTHAGE==417003323,c("nouveau_noeud_amont", "dmer_amont","nouveau_noeud_aval","dmer_aval")]) 
    noeuds_source_bassin=noeuds_source_bassin[noeuds_source_bassin$Id_BDCARTHAGE!=417003184,]
  }

#############  
  #parcours par noeud_mer
  pb_noeud_mer <- tkProgressBar("noeud_mer en cours", paste("1 / ",dim(noeuds_mer_bassin)[1],sep=""),1, dim(noeuds_mer_bassin)[1], 1)
  for(num_noeud_mer in 1:dim(noeuds_mer_bassin)[1])
  {
    noeud_mer_en_cours=noeuds_mer_bassin[num_noeud_mer,"Id_BDCARTHAGE"]
    #noeud_mer_en_cours=300041066 bv ers_full avec quelques defluence
    setTkProgressBar(pb_noeud_mer,num_noeud_mer,label=paste(noeud_mer_en_cours," : ",num_noeud_mer," / ",dim(noeuds_mer_bassin)[1],sep=""))
    
    #selection des noeuds sources ... du noeud_mer
    noeuds_source_bassin_noeud_mer=noeuds_source_bassin[noeuds_source_bassin$noeud_mer==noeud_mer_en_cours,]
   # if(dim(noeuds_source_bassin_noeud_mer)[1]==0) #cas des noeud mer "orphelin", cf noeud : 448000227 
#      next
    
    noeuds_noeud_mer=noeuds_bassin[noeuds_bassin$noeud_mer==noeud_mer_en_cours,]
    troncon_noeud_mer=troncon_bassin[troncon_bassin$noeud_mer==noeud_mer_en_cours,]

    #initialisation
    #noeuds_en_attente=NULL
    noeuds_aval_ok=noeuds_source_bassin_noeud_mer$Id_BDCARTHAGE
    
    #verifie qu'il n'y a pas des sources oubliées (genre canal sur plusieurs bassins)
    source_noeud_mer=unique(troncon_noeud_mer[!troncon_noeud_mer$nouveau_noeud_amont %in% troncon_noeud_mer$nouveau_noeud_aval,"nouveau_noeud_amont"])
    if(length(source_noeud_mer)>length(noeuds_aval_ok))
    {
      #identification des noeuds à rajouter
      source_a_ajouter=source_noeud_mer[!source_noeud_mer %in% noeuds_aval_ok]
      #ajout des sources
      noeuds_aval_ok=c(noeuds_aval_ok,source_a_ajouter)
      noeuds_noeud_mer[noeuds_noeud_mer$Id_BDCARTHAGE %in% source_a_ajouter,c("noeud_source","distance_source","distance_source_cumulee","strahler","niveau_defluence","type_noeud_source")]=data.frame(noeuds_noeud_mer[noeuds_noeud_mer$Id_BDCARTHAGE %in% source_a_ajouter ,"Id_BDCARTHAGE"],0,0,1,1,"ajout")
    } 
 
     if(length(noeuds_aval_ok)==0) #cas des noeud mer "orphelin", cf noeud : 448000227 
      next
 
    i=0
    reste=TRUE

##########
    #début de la boucle
    # parcours par troncon et noeud
    pb_niveau <- tkProgressBar("niveau en cours", "1",1, 2*dim(troncon_noeud_mer)[1], 1)
    while(reste)
    {
      i=i+1
      setTkProgressBar(pb_niveau,i,label=paste(i,"/",2*dim(troncon_noeud_mer)[1],sep=""))
      
      #identification des troncons à parcourir
      index_troncon_en_cours = (1:dim(troncon_noeud_mer)[1])[(troncon_noeud_mer$nouveau_noeud_amont %in% noeuds_aval_ok)]
      # et des noeuds aval correspondant
      index_noeuds_aval_en_cours=match(troncon_noeud_mer[index_troncon_en_cours,"nouveau_noeud_aval"], noeuds_noeud_mer$Id_BDCARTHAGE)
      #gestion des noeuds aval qui ne sont pas dans la bv (à cause canal sans doute)
      if(sum(is.na(index_noeuds_aval_en_cours))>0)
      {
        index_troncon_en_cours=index_troncon_en_cours[!is.na(index_noeuds_aval_en_cours)] #élimination dans index troncon
        index_noeuds_aval_en_cours=index_noeuds_aval_en_cours[!is.na(index_noeuds_aval_en_cours)] # et dans index noeuds aval
      }
      
      #noeuds source et distance source et source cumulée et niveau
      #index correspondance troncon / noeud amont
      index_noeud_amont=match(troncon_noeud_mer[index_troncon_en_cours,"nouveau_noeud_amont"],noeuds_noeud_mer$Id_BDCARTHAGE)
      if(i>1) #pour la source traitement à part (voir + bas le else)
      {
        #transmission du noeud source et de son type
        troncon_noeud_mer[index_troncon_en_cours,c("noeud_source","type_noeud_source")]=noeuds_noeud_mer[index_noeud_amont,c("noeud_source","type_noeud_source")]
        #calcul de la distance source et source cumulée
        troncon_noeud_mer[index_troncon_en_cours,"distance_source_aval"]=noeuds_noeud_mer[index_noeud_amont,"distance_source"]+troncon_noeud_mer[index_troncon_en_cours,"longueur"]
        troncon_noeud_mer[index_troncon_en_cours,"distance_source_cumulee_aval"]=noeuds_noeud_mer[index_noeud_amont,"distance_source_cumulee"]+troncon_noeud_mer[index_troncon_en_cours,"longueur"]
      } else {
        troncon_noeud_mer[index_troncon_en_cours,c("noeud_source","distance_source_aval","distance_source_cumulee_aval","type_noeud_source")]=data.frame(troncon_noeud_mer[index_troncon_en_cours,"nouveau_noeud_amont"],troncon_noeud_mer[index_troncon_en_cours,"longueur"],troncon_noeud_mer[index_troncon_en_cours,"longueur"],noeuds_noeud_mer[index_noeud_amont,"type_noeud_source"])
      }
      #assignation du niveau
      troncon_noeud_mer[index_troncon_en_cours,"niveau"]=i
      #assignation du rang de strahler
      troncon_noeud_mer[index_troncon_en_cours,"strahler"]=noeuds_noeud_mer[index_noeud_amont,"strahler"]
      #assignation du niveau_defluence
      troncon_noeud_mer[index_troncon_en_cours,"niveau_defluence"]=noeuds_noeud_mer[index_noeud_amont,"niveau_defluence"]
      
      #assignation du id_carthage_bis pour les niveau_defluence <1 
      if(sum(troncon_noeud_mer[index_troncon_en_cours,"niveau_defluence"]<1)>0) #il y a des defluences
      {
        index_defluence=index_troncon_en_cours[troncon_noeud_mer[index_troncon_en_cours,"niveau_defluence"]<1]
        #--> création d'un nouveau (noeud amont =NA, il faut mettre le nouevau) 
        index_nouveau_carthage=index_defluence[is.na(noeuds_noeud_mer[match(troncon_noeud_mer[index_defluence,"nouveau_noeud_amont"],noeuds_noeud_mer$Id_BDCARTHAGE),"id_carthage_bis"])]
        if(length(index_nouveau_carthage)>0) #création du nouveau
          troncon_noeud_mer[index_nouveau_carthage,"id_carthage_bis"]=paste(troncon_noeud_mer[index_nouveau_carthage,"nouveau_noeud_amont"],"d",sep="")
        #ou conserve l'ancien (transmet celui de l'amont)
        index_ancien_carthage=index_defluence[!is.na(noeuds_noeud_mer[match(troncon_noeud_mer[index_defluence,"nouveau_noeud_amont"],noeuds_noeud_mer$Id_BDCARTHAGE),"id_carthage_bis"])]
        if(length(index_ancien_carthage)>0) #création du nouveau
          troncon_noeud_mer[index_ancien_carthage,"id_carthage_bis"]=noeuds_noeud_mer[match(troncon_noeud_mer[index_ancien_carthage,"nouveau_noeud_amont"],noeuds_noeud_mer$Id_BDCARTHAGE),"id_carthage_bis"]
      }
      
      #assignation de la distance sur affluent de la défluence
      troncon_noeud_mer[index_troncon_en_cours,"distance_affluent_defluence"]=noeuds_noeud_mer[index_noeud_amont,"distance_affluent_defluence"]
            
      #remplissage des noeuds aval (les noeuds qui apparaissent plus d'une fois --> confluence)      
      noeuds_noeud_mer[index_noeuds_aval_en_cours,c("noeud_source","distance_source","distance_source_cumulee","type_noeud_source")]=troncon_noeud_mer[index_troncon_en_cours,c("noeud_source","distance_source_aval","distance_source_cumulee_aval","type_noeud_source")]
      
      #id_carthage_bis pour les défluences --> reprend celui du troncon
      index_noeuds_aval_en_cours_defluence=match(troncon_noeud_mer[index_troncon_en_cours[troncon_noeud_mer[index_troncon_en_cours,"niveau_defluence"]<1],"nouveau_noeud_aval"], noeuds_noeud_mer$Id_BDCARTHAGE)
      if(length(index_noeuds_aval_en_cours_defluence)>0)
        noeuds_noeud_mer[index_noeuds_aval_en_cours_defluence,"id_carthage_bis"]=troncon_noeud_mer[index_troncon_en_cours[troncon_noeud_mer[index_troncon_en_cours,"niveau_defluence"]<1],"id_carthage_bis"]
      
      #remplit le niveau défluence avec celui de l'amont / nbre de défluence
      noeuds_noeud_mer[index_noeuds_aval_en_cours,c("niveau_defluence")]=troncon_noeud_mer[index_troncon_en_cours,"niveau_defluence"]/noeuds_noeud_mer[index_noeuds_aval_en_cours,c("nb_defluence")]
      
      #rempli strahler pour les non confluence (avec le strahler de leur troncon)
      id_noeud_nonconfluence=(1:dim(noeuds_noeud_mer[index_noeuds_aval_en_cours,])[1])[noeuds_noeud_mer[index_noeuds_aval_en_cours,"nb_confluence"]==1]
      if(length(id_noeud_nonconfluence)>0 & sum(is.na(id_noeud_nonconfluence))==0)  #s'il y a des non confluences
        noeuds_noeud_mer[index_noeuds_aval_en_cours[id_noeud_nonconfluence],"strahler"]=troncon_noeud_mer[index_troncon_en_cours[id_noeud_nonconfluence],"strahler"]

############
      #examen des confluences
############
      if(sum(noeuds_noeud_mer[index_noeuds_aval_en_cours,"statut"] %in% c("conflu_deflu","confluence"))>0) #vérifie s'il y a des confluences
      {
        conflu_a_exam=data.frame(id=noeuds_noeud_mer[index_noeuds_aval_en_cours,][noeuds_noeud_mer[index_noeuds_aval_en_cours,"statut"] %in% c("conflu_deflu","confluence"),"Id_BDCARTHAGE"],nb_confluence=noeuds_noeud_mer[index_noeuds_aval_en_cours,][noeuds_noeud_mer[index_noeuds_aval_en_cours,"statut"] %in% c("conflu_deflu","confluence"),"nb_confluence"],ok=NA)
        conflu_a_exam=unique(conflu_a_exam) #obligé car noeud confluence apparaissent plus d'un fois
        for(num_confl in 1:dim(conflu_a_exam)[1])
        {
          #selection des troncons en amont de la confluence
          troncon_conflu=troncon_noeud_mer[troncon_noeud_mer$nouveau_noeud_aval==conflu_a_exam[num_confl,"id"],]
          #vérification du nb troncon
          if(dim(troncon_conflu)[1]!=conflu_a_exam[num_confl,"nb_confluence"]) #pb du aux canaux
          {
            warning(paste("pas le bon nb de défluence / num_noeud_mer=",num_noeud_mer," / niveau : ", i," / noeud en question = ",conflu_a_exam[num_confl,"id"],sep=""),call.=FALSE)
            #stopifnot(conflu_a_exam[num_confl,"nb_confluence"]-dim(troncon_conflu)[1]==1) #vérifie qu'un seul troncon déconne
          }
          #vérifie si tout les troncons amont sont parcouru : si sum>0 --> non
          conflu_a_exam[num_confl,"ok"]=(sum(is.na(troncon_conflu$noeud_source))==0)
          #traitement des conflu OK --> ie on a exploré toutes les confluences --> on pourra poursuivre ; il faut remplir correctement noeud
          
          
          
          if(conflu_a_exam[num_confl,"ok"]==TRUE)
          {
            #identification du noeud concerné
            index_noeud_aval_confluence=match(conflu_a_exam[num_confl,"id"],noeuds_noeud_mer$Id_BDCARTHAGE)
            #identifie si des troncons en amont sont en défluence
            if(sum(troncon_conflu$niveau_defluence<1)>0)
            {
####### DEFLUENCE
              #cas 1 : tous les troncons amont sont en defluence
              if(sum(troncon_conflu$niveau_defluence<1)==dim(troncon_conflu)[1])
              {
                #forcage par le code cours d'eau
                code_eau_aval=unique(troncon_noeud_mer[troncon_noeud_mer$nouveau_noeud_amont==conflu_a_exam[num_confl,"id"],"cours_d_eau"])
                code_eau_amont=troncon_conflu[,c("Id_BDCARTHAGE","niveau_defluence","cours_d_eau")]
                if(sum(is.na(code_eau_aval))==0) #un code cours d'eau aval existe ==> forcage par le code hydro
                {
                  if(length(code_eau_aval)==1) # un seul cours d'eau aval
                  {
                    if(sum(code_eau_aval %in% code_eau_amont$cours_d_eau)==1) #un seul cours d'eau amont correspond
                    {
                      troncon_source=troncon_conflu[troncon_conflu$Id_BDCARTHAGE %in% code_eau_amont[code_eau_amont$cours_d_eau %in% code_eau_aval,"Id_BDCARTHAGE"],]
                    } else { #1 aval plusieurs amont ou 0 amont
                      if(sum(code_eau_aval %in% code_eau_amont$cours_d_eau)==0)
                      {
                        troncon_source=troncon_conflu[troncon_conflu$distance_source_aval==max(troncon_conflu$distance_source_aval),][1,] #le plus éloigné
                      } else { #plusieurs amont
                        troncon_source=troncon_conflu[troncon_conflu$Id_BDCARTHAGE %in% code_eau_amont[code_eau_amont$cours_d_eau %in% code_eau_aval,"Id_BDCARTHAGE"],] #sélectionne les amont correspondant
                        troncon_source=troncon_source[troncon_source$distance_source_aval==min(troncon_source$distance_source_aval),][1,] #choisi le plus cours chemin
                      }
                    }
                  } else { #plusieurs cours d'eau aval
                    if(sum(code_eau_aval %in% code_eau_amont$cours_d_eau)==1) #un seul cours d'eau amont correspond
                    {
                      troncon_source=troncon_conflu[troncon_conflu$Id_BDCARTHAGE %in% code_eau_amont[code_eau_amont$cours_d_eau %in% code_eau_aval,"Id_BDCARTHAGE"],]
                    } else { #1 aval plusieurs amont
                      troncon_source=troncon_conflu[troncon_conflu$Id_BDCARTHAGE %in% code_eau_amont[code_eau_amont$cours_d_eau %in% code_eau_aval,"Id_BDCARTHAGE"],] #sélectionne les amont correspondant
                      troncon_source=troncon_source[troncon_source$distance_source_aval==max(troncon_source$distance_source_aval),][1,] #choisi le plus long chemin
                    }
                  }
                } else {
                  if(length(unique(troncon_conflu$noeud_source))==1) #vérifie que c'est la même défluence
                  {
                    #troncon source = la plus faible distance
                    troncon_source=troncon_conflu[troncon_conflu$distance_source_aval==min(troncon_conflu$distance_source_aval),][1,]
                  } else { #si plus d'une déflunce --> forcage
                    warning(paste("deux défluences différentes se rencontrent / num_noeud_mer=",num_noeud_mer," / niveau : ", i," / noeud en question = ",conflu_a_exam[num_confl,"id"],sep=""),call.=FALSE)
                    if(sum(troncon_conflu$type_noeud_source=="canal")>0 & sum(troncon_conflu$type_noeud_source=="vraie")==1) #forcage sur le type de source
                    { #gère une seule source vraie
                      troncon_source=troncon_conflu[troncon_conflu$type_noeud_source=="vraie" & troncon_conflu$niveau_defluence<1,]
                    } else { 
                    #forcage par le code cours d'eau
                      code_eau_aval=unique(troncon_noeud_mer[troncon_noeud_mer$nouveau_noeud_amont==conflu_a_exam[num_confl,"id"],"cours_d_eau"])
                      code_eau_amont=troncon_conflu[,c("Id_BDCARTHAGE","niveau_defluence","cours_d_eau")]
                      if(sum(code_eau_aval %in% code_eau_amont$cours_d_eau)==1 & (length(code_eau_aval)==1) & sum(is.na(code_eau_aval))==0)
                      {
                        troncon_source=troncon_conflu[troncon_conflu$Id_BDCARTHAGE %in% code_eau_amont[code_eau_amont$cours_d_eau %in% code_eau_aval,"Id_BDCARTHAGE"],]
                        if(dim(troncon_source)[1]>1) #plus d'un troncon selectionné
                          troncon_source=troncon_source[sort(troncon_source$strahler,index=TRUE,decreasing=TRUE)$ix[1],] #selection du plus gros rang de strahler
                        if(dim(troncon_source)[1]>1) #tjs plus d'un troncon selectionné
                          troncon_source=troncon_source[sort(troncon_source$distance_source_cumulee_aval,index=TRUE,decreasing=TRUE)$ix[1],] #selection du gros (dist cumul
                      } else { # ou le troncon le plus eloigné = réf pour la source et pour distance source
                        troncon_source=troncon_conflu[troncon_conflu$distance_source_aval==max(troncon_conflu$distance_source_aval),][1,] #1 : en cas d'égalité
                        stopifnot(dim(troncon_source)[1]==1)
                      }
                    }
                  }
                  #affectation de la source
                  noeuds_noeud_mer[index_noeud_aval_confluence,"noeud_source"]=troncon_source$noeud_source
                  #calcul des distances source
                  noeuds_noeud_mer[index_noeud_aval_confluence,"distance_source"]=troncon_source$distance_source_aval
                }
                
                #calcul des distances cumulées
                noeuds_noeud_mer[index_noeud_aval_confluence,"distance_source_cumulee"]=min(troncon_conflu$distance_source_cumulee_aval-troncon_conflu$distance_affluent_defluence) + sum(troncon_conflu$distance_affluent_defluence)
                #calcul du rang de strahler
                noeuds_noeud_mer[index_noeud_aval_confluence,"strahler"]=max(troncon_conflu$strahler)
                #calcul du niveau défluence
                noeuds_noeud_mer[index_noeud_aval_confluence,"niveau_defluence"]=(sum(troncon_conflu$niveau_defluence))/noeuds_noeud_mer[index_noeud_aval_confluence,"nb_defluence"]
                #distance cumulée affluent --> somme des défluences
                noeuds_noeud_mer[index_noeud_aval_confluence,"distance_affluent_defluence"]=sum(troncon_conflu$distance_affluent_defluence)
                
              } else { #cas 2: 1 des troncons est un affluent en fait
                 #forcage par le code cours d'eau
                code_eau_aval=unique(troncon_noeud_mer[troncon_noeud_mer$nouveau_noeud_amont==conflu_a_exam[num_confl,"id"],"cours_d_eau"])
                code_eau_amont=troncon_conflu[,c("Id_BDCARTHAGE","niveau_defluence","cours_d_eau")]
                if(sum(is.na(code_eau_aval))==0) #un code cours d'eau aval existe ==> forcage par le code hydro
                {
                  if(length(code_eau_aval)==1) # un seul cours d'eau aval
                  {
                    if(sum(code_eau_amont$cours_d_eau %in% code_eau_aval)==1) #un seul cours d'eau amont correspond
                    {
                      troncon_source=troncon_conflu[troncon_conflu$Id_BDCARTHAGE %in% code_eau_amont[code_eau_amont$cours_d_eau %in% code_eau_aval,"Id_BDCARTHAGE"],]
                    } else { #1 aval plusieurs amont ou 0 amont
                      if(sum(code_eau_aval %in% code_eau_amont$cours_d_eau)==0)
                      {
                        troncon_source=troncon_conflu[troncon_conflu$distance_source_aval==max(troncon_conflu$distance_source_aval),][1,] #le plus éloigné
                      } else { #plusieurs amont
                        troncon_source=troncon_conflu[troncon_conflu$Id_BDCARTHAGE %in% code_eau_amont[code_eau_amont$cours_d_eau %in% code_eau_aval,"Id_BDCARTHAGE"],] #sélectionne les amont correspondant
                        troncon_source=troncon_source[troncon_source$distance_source_cumulee_aval==max(troncon_source$distance_source_cumulee_aval),][1,] #choisi le plus "gros"
                      }
                    }
                  } else { #plusieurs cours d'eau aval
                    if(sum(code_eau_aval %in% code_eau_amont$cours_d_eau)==1) #un seul cours d'eau amont correspond
                    {
                      troncon_source=troncon_conflu[troncon_conflu$Id_BDCARTHAGE %in% code_eau_amont[code_eau_amont$cours_d_eau %in% code_eau_aval,"Id_BDCARTHAGE"],]
                    } else { #plusieurs aval plusieurs amont
                      troncon_source=troncon_conflu[troncon_conflu$Id_BDCARTHAGE %in% code_eau_amont[code_eau_amont$cours_d_eau %in% code_eau_aval,"Id_BDCARTHAGE"],] #sélectionne les amont correspondant
                      troncon_source=troncon_source[troncon_source$distance_source_aval==max(troncon_source$distance_source_aval),][1,] #choisi le plus long chemin
                    }
                  }
                  #noeud_source
                  noeuds_noeud_mer[index_noeud_aval_confluence,"noeud_source"]=troncon_source$noeud_source
                  #calcul des distances source
                  noeuds_noeud_mer[index_noeud_aval_confluence,"distance_source"]=troncon_source$distance_source_aval
                  #calcul des distances cumulées
                  noeuds_noeud_mer[index_noeud_aval_confluence,"distance_source_cumulee"]=sum(troncon_conflu$distance_source_cumulee)
                  #calcul du rang de strahler
                  noeuds_noeud_mer[index_noeud_aval_confluence,"strahler"]=fun_strahler(troncon_conflu$strahler)
                  #niveau defluence à 1
                  noeuds_noeud_mer[index_noeud_aval_confluence,"niveau_defluence"]=1         
                } else {
                  ##vérifie que le prétendu affluent en est bien 1
#                  #verif 1 --> code hydro
#                  code_eau_aval=unique(troncon_noeud_mer[troncon_noeud_mer$nouveau_noeud_amont==conflu_a_exam[num_confl,"id"],"cours_d_eau"])
#                  code_eau_amont=troncon_conflu[,c("Id_BDCARTHAGE","niveau_defluence","cours_d_eau")]
#                  if(sum(code_eau_aval %in% code_eau_amont$cours_d_eau)==1 & (length(code_eau_aval)==1) & sum(is.na(code_eau_aval))==0)
#                  {
#                    verif1=!(min(code_eau_amont[code_eau_amont$cours_d_eau %in% code_eau_aval,"niveau_defluence"])==1)
#                  } else
                    verif1=TRUE
                  
                  #verif 2 --> rang de Strahler
                  verif2=max(troncon_conflu[troncon_conflu$niveau_defluence<1,"strahler"])<=max(troncon_conflu[troncon_conflu$niveau_defluence<1,"strahler"])
                  
                  #verif 3 --> distance cumulée
                  verif3=max(troncon_conflu[troncon_conflu$niveau_defluence<1,"distance_source_cumulee_aval"])<=max(troncon_conflu[troncon_conflu$niveau_defluence<1,"distance_source_cumulee_aval"])
                  
                  if(verif1 & verif2 & verif3) #l'affluent est bien un affluent
                  {
#                    #forcage par le code cours d'eau (y compris sur le prétendu affluent)
#                      code_eau_aval=unique(troncon_noeud_mer[troncon_noeud_mer$nouveau_noeud_amont==conflu_a_exam[num_confl,"id"],"cours_d_eau"])
#                      code_eau_amont=troncon_conflu[,c("Id_BDCARTHAGE","cours_d_eau")]
#                      if(sum(!((code_eau_aval %in%  code_eau_amont$cours_d_eau) & (length(code_eau_aval)==1) & sum(is.na(code_eau_aval))==0 & sum(code_eau_amont$cours_d_eau %in% code_eau_aval)==1))==0)
#                      {
#                        troncon_source=troncon_conflu[troncon_conflu$Id_BDCARTHAGE==code_eau_amont[code_eau_amont$cours_d_eau %in% code_eau_aval,"Id_BDCARTHAGE"],]
#                      } else {
                       if(length(troncon_conflu[troncon_conflu$niveau_defluence<1,"noeud_source"])==1) #une seule defluence
                      {
                        troncon_source=troncon_conflu[troncon_conflu$niveau_defluence<1,]
                      } else { #si plus d'une défluence --> forcage
                        warning(paste("deux défluences différentes se rencontrent / num_noeud_mer=",num_noeud_mer," / niveau : ", i," / noeud en question = ",conflu_a_exam[num_confl,"id"],sep=""),call.=FALSE)
                        if(sum(troncon_conflu[troncon_conflu$niveau_defluence<1,"type_noeud_source"]=="canal")>0 & sum(troncon_conflu[troncon_conflu$niveau_defluence<1,"type_noeud_source"]=="vraie")==1) #forcage sur le type de source
                        {
                          troncon_source=troncon_conflu[troncon_conflu$type_noeud_source=="vraie" & troncon_conflu$niveau_defluence<1,]
                        } else { 
                        #le troncon le plus eloigné = réf pour la source et pour distance source
                        troncon_source=troncon_conflu[troncon_conflu$niveau_defluence<1,][troncon_conflu[troncon_conflu$niveau_defluence<1,"distance_source_aval"]==max(troncon_conflu[troncon_conflu$niveau_defluence<1,"distance_source_aval"]),][1,] #1 en cas d'égalité
                        }
                      }
#                    }
                  #noeud_source
                  noeuds_noeud_mer[index_noeud_aval_confluence,"noeud_source"]=troncon_source$noeud_source
                  #calcul des distances source --> min des défluence
                  noeuds_noeud_mer[index_noeud_aval_confluence,"distance_source"]=min(troncon_conflu[troncon_conflu$niveau_defluence<1,"distance_source_aval"])
                  #calcul des distances cumulées
                  noeuds_noeud_mer[index_noeud_aval_confluence,"distance_source_cumulee"]=min(troncon_conflu[troncon_conflu$niveau_defluence<1,"distance_source_cumulee_aval"]) + sum(troncon_conflu[troncon_conflu$niveau_defluence==1,"distance_source_cumulee_aval"])
                  #calcul du rang de strahler --> max = strahler de la défluence + strahler de l'affluent
                  noeuds_noeud_mer[index_noeud_aval_confluence,"strahler"]=fun_strahler(c(max(troncon_conflu[troncon_conflu$niveau_defluence<1,"strahler"]),troncon_conflu[troncon_conflu$niveau_defluence==1,"strahler"]))
                  #calcul du niveau défluence --> -1 pour enlever l'affluent
                  noeuds_noeud_mer[index_noeud_aval_confluence,"niveau_defluence"]=(sum(troncon_conflu[troncon_conflu$niveau_defluence<1,"niveau_defluence"]))/noeuds_noeud_mer[index_noeud_aval_confluence,"nb_defluence"]
                  #assignation de la distance cumulée affluent --> distance des affluent déjà cumulé sur les défluences + dcum affluent
                  noeuds_noeud_mer[index_noeud_aval_confluence,"distance_affluent_defluence"]=sum(troncon_conflu[troncon_conflu$niveau_defluence<1,"distance_affluent_defluence"]) + sum(troncon_conflu[troncon_conflu$niveau_defluence==1,"distance_source_cumulee_aval"])                  
                  } else { #l'affluent n'est pas un affluent --> on considère que les défluences sont des affluents                   
                    if(!verif1) #foracage par cours d'eau
                    {
                      troncon_source=troncon_conflu[troncon_conflu$Id_BDCARTHAGE==code_eau_amont[code_eau_amont$cours_d_eau %in% code_eau_aval,"Id_BDCARTHAGE"],]
                    } else { #autre que cours d'eau
                      if(!verif2) #strahler plus élevé
                      {
                        troncon_source=troncon_conflu[troncon_conflu$strahler==max(troncon_conflu$strahler),]
                      } else { #distance cum plus élevé
                        troncon_source=troncon_conflu[troncon_conflu$distance_source_cumulee_aval==max(troncon_conflu$distance_source_cumulee_aval),]
                      }
                    }
                    #noeud_source
                    noeuds_noeud_mer[index_noeud_aval_confluence,"noeud_source"]=troncon_source$noeud_source
                    #calcul des distances source
                    noeuds_noeud_mer[index_noeud_aval_confluence,"distance_source"]=troncon_source$distance_source_aval
                    #calcul des distances cumulées
                    noeuds_noeud_mer[index_noeud_aval_confluence,"distance_source_cumulee"]=sum(troncon_conflu$distance_source_cumulee)
                    #calcul du rang de strahler
                    noeuds_noeud_mer[index_noeud_aval_confluence,"strahler"]=fun_strahler(troncon_conflu$strahler)
                    #niveau defluence à 1
                    noeuds_noeud_mer[index_noeud_aval_confluence,"niveau_defluence"]=1
                  } # end faux affluent               
                }
              }
              
              #--> confluence = fin de la défluence
              if(noeuds_noeud_mer[index_noeud_aval_confluence,"niveau_defluence"]==1) 
              {
                #il faut la remettre à zéro la distance cumulée
                noeuds_noeud_mer[index_noeud_aval_confluence,"distance_affluent_defluence"]=0
              }
########
# CONFLUENCE NORMALE              
            } else { #confluence normale
              ##recherche du noeuds source
              #recherche des code cours d'eau aval
              code_eau_amont=troncon_conflu[,c("Id_BDCARTHAGE","cours_d_eau")]
              if(sum(!is.na(code_eau_amont$cours_d_eau))>0) #au moins un des troncon amont a un code cours d'eau --> forcage sur le code hydro
              {
                code_eau_aval=troncon_noeud_mer[troncon_noeud_mer$nouveau_noeud_amont==conflu_a_exam[num_confl,"id"],"cours_d_eau"]
                id_troncon_source=code_eau_amont[!is.na(code_eau_amont$cours_d_eau),"Id_BDCARTHAGE"][code_eau_amont[!is.na(code_eau_amont$cours_d_eau),"cours_d_eau"] %in% code_eau_aval]
                if(length(id_troncon_source)==0)  #si pas de code hydro en aval (code=NA) --> pas de possibilité de forçage, on revient à la distance la + longue
                {
                  if(sum(troncon_conflu[,"type_noeud_source"]=="canal")>0 & sum(troncon_conflu[,"type_noeud_source"]=="vraie")==1) #forcage sur le type de source
                  { #gèreune seule source vraie
                    troncon_source=troncon_conflu[troncon_conflu$type_noeud_source=="vraie",]
                  } else { #le troncon le plus eloigné = réf pour la source et pour distance source
                  troncon_source=troncon_conflu[troncon_conflu$distance_source_aval==max(troncon_conflu$distance_source_aval),][1,]
                  }
                }
                if(length(id_troncon_source)==1) # 1 seul code hydro aval
                  troncon_source=troncon_conflu[troncon_conflu$Id_BDCARTHAGE==id_troncon_source,]
                if(length(id_troncon_source)>1) #plusieurs code hydro
                { #forcage sur les autres critères + warning
                  warning(paste("plus d'une source avec un code hydro correspondent / num_noeud_mer=",num_noeud_mer," / niveau : ", i," / noeud en question = ",conflu_a_exam[num_confl,"id"],sep=""),call.=FALSE)
                  if(sum(troncon_conflu[,"type_noeud_source"]=="canal")>0 & sum(troncon_conflu[,"type_noeud_source"]=="vraie")==1) #forcage sur le type de source
                  {#gère une seule source vraie
                    troncon_source=troncon_conflu[troncon_conflu$type_noeud_source=="vraie",]
                  } else { #le troncon le plus eloigné = réf pour la source et pour distance source
                  troncon_source=troncon_conflu[troncon_conflu$distance_source_aval==max(troncon_conflu$distance_source_aval),]
                  }
                }
              } else {
                if(sum(troncon_conflu[,"type_noeud_source"]=="canal")>0 & sum(troncon_conflu[,"type_noeud_source"]=="vraie")==1) #forcage sur le type de source
                {  #gère une seule source vraie
                  troncon_source=troncon_conflu[troncon_conflu$type_noeud_source=="vraie",]
                } else { #le troncon le plus eloigné = réf pour la source et pour distance source
                troncon_source=troncon_conflu[troncon_conflu$distance_source_aval==max(troncon_conflu$distance_source_aval),][1,] #1 en cas d'égalité
                }
              }
              noeuds_noeud_mer[noeuds_noeud_mer$Id_BDCARTHAGE ==conflu_a_exam[num_confl,"id"],c("noeud_source","distance_source")]=troncon_source[,c("noeud_source", "distance_source_aval")]
              #calcul des distances cumulées
              noeuds_noeud_mer[noeuds_noeud_mer$Id_BDCARTHAGE ==conflu_a_exam[num_confl,"id"],"distance_source_cumulee"]=sum(troncon_conflu$distance_source_cumulee_aval)
              #calcul du rang de strahler
              noeuds_noeud_mer[noeuds_noeud_mer$Id_BDCARTHAGE ==conflu_a_exam[num_confl,"id"],"strahler"]=fun_strahler(troncon_conflu$strahler )
            }
          } #end if conluence OK
        } #end for confluence
      } else { #if confluence
        conflu_a_exam=NULL
      }   #end else
      #tous les noeuds aval
      noeuds_aval_tous=noeuds_noeud_mer[unique(index_noeuds_aval_en_cours),"Id_BDCARTHAGE"]    
      #noeuds confluence pour lequel tous les affluents non pas été parcouru
      noeuds_en_attente=conflu_a_exam[conflu_a_exam$ok==FALSE,"id"]
      #ceux qui sont prets pour continuer
      noeuds_aval_ok=noeuds_aval_tous[!(noeuds_aval_tous %in%noeuds_en_attente)] 

      reste=!(length(noeuds_aval_tous)==1 & sum(noeuds_aval_tous==noeud_mer_en_cours)==1) #sort de la boucle while si le seul noeud aval est le noeud_mer
      reste = reste & i<(2*dim(troncon_noeud_mer)[1]) #ou si le nombre de niveau > 2 * nombre de troncons
      reste=reste & length(noeuds_aval_tous)>0
      if(!reste) #en cas de sortie, note le niveau de sortie et la raison (arrivée à la mer ou dépassement nb niveau)
      {
        noeuds_mer_bassin[num_noeud_mer,"niveau_sortie"]=i
        noeuds_mer_bassin[num_noeud_mer,"sortie_en_depassement"]=i>=(2*dim(troncon_noeud_mer)[1])
        if(length(noeuds_aval_tous)==0) 
          noeuds_mer_bassin[num_noeud_mer,"sortie_en_depassement"]=TRUE
      }
      
      #reste=reste & i<138
    } #end while
    close(pb_niveau)
    #sauvegarde des données du BV
    save(noeuds_noeud_mer,troncon_noeud_mer,i, file=paste("EDAcommun/data/chainage/parcours_source/sauvegarde_bassin_",bassin,"/BV_",noeud_mer_en_cours,".RData",sep=""))
    #ajout aux données du bassin
    noeuds_bassin_final=ajout_data(noeuds_bassin_final,noeuds_noeud_mer)
    troncon_bassin_final=ajout_data(troncon_bassin_final,troncon_noeud_mer)
    save(noeuds_bassin_final, file=paste("EDAcommun/data/chainage/parcours_source/sauvegarde_bassin_",bassin,"/noeuds_entier_",bassin,".RData",sep=""))
    save(troncon_bassin_final, file=paste("EDAcommun/data/chainage/parcours_source/sauvegarde_bassin_",bassin,"/troncons_entier_",bassin,".RData",sep=""))  
  } #end for noeud_mer
  close(pb_noeud_mer)
  
#  write.table(noeuds_noeud_mer,file="EDAcommun/data/chainage/parcours_source/test/noeuds8.txt",sep="\t",row.names=FALSE)
#  write.table(troncon_noeud_mer,file="EDAcommun/data/chainage/parcours_source/test/troncons8.txt",sep="\t",row.names=FALSE)
  #sauvegarde du bassin entier
  save(noeuds_bassin_final,troncon_bassin_final,noeuds_mer_bassin, file=paste("EDAcommun/data/chainage/parcours_source/sauvegarde_bassin_",bassin,"/noeud&troncon_final_",bassin,".RData",sep=""))
#  write.table(noeuds_bassin_final,file="EDAcommun/data/chainage/parcours_source/test/noeuds_final5.txt",sep="\t",row.names=FALSE)
#  write.table(troncon_bassin_final,file="EDAcommun/data/chainage/parcours_source/test/troncons_final5.txt",sep="\t",row.names=FALSE)
  ####
  noeuds_final=ajout_data(noeuds_final,noeuds_bassin_final)
  troncons_final=ajout_data(troncons_final,troncon_bassin_final)
  ####
} #end for bassin
close(pb_bassin)

save(noeuds_final,troncons_final, file=paste("EDAcommun/data/chainage/parcours_source/noeud&troncon_final.RData",sep=""))

write.table(troncons_final,file="EDAcommun/data/chainage/parcours_source/test/troncons_final_total.txt",sep="\t",row.names=FALSE)
write.table(noeuds_final,file="EDAcommun/data/chainage/parcours_source/test/noeuds_final_total.txt",sep="\t",row.names=FALSE)

#control des rang de strahler
PMC=read.table("EDAcommun/data/chainage/strahler/OrdresPMC-LoireBretagne_RégionsJLMN.txt",sep="\t",h=T)
synt=merge(troncons_final,PMC,by.x="Id_BDCARTHAGE",by.y="ARCHAE")
table(synt$Ordre_Corrigé_SBV ,synt$strahler)
with(synt[!(synt$Ordre_Corrigé_SBV %in% c("C","m","M")),],sum(Ordre_Corrigé_SBV ==strahler,na.rm=T)/length(strahler))
table(synt$Ordre_Corrigé_SBV ,synt$Ordre_Corrigé_SBV==synt$strahler)
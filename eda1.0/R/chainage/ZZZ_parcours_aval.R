#setwd(choose.dir(caption="choisir un dossier de travail"))
#base_access=choose.files(filters=matrix(c("base Access","*.mdb"),ncol=2))
setwd("E:/Mes documents/Mes dossiers/bd carthage/bd carthage propre france/export csv")
base_access=paste(getwd(),"/bd1.mdb",sep="")

source("E:/Mes documents/Mes dossiers/ANGUILLE/étude anguille/script/fonction_chainage.R")



require(RODBC)

canal=odbcConnectAccess(base_access)
troncon_total=sqlFetch(canal,"TRONCON_HYDROGRAPHIQUE")
troncon_valide=sqlFetch(canal,"troncon_valide3")
cours_d_eau_chaine=sqlFetch(canal,"relié")
noeud_mer=sqlFetch(canal,"noeud_mer")
odbcClose(canal)

#mise en forme
troncon_total$Code_Hydrographique_Cours_Eau=as.character(troncon_total$Code_Hydrographique_Cours_Eau)
cours_d_eau_chaine$Code_Hydrographique=as.character(cours_d_eau_chaine$Code_Hydrographique)

noeud_test="100012313"       #somme
noeud_test="100010877" #cours d'eau inconnu
noeud_test="200003055" # 2 troncon correspondent à ce numéro code troncon dans ce cas
noeud_test="500087607"   #sur bassin Loire chaine dès l'amont
noeud_test="500087722"  # sur bv Loire, à coté, pas chainé à l'amont

noeud_test=c("100012313","500107945","100010877")

troncon_amont=troncon_valide[troncon_valide$Id_BDCARTHAGE_Noeud_Initial %in% noeud_test,]

#estchaine(troncon_amont)


nbcol=100

parcours_aval=matrix(nrow=dim(troncon_amont)[1],ncol=nbcol)
parcours_aval_stop=matrix(nrow=dim(troncon_amont)[1],ncol=nbcol)
parcours_aval_cours_d_eau=matrix(nrow=dim(troncon_amont)[1],ncol=nbcol)
noeud_aval=matrix(nrow=dim(troncon_amont)[1],ncol=nbcol)
noeud_amont=matrix(nrow=dim(troncon_amont)[1],ncol=nbcol)

parcours_aval[,1]=troncon_amont$Id_BDCARTHAGE
noeud_aval[,1]=troncon_amont$Id_BDCARTHAGE_Noeud_Final
noeud_amont[,1]=troncon_amont$Id_BDCARTHAGE_Noeud_Initial

i_travail_depart=1:dim(troncon_amont)[1] #vecteur des indices sur lesquels on travail

chaine=estchaine(troncon_amont) #vérifier si des tronçon sont sur un cours d'eau chaine
i_travail=i_travail_depart[is.na(chaine)] #exclu les cours d'eau des troncon à travailler

#traitement des troncons relies
#parcours_aval[!is.na(chaine),1]=-999
parcours_aval_stop[!is.na(chaine),1:nbcol]=TRUE
parcours_aval_cours_d_eau[!is.na(chaine),1]=cours_d_eau_chaine[chaine[!is.na(chaine)],"Code_Hydrographique"]
 

i=1

###################
# vérifier sens d'écoulement
###################
while(length(i_travail)>0){
  i=i+1
  cat(i)
  troncon_a_traiter=troncon_valide[troncon_valide$Id_BDCARTHAGE %in% parcours_aval[i_travail,i-1],] #récupère les données entières des troncons
  aval=match(troncon_valide$Id_BDCARTHAGE_Noeud_Initial,troncon_a_traiter$Id_BDCARTHAGE_Noeud_Final) #identifie les troncon à l'aval des troncons traités
  troncon_aval_candidat=troncon_valide[!is.na(aval),]
  nb_candidat=tapply(rep(1,dim(troncon_aval_candidat)[1]),troncon_aval_candidat[,"Id_BDCARTHAGE_Noeud_Initial"],sum)
  troncon_OK=rownames(nb_candidat)[nb_candidat==1]
  troncon_pb=rownames(nb_candidat)[nb_candidat!=1]
  troncon_OK=troncon_aval_candidat[troncon_aval_candidat$Id_BDCARTHAGE_Noeud_Initial %in% troncon_OK,]
  troncon_pb=troncon_aval_candidat[troncon_aval_candidat$Id_BDCARTHAGE_Noeud_Initial %in% troncon_pb,]
  #### !!!!!! pb d'ordre pas sur que l'ordre des troncon soit conservé !!!!!
  i_travail_OK=i_travail[troncon_a_traiter$Id_BDCARTHAGE_Noeud_Final %in% troncon_OK$Id_BDCARTHAGE_Noeud_Initial]
  i_travail_pb=i_travail[troncon_a_traiter$Id_BDCARTHAGE_Noeud_Final %in% troncon_pb$Id_BDCARTHAGE_Noeud_Initial]
  parcours_aval[i_travail_OK,i]=troncon_OK$Id_BDCARTHAGE
  noeud_aval[i_travail_OK,i]=troncon_OK$Id_BDCARTHAGE_Noeud_Final
  noeud_amont[i_travail_OK,i]=troncon_OK$Id_BDCARTHAGE_Noeud_Initial
  parcours_aval[i_travail_pb,i]=-999
  parcours_aval_stop[i_travail_pb,i:nbcol]=TRUE

#reste : chaine + mer  
  i_travail=i_travail_depart[is.na(parcours_aval_stop[,i])]
}

##
#while(reste){
#  i=i+1
#  #troncon aval
#  if(sum(troncon_valide$Id_BDCARTHAGE_Noeud_Initial==troncon_amont$Id_BDCARTHAGE_Noeud_Final)>0)
#  {
#    if(sum(troncon_valide$Id_BDCARTHAGE_Noeud_Initial==troncon_amont$Id_BDCARTHAGE_Noeud_Final)>1){
#    #retenir celui qui a le même code cours d'eau !!!
#      eeee
#    }
#    troncon_aval=troncon_valide[troncon_valide$Id_BDCARTHAGE_Noeud_Initial==troncon_amont$Id_BDCARTHAGE_Noeud_Final,]
#    parcours_aval[,i]=troncon_aval$Id_BDCARTHAGE
#    noeud_aval[,i]=troncon_aval$Id_BDCARTHAGE_Noeud_Final
#    noeud_amont[,i]=troncon_aval$Id_BDCARTHAGE_Noeud_Initial
#    troncon_amont=troncon_aval 
#  } else
#  reste=FALSE
#}
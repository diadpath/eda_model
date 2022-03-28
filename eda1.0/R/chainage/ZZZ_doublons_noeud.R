# Nom fichier :        doublons_noeud.R
# Projet :             EDA\traitement geographique\chainage
# Version :            1.0
# Organisme :          ONEMA
# Auteur :             Laurent Beaulaton
# Contact :            laurent.beaulaton@onema.fr
# Date de creation :    21/02/2008 09:16:13
# Description :         compare les nouveux noeuds avec les existants
# Data needed
# Packages needed :     
# remarques
#
#**********************************************************************

doublons_noeud=function(troncon_candidat, noeud_existant, troncon_existant,i_=i)
{
  troncon_total=ajout_data(troncon_existant, troncon_candidat)
  rownames(troncon_total)=NULL
  
  #liste des nouveaux noeuds
  noeud_nouveau=extract_noeud_depuis_troncon(troncon_ori=troncon_candidat,sens="amont")
  noeud_nouveau$i=i_
  noeud_total=ajout_data(noeud_existant,noeud_nouveau)
  rownames(noeud_total)=NULL
  
  #recherche des doublons
  noeud_doublon_a_traiter=unique(noeud_total$Id_BDCARTHAGE[duplicated(noeud_total$Id_BDCARTHAGE)])
  noeud_doublon=noeud_total[noeud_total$Id_BDCARTHAGE %in% noeud_doublon_a_traiter,]
  
  if(dim(noeud_doublon)[1]>0)
  {
    # identification des noeuds à conserver
    noeud_dedoublonne_=tapply(noeud_doublon$dmer, noeud_doublon$Id_BDCARTHAGE, min)
    noeud_dedoublonne=data.frame(Id_BDCARTHAGE=rownames(noeud_dedoublonne_), dmer=noeud_dedoublonne_)
    
    # selectionne des troncons à conserver
    troncon_total_doublon=troncon_total[troncon_total$Id_BDCARTHAGE_amont %in% noeud_doublon_a_traiter,]
    troncon_dedoublonne=troncon_total_doublon[troncon_total_doublon$dmer_amont %in% noeud_dedoublonne$dmer,]
    #test
    if(length(unique(troncon_dedoublonne$Id_BDCARTHAGE_amont))!=dim(noeud_dedoublonne)[1]) 
      merde1
      
    #marque les troncons doublons
    troncon_total[troncon_total$troncon %in% troncon_total_doublon[!(troncon_total_doublon$troncon %in% troncon_dedoublonne$troncon),"troncon"], "fn_dist"]=0.5
    rownames(troncon_total)=NULL
    
    noeud_total_sans_doublon=noeud_total[!(noeud_total$Id_BDCARTHAGE %in% noeud_dedoublonne$Id_BDCARTHAGE),]
    noeud_total_doublon=noeud_total[(noeud_total$Id_BDCARTHAGE %in% noeud_dedoublonne$Id_BDCARTHAGE),]
    noeud_total_doublon=noeud_total_doublon[noeud_total_doublon$dmer %in% noeud_dedoublonne$dmer,]
    noeud_total=ajout_data(noeud_total_sans_doublon,noeud_total_doublon)
    #
  ##--> ça merde ici
  #  #extrait les noeuds finaux
  #  noeud_total=extract_noeud_depuis_troncon(troncon_total[troncon_total$fn_dist==1,],sens="amont")
    #test
    if(length(unique(noeud_total$Id_BDCARTHAGE))!=dim(noeud_total)[1])
      merde2
    
    rownames(noeud_total)=noeud_total$Id_BDCARTHAGE
  }
  
#  #propagation des nouvelles dmer
#    #noeud doublons remplacés
#    troncon_fait=troncon_longueur[troncon_longueur$Id_BDCARTHAGE %in% troncon_total$troncon,]
#    
#    troncon_a_verif_amont=extract_troncon_depuis_noeud(noeud_ori=data.frame(Id_BDCARTHAGE=noeud_doublon_a_traiter),troncon_a_extraire=troncon_fait,sens="amont")
#    troncon_a_verif_aval=extract_troncon_depuis_noeud(noeud_ori=data.frame(Id_BDCARTHAGE=noeud_doublon_a_traiter),troncon_a_extraire=troncon_fait,sens="aval")
#    
#    if(dim(troncon_a_verif_amont)[1]>0)
#    {
#      troncon_a_verif=parcours_1(nouveau_troncon_a_valider=troncon_a_verif_aval,sens="amont",noeud_dist_=noeud_total)
#      if(sum(noeud_total[as.character(troncon_a_verif$Id_BDCARTHAGE_amont),"dmer"]>troncon_a_verif$dmer_amont)>0)
#        merde
#    }
#    if(dim(troncon_a_verif_aval)[1]>0)
#    {
#      #implémente les nouvelles dmer sur les troncons correspondant
#      troncon_a_verif=parcours_1(nouveau_troncon_a_valider=troncon_a_verif_aval,sens="aval",noeud_dist_=noeud_total)
#      #regarde si cela entraine des modifs
#      if(sum(noeud_total[as.character(troncon_a_verif$Id_BDCARTHAGE_amont),"dmer"]>troncon_a_verif$dmer_amont)>0)
#      {
#        #noeud nécessitant la propagation des nouvelles dmer
#        noeud_a_refaire=noeud_total[as.character(troncon_a_verif$Id_BDCARTHAGE_amont),][noeud_total[as.character(troncon_a_verif$Id_BDCARTHAGE_amont),"dmer"]>troncon_a_verif$dmer_amont,"Id_BDCARTHAGE"]
#        #propagation
#        troncon_total[troncon_total$troncon %in% troncon_a_verif[troncon_a_verif$Id_BDCARTHAGE_amont %in% noeud_a_refaire,"troncon"],]=troncon_a_verif[troncon_a_verif$Id_BDCARTHAGE_amont %in% noeud_a_refaire,]
#        #preparation de la nouvelle boucle
#        nouveau_noeud_a_refaire=troncon_a_verif[troncon_a_verif$Id_BDCARTHAGE_amont %in% noeud_a_refaire,"Id_BDCARTHAGE_amont"]
#        
#      }
#    }

  return(list(troncon=troncon_total, noeud=noeud_total))
}
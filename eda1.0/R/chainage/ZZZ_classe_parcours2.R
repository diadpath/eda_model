# Nom fichier :        classe_parcours2.R
# Projet :             EDA/EDAcommun
# Version :            1.0
# Organisme :          ONEMA
# Auteur :             Laurent Beaulaton
# Contact :            laurent.beaulaton@onema.fr
# Date de creation :    04/04/2008 17:30:11
# Description :         création des fonctions permettant le parcours du réseau
# Data needed
# Packages needed :     
# remarques
#
#**********************************************************************

voisin_noeud=function(source,relation,sens)
{
  idnoeud=source$id
  if(sens=="amont")
    {
      slot_voisin=relation[relation$noeud_aval==idnoeud,c("noeud_amont","longueur","id")] 
#      slot_voisin=voisinnage[,c("noeud_amont","longueur","id")]
    } else
    {
      voisinnage=relation[relation$noeud_amont==idnoeud]
      slot_voisin=voisinnage[,c("noeud_amont","longueur","id")]
    }  
  return(slot_voisin)
}

#parcours amont
parcours_amont=function(noeud,niveau=1,niveau_max=1000000)
{
  if(noeud@dmer<0) err1
  if(dim(noeud@voisin_amont)[1]<1) #pas de noeud amont --> source
  {
    noeud@nature="source"
    noeuds[noeuds$Id_BDCARTHAGE==noeud@id,"situation"]<<-"source"
    # stoque a la fois dans un datat frame et dans l'object
  } else
  {
    voisin=noeud@voisin_amont
    voisin$ami=paste("noeud_",voisin$ami,sep="")  #   nom complet de l'object noeud qui correspond
    for(i in 1:dim(noeud@voisin_amont)[1])      #parcours de tous les voisins amont
    {
      if(exists(voisin[i,"ami"]))       # teste l'existence du noeud voin, peut ne pas être chargé si il est sur un aute bassin
      {
        noeud_suivant=get(voisin[i,"ami"])  #récupère l'object neoud correspondant au voisin
        dist_nouv=noeud@dmer+ voisin[i,"distance"]         #calcul de la nouvelle distance à la mer
        dist_ancien=noeud_suivant@dmer       # si il y une dist à la mer dans le noeud inferieure à la distance déjà sockée, remplacement par le nouveau 
        if((dist_nouv<dist_ancien | dist_ancien==-999) & niveau<niveau_max)
        {
          noeud_suivant@dmer=dist_nouv
          noeud_suivant@noeud_mer=noeud@noeud_mer
          noeud_suivant@noeuds_aval=c(noeud@noeuds_aval,noeud@id)   #on stocke la chaine 
          noeud_suivant@etat="fait"
          assign(voisin[i,"ami"],noeud_suivant,envir=globalenv())   #stocke dans l'environnement de base le neoud suivant
          cat(paste("N",niveau,"\t",voisin[i,"ami"],"\n",sep=""))
          noeuds[noeuds$Id_BDCARTHAGE==noeud_suivant@id,"niveau"]<<-niveau       # on stocke dans le data frame pour gagner du temps
          noeuds[noeuds$Id_BDCARTHAGE==noeud_suivant@id,"noeud_mer"]<<-noeud@noeud_mer
          noeuds[noeuds$Id_BDCARTHAGE==noeud_suivant@id,"distance_mer"]<<-noeud_suivant@dmer
          parcours_amont(noeud_suivant,niveau=niveau+1,niveau_max=niveau_max)   #parcours amont u noeud amont qu'on vient de parcourir
          # necessite de modifier les imbrications autorisées 
        } else cat("s")      # indique un parcours moins efficace
      } else
      {
        warning(paste(voisin[i,"ami"]," inexistant\n",sep=""))
      }
    }
  }
}


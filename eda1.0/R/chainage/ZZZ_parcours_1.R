# Nom fichier :        parcours_1.R
# Projet :             EDA\traitement geographique\chainage
# Version :            1.0
# Organisme :          ONEMA
# Auteur :             Laurent Beaulaton
# Contact :            laurent.beaulaton@onema.fr
# Date de creation :    20/02/2008 22:35:11
# Description :         parcours le réseau d'un troncon
# Data needed
# Packages needed :     
# remarques
#
#**********************************************************************

parcours_1=function(nouveau_troncon_a_valider,sens="amont",noeud_dist_=noeud_dist)
{
  if(sens=="amont")
  {
    noeud_integre=data.frame(Id_BDCARTHAGE_aval=nouveau_troncon_a_valider$Id_BDCARTHAGE_Noeud_Final, Id_BDCARTHAGE_amont=nouveau_troncon_a_valider$Id_BDCARTHAGE_Noeud_Initial, troncon=nouveau_troncon_a_valider$Id_BDCARTHAGE , longueur=nouveau_troncon_a_valider$longueur, fn_dist=1)
  }
  
  if(sens=="aval")
  {
    noeud_integre=data.frame(Id_BDCARTHAGE_aval=nouveau_troncon_a_valider$Id_BDCARTHAGE_Noeud_Initial, Id_BDCARTHAGE_amont=nouveau_troncon_a_valider$Id_BDCARTHAGE_Noeud_Final, troncon=nouveau_troncon_a_valider$Id_BDCARTHAGE , longueur=nouveau_troncon_a_valider$longueur, fn_dist=1)
  }
    
  noeud_integre$dmer_aval=noeud_dist_[as.character(noeud_integre$Id_BDCARTHAGE_aval),"dmer"]
  noeud_integre$dmer_amont=noeud_integre$longueur + noeud_dist_[as.character(noeud_integre$Id_BDCARTHAGE_aval),"dmer"]
  noeud_integre$Id_BDCARTHAGE_mer = noeud_dist_[as.character(noeud_integre$Id_BDCARTHAGE_aval),"Id_BDCARTHAGE_mer"]
  return(noeud_integre)
}

# Nom fichier :        equivalence_noeud_troncon.R
# Projet :             EDA\traitement geographique\chainage
# Version :            1.0
# Organisme :          ONEMA
# Auteur :             Laurent Beaulaton
# Contact :            laurent.beaulaton@onema.fr
# Date de creation :    20/02/2008 21:46:03
# Description :         extraction des troncons à partir des noeuds ou des noeuds à partir des troncons
# Data needed
# Packages needed :     
# remarques
#
#**********************************************************************

#sens : amont / aval / deux
extract_troncon_depuis_noeud=function(noeud_ori,troncon_a_extraire,sens="amont")
{
  troncon_final=troncon_a_extraire[troncon_a_extraire$Id_BDCARTHAGE_Noeud_Final %in% noeud_ori$Id_BDCARTHAGE,]
  troncon_initial=troncon_a_extraire[troncon_a_extraire$Id_BDCARTHAGE_Noeud_Initial %in% noeud_ori$Id_BDCARTHAGE,]
  if(sens=="amont")
    resultat=troncon_final
  if(sens=="aval")
    resultat=troncon_initial
  if(sens=="deux")
  {
    if(dim(troncon_initial)[1]>0)
      resultat=ajout_data(troncon_final,troncon_initial) else
      resultat=troncon_final
  }
  return(unique(resultat))
}

extract_noeud_depuis_troncon=function(troncon_ori,sens="amont")
{
  if(sens=="amont")
  {
    resultat=data.frame(Id_BDCARTHAGE=troncon_ori$Id_BDCARTHAGE_amont, dmer=troncon_ori$dmer_amont, Id_BDCARTHAGE_mer=troncon_ori$Id_BDCARTHAGE_mer)
  #  if(length(noeud_dist[noeud_dist$Id_BDCARTHAGE %in% troncon_ori$Id_BDCARTHAGE_amont,"i"])>0)
#      resultat$i=noeud_dist[noeud_dist$Id_BDCARTHAGE %in% troncon_ori$Id_BDCARTHAGE_amont,"i"] else
#      resultat$i=NA
  }
  if(sens=="aval") àdévelopper
  if(sens=="deux") àdévelopper
  
  return(resultat)
}

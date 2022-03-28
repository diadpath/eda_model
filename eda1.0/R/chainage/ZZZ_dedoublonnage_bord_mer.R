# Nom fichier :        dedoublonnage_bord_mer.R
# Projet :             EDA\traitement geographique\chainage
# Version :            1.0
# Organisme :          ONEMA
# Auteur :             Laurent Beaulaton
# Contact :            laurent.beaulaton@onema.fr
# Date de creation :    20/02/2008 19:34:48
# Description :         permet de ne conserver que les vrais bords de mer (issu du tampon laisse)
# Data needed
# Packages needed :      
# remarques
#
#**********************************************************************

dedoublonnage_bord_mer=function(bord_mer,troncon_ref=troncon_longueur)
{
  bord_mer=unique(bord_mer$Id_BDCARTHAGE)
  ##test
  #bord_mer=448000496  #bassin ers_full
  bord_mer_init=bord_mer[bord_mer %in% troncon_ref$Id_BDCARTHAGE_Noeud_Initial]
  bord_mer_fin=bord_mer[bord_mer %in% troncon_ref$Id_BDCARTHAGE_Noeud_Final]
  bord_mer_aval=data.frame(Id_BDCARTHAGE=bord_mer_fin[!(bord_mer_fin %in% bord_mer_init)],dmer=0)
  bord_mer_aval$Id_BDCARTHAGE_mer=bord_mer_aval$Id_BDCARTHAGE
  bord_mer_aval$i=0
  rownames(bord_mer_aval)=bord_mer_aval$Id_BDCARTHAGE
  return(bord_mer_aval)
}
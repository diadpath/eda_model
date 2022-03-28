# Nom fichier :        fonction_chainage.R
# Projet :             EDA
# Version :            1.0
# Organisme :          ONEMA
# Auteur :             Laurent Beaulaton
# Contact :            laurent.beaulaton@onema.fr
# Date de creation :    15/02/2008 23:50:14
# Description :         ensemble de fonction pour le chainage et le parcours aval
# Data needed
# Packages needed :     RODBC 
# remarques
#
#**********************************************************************


estchaine=function(troncon, referentiel_troncon=troncon_total, referentiel_coursdeau=cours_d_eau_chaine){ 
  return(match(referentiel_troncon[referentiel_troncon$Id_BDCARTHAGE %in% troncon$Id_BDCARTHAGE,"Code_Hydrographique_Cours_Eau"], referentiel_coursdeau$Code_Hydrographique))
}

#estchaine=function(troncon, referentiel_troncon=troncon_total, referentiel_coursdeau=cours_d_eau_chaine){ 
#  if(sum(!is.na(referentiel_troncon[referentiel_troncon$Id_BDCARTHAGE==troncon$Id_BDCARTHAGE,"Code_Hydrographique_Cours_Eau"]))>0)  #vérifier si le troncon est sur un cours d'eau
#  {
#    reponse=sum(referentiel_coursdeau$Code_Hydrographique==referentiel_troncon[referentiel_troncon$Id_BDCARTHAGE==troncon$Id_BDCARTHAGE,"Code_Hydrographique_Cours_Eau"])>0 
#    } else {
#    reponse=FALSE
#  }
#  return(reponse)
#}
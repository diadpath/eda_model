# Response curves for the delta-gamma model for Crepe river basin
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

# préparation des variables du modèle

# l'utilisation de geom_smooth fait planter le package gam et on ne peut plus faire de predict sans relancer R
# donc je ne l'utilise que ci dessous
p1<-funresponsecurve(var="annee",preprint=TRUE) # preprint to see the interim result
p2<-funresponsecurve(var="distance_source",preprint=TRUE)
p3<-funresponsecurve(var="distance_sea",preprint=TRUE)
p4<-funresponsecurve(var="cs_nbdams",preprint=TRUE)

graphics.off()


# ne lancer qu'à la fin puis relancer R.... Autrement les gam ne marchent plus

print(p1)
print(p2)
print(p3)
print(p4)

# RESTART R


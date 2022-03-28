# Response curves for the gamma model for ANGLIAN river basin
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

# préparation des variables du modèle

# l'utilisation de geom_smooth fait planter le package gam et on ne peut plus faire de predict sans relancer R
# donc je ne l'utilise que ci dessous
p1<-funresponsecurve(var="annee",preprint=TRUE) # ,preprint=TRUE preprint to see the interim result
p2<-funresponsecurve(var="month")
p3<-funresponsecurve(var="distance_sea")
p4<-funresponsecurve("elev_mean")
p5<-funresponsecurve("distance_source")
p6<-funresponsecurve("p_up_urban")
p7<-funresponsecurve(var="p_up_no_impact",preprint=TRUE)
p8<-funresponsecurve(var="rain_mean",preprint=TRUE)
graphics.off()


# ne lancer qu'à la fin puis relancer R.... Autrement les gam ne marchent plus

x11();print(p1)
x11();print(p2)
x11();print(p3)
x11();print(p4)
x11();print(p5)
x11();print(p6)
x11();print(p7)
x11();print(p8)
# RESTART R

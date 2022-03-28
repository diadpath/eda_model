# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################


#..................................................................................................
#Analyse en composante principales ACP

library(ade4)
library(MASS)


#Selection des stations (un code unique)
dim(ers)
ersd<-ers[!duplicated(ers$st_id),]
ersd<-ers[!duplicated(ers$ob_id),] #elvira
#ACP1 (select=8)
var<-ersd[,c("annee","distance_sea","cs_nbdams","nbdams","c_height","cs_height","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","p_art_11_13","p_art_14","p_arable_21",
				"p_pasture_23","p_hetagr_24","p_forest_31","p_natural_32_33","p_wetlands_4","p_inwat_51","p_up_arable_21",
				"p_up_permcrop_22","p_up_pasture_23","p_up_hetagr_24","p_up_forest_31","p_up_natural_32_33","p_up_wetlands_4","p_up_inwat_51")]

#ACP2 (select=9) #avec que pourcentage pour clc
var<-ersd[,c("annee","distance_sea","cs_nbdams","nbdams","c_height","cs_height","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","p_art_11_13","p_art_14","p_arable_21",
				"p_pasture_23","p_hetagr_24","p_forest_31","p_natural_32_33","p_wetlands_4","p_inwat_51")]

#ACP3 (select=9) #avec que p_up pour la clc
var<-ersd[,c("annee","distance_sea","cs_nbdams","nbdams","c_height","cs_height","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","p_up_arable_21",
				"p_up_permcrop_22","p_up_pasture_23","p_up_hetagr_24","p_up_forest_31","p_up_natural_32_33","p_up_wetlands_4","p_up_inwat_51")]

#ACP4 =ACP1 sans c_height, p(p_up)_wetlands_4, p(p_up)_inwat_51 (select=8)
var<-ersd[,c("annee","distance_sea","cs_nbdams","nbdams","cs_height","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","p_art_11_13","p_art_14","p_arable_21",
				"p_pasture_23","p_hetagr_24","p_forest_31","p_natural_32_33","p_up_arable_21",
				"p_up_permcrop_22","p_up_pasture_23","p_up_hetagr_24","p_up_forest_31","p_up_natural_32_33")]

#ACP5 =ACP1 sans c_height, p(p_up)_wetlands_4, p(p_up)_inwat_51,nbdams,p_art_14 (select=8)
var<-ersd[,c("annee","distance_sea","cs_nbdams","cs_height","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","p_art_11_13","p_arable_21",
				"p_pasture_23","p_hetagr_24","p_forest_31","p_natural_32_33","p_up_arable_21",
				"p_up_permcrop_22","p_up_pasture_23","p_up_hetagr_24","p_up_forest_31","p_up_natural_32_33")]


#ACP6 =ACP1 sans c_height, p(p_up)_wetlands_4, p(p_up)_inwat_51,nbdams,p_art_14, p_up_permcrop_22, distance_source (select=5)
var<-ersd[,c("annee","distance_sea","cs_nbdams","cs_height","work","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","p_art_11_13","p_arable_21",
				"p_pasture_23","p_hetagr_24","p_forest_31","p_natural_32_33","p_up_arable_21",
				"p_up_pasture_23","p_up_hetagr_24","p_up_forest_31","p_up_natural_32_33")]

#ACP7 (select=7) Corine Land Cover
var<-ersd[,c("annee","p_art_11_13","p_art_14","p_arable_21",
				"p_pasture_23","p_hetagr_24","p_forest_31","p_natural_32_33","p_wetlands_4","p_inwat_51","p_up_arable_21",
				"p_up_permcrop_22","p_up_pasture_23","p_up_hetagr_24","p_up_forest_31","p_up_natural_32_33","p_up_wetlands_4","p_up_inwat_51")]


#ACP8 (select=4) Caractéristiques des bassins versants
var<-ersd[,c("annee","distance_sea","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","up_catchment_area","up_area","catchment_area")]

#ACP9 (select=2) Barrages
var<-ersd[,c("annee","cs_nbdams","nbdams","c_height","cs_height")]

#ACP10 (select=6)
var<-ersd[,c("annee","distance_sea","cs_nbdams","nbdams","cs_height","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","p_up_pasture_23","p_up_hetagr_24","p_up_forest_31")]

#ACP11 (select=6)
var<-ersd[,c("annee","distance_sea","cs_nbdams","cs_height","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie",
				"p_up_pasture_23","p_up_hetagr_24","p_up_forest_31","p_up_art_11_13")]

#ACP12 (select=6)
var<-ers[,c("annee","distance_sea","cs_nbdams","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean",
				"p_up_pasture_23","p_up_hetagr_24","p_up_forest_31","p_up_art_11_13","up_area","up_catchment_area")]

#ACP13 new selection de variable avec les nouvelles (suite à projection des barrages, point de pêche sur les bons riversegments)
var<-ers[,c("annee","distance_sea","cs_nbdams","cs_height","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean",
				"p_up_pasture_23","p_up_hetagr_24","p_up_forest_31","up_area",
				"p_up_arable_21","p_up_natural_32_33")]
var<-ers[,c("annee","distance_sea","distance_source",
				"temp_mean","rain_mean","elev_mean",
				"up_area",
				"p_up_arable_21","p_up_natural_32_33")]



#ACP8 (select=4) Caractéristiques des bassins versants
var<-ersd[,c("annee","distance_sea","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","up_catchment_area","up_area","catchment_area")]

#ACP8 (select=4) Caractéristiques des bassins versants
var<-ersd[,c("annee","distance_sea","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","up_catchment_area","up_area")]

#ACP8 (select=4) Caractéristiques des bassins versants
var<-ersd[,c("annee","distance_sea","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","catchment_area","up_area")]

#ACP8 (select=4) Caractéristiques des bassins versants
var<-ersd[,c("annee","distance_sea","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","up_area")]
ersd$bassin<-as.numeric(as.factor(ersd$uga))
#ACP8 (select=4) Caractéristiques des bassins versants
var<-ersd[,c("annee","distance_sea","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","up_area","bassin")]

var<-ers[,c("annee","distance_sea","cs_nbdams","cs_height",
				"temp_mean","elev_mean",
				"p_up_pasture_23",
				"p_up_arable_21","p_up_natural_32_33")]

x11();par(mar=c(5.5,3,2,2));boxplot(var,las=2,scale=T)

var<-na.omit(var)
dim(var) 
vari<-var[,-1]  #Année non prise en compte dans les analyses

acpvari<-dudi.pca(vari,center=TRUE,scale=T)

#Choix du nombre d'axe à conserver : avec cumsum ou le graphique des valeurs propres
#Le vecteur eig donne les valeurs propres (eigen values) dans le plus petit des deux espaces diagonalisés
acpvari$eig
sum(acpvari$eig)
#Les valeurs propres renseignent sur la fraction de l'inertie totale prise en compte par chaque axe
acpvari$eig/sum(acpvari$eig)
#Le premier axe factoriel extrait x% de l'inertie totale
#le deuxième axe factoriel y% de l'inertie totale.
pve<-100*acpvari$eig/sum(acpvari$eig)
#Le premier plan factoriel représente donc x+y% de l'inertie initiale.
cumsum(pve)

#nf : nombre de facteurs conservés dans l'analyse
acpvari$nf
#cent : vecteur donnant les moyennes des variables analysées
acpvari$cent
colMeans(vari)
#norm : donne les écarts types (sur  sqrt(n)) des variables analysées
acpvari$norm
sd.n<-function(x) sqrt(var(x))
apply(vari,2,sd.n)

sum(acpvari$eig) # 8
sum(acpvari$sdev^2) # 0 

#Rank: entier donnant le rang de la matrice diagonalisée, dans notre cas le nombre de variables indépendantes
acpvari$rank

round(acpvari$co,dig=2)

x11()
score(acpvari)

#scatter : permet de représenter simultanément les individus et les variables.
x11()
scatter.dudi(acpvari,clab.row=0.5,clab.col=0.5,posieig="bottomright",boxes=F) 

#scatter avec des points représentant les individus (clab.row=0)
x11()
scatter.dudi(acpvari,clab.row=0,posieig="bottomleft",cex=0.2)
#jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/ACP",ugaList,".jpeg",sep=""))
#scatter.dudi(acpvari,clab.row=0,posieig="bottomleft",cex=0.2)
#dev.off()
#Affichage du cercle des corrélations
x11()
s.corcircle(acpvari$co,clab=1)
plot(ers$p_up_forest_31,ers$elev_mean)

x11()
#Représentation sur le plan 1 et ...
x11()
s.corcircle(acpvari$co[,c(1,2)])
#jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/ACP_circle",ugaList,".jpeg",sep=""))
#s.corcircle(acpvari$co[,c(1,2)])
#dev.off()

acpvari$eig
inertia.dudi(acpvari,row=T,col=T)
x11()
score(acpvari)
#jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/score",ugaList,".jpeg",sep=""))
#x11()
#score(acpvari)
#dev.off()

x11()
par(mfrow=c(2,2))
s.class(acpvari$li,as.factor(ers$annee[as.numeric(row.names(acpvari$li))]))
s.class(acpvari$li,as.factor(ers$month[as.numeric(row.names(acpvari$li))]))
s.class(acpvari$li,as.factor(ers$strahler[as.numeric(row.names(acpvari$li))]))
#s.class(acpvari$li,as.factor(ers$op_cd_objectifpeche[as.numeric(row.names(acpvari$li))]))
s.class(acpvari$li,as.factor(ers$uga[as.numeric(row.names(acpvari$li))]))
x11()
s.class(acpvari$li,as.factor(ers$shree[as.numeric(row.names(acpvari$li))]))

x11()
s.class(acpvari$li,as.factor(ers$uga[as.numeric(row.names(acpvari$li))]),cstar=0,cpoint=0,clabel=0.5)




x11()
#s.class(acpvari$li,as.factor(ers$op_cd_typezone[as.numeric(row.names(acpvari$li))]))   #1087 se distingue des autres
s.class(acpvari$li,as.factor(ers$strahler[as.numeric(row.names(acpvari$li))]))
s.class(acpvari$li,as.factor(ers$shree[as.numeric(row.names(acpvari$li))]))
s.arrow(8*acpvari$c1,add.plot=T,clab=0.5)

#Projection des observations dans le plan factoriel
s.label(acpvari$li,boxes=F)
s.arrow(acpvari$co)
#affiche les observations
s.label(acpvari$li,box=F)
#supperpose les variables
s.arrow(acpvari$co,add.p=TRUE,clab=0.5)
#projeter les observations regroupées par classe d'une variable catégorique
#s.class(acpvari$l1,var_categ)
#s.value(acpvari$l1,var_continue)


#s.label : permet de reeprésenter les individus sur les différents plans factoriel s.label(acpvari$li,xax=1,yax=2)
#s.class : permet de porter en information supplémentaire une variable qualitative définissant des groupes d'individus
#s.corcircle : représente les variables initiales dans le nouvel espace (cercle des corrélations) s.corcircle(acpvari$co,xax=1,yax=3)
x11()
par(mfrow=c(2,2))
s.label(acpvari$li,boxes=F)
s.class(acpvari$li,as.factor(ers$month[as.numeric(row.names(acpvari$li))]),col=c("red","black","green","orange","brown","blue","purple","violet"))
s.arrow(6*acpvari$c1,add.plot=T)
s.traject(acpvari$li,as.factor(ers$month[as.numeric(row.names(acpvari$li))]))
s.corcircle(acpvari$co)

x11()
s.kde2d(acpvari$li,1,2)

s.chull(acpvari$li,as.factor(ers$month[as.numeric(row.names(acpvari$li))]),optchull=1,cpoint=1) 

#ACP inter-classes
#Par années 
bet1<-bca(acpvari,as.factor(ers$strahler[as.numeric(row.names(acpvari$li))]),scannf=F)
#w<-randtest(bet1,nrepet=9999)
plot(bet1)


#AFC suivant les différents classes

var<-ers[,c("150","150_300","300_450","450_600","600_900",
				"annee","distance_sea","cs_nbdams","nbdams","cs_height",
				"temp_mean","elev_mean","rain_mean","slope_mean","art_11_13","art_14",
				"arable_21","permcrop_22","pasture_23","hetagr_24","forest_31","natural_32_33",
				"wetlands_4","inwat_51","totalnumber")]

var<-na.omit(var)
#AFC
vari<-var[,1:5]  #autres variables non prises en compte dans l'AFC (variables supplémentaires)
afcvari<-dudi.coa(vari)
2
scatter(afcvari)

#ACP
vari<-var[,-c(1:6)]
acpvari<-dudi.pca(vari)
4
scatter(acpvari)
as.factor(ers$month[as.numeric(row.names(acpvari$li))]
biplot(afcvari$l1[,1:2], row.names(afcvari$l1),var.axes=0)
biplot(afcvari$l1[,1:2], acpvari$li[,1:2],var.axes=0)


biplot(afcvari$c1[,2:3], afcvari$l1[,2:3],var.axes=0,cex=0)
s.label(afcvari$co)
s.label(afcvari$li)

par(mfrow = c(1, 2))
s.class(afcvari$l1,as.factor(acpvari$co[,1:2]), xax = 2, yax = 1, ylim = c(-2, 2))
s.class(afcvari$l1, straProv, xax = 3, yax = 1, ylim = c(-2, 2))




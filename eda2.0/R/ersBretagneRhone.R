# 
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#Brittany EMU
ers<-ersBretagne
#Rhone EMU
ers<-ersRhone

#Nombre de pêche
dim(ers)
#Nombre de stations
dim(ers[!(duplicated(ers$st_codecsp)),])
ers$densite<-ers$ot_effectif/ers$op_surfaceechantillon

#Nombre de pêche par mois par année
table(ers$mois,ers$annee)
#Nombre de pêche par mois
table(ers$mois)
x11()
par(mar=c(4,3.5,1,1),mgp=c(2.6,0.6,0))
plot(table(ers$mois),xlab="month",ylab="Nb of electrofishing sample",las=1,cex.axis=0.8)

#Bretagne seulement une pêche en avril
#Rhone seulement 60 pêches en novembre

#Number of electrofishing per month
x11()
g<-ggplot(data=ers)
g+  geom_bar(aes(x=mois,fill=..count..),binwidth=1) + facet_wrap(~ annee)+opts(title="Number of electrofishing by month") 

x11()
g<-ggplot(data=ers)
g+stat_binhex(aes(annee,semaine),low="green", high="red")
x11()
g<-ggplot(data=ers)
g+stat_binhex(aes(annee,mois),low="green", high="red")

x11()
boxplot(ers$densite[ers$densite>0]~ers$mois[ers$densite>0],xlab="month",ylab="density non null" )
x11()
par(mar=c(4.2,4,1,1))
boxplot(ers$ot_effectif[ers$ot_effectif>0]~ers$mois[ers$ot_effectif>0], goups=ers$annee[ers$ot_effectif>0],xlab="month",ylab="ot_effectif>0",las=1)

#Brittany
x11()
boxplot(ers$densite[ers$densite>0&ers$mois<=7],ers$densite[ers$densite>0&ers$mois>7],xlab="Apr-Jul & Aug-Nov",ylab="density non null")

#wilcox.test(ers$densite[ers$densite>0&ers$mois<=7],ers$densite[ers$densite>0&ers$mois>7],alternative="less")


#Comparaison Bretagne -Rhone
x11()
par(mar=c(2,2,1,1),las=1)
with(ers[ers$ot_effectif>0,],{
			boxplot(ot_effectif~annee,subset=uga=="Bretagne",col="green", ylim = c(0,700),boxwex = 0.25, at = 1:length(levels(as.factor(annee)))-0.2)
			boxplot(ot_effectif~annee,add=TRUE,subset=uga=="RhoneMediterranee",col="blue",boxwex = 0.25, at = 1:length(levels(as.factor(annee)))+0.2)
		})
legend((1),c("Bretagne","Rhone"),fill=c("green","blue"))

x11()
with(ers[ers$uga%in%c("RhoneMediterranee","Bretagne"),],{
plot(op_cs_largeurlameeau~up_catchment_area,subset=uga=="RhoneMediterranee",col="green",xlim=c(0,max(ers[ers$uga%in%c("RhoneMediterranee","Bretagne"),"up_catchment_area"])))
points(op_cs_largeurlameeau~up_catchment_area,subset=uga=="Bretagne",col="blue")
})

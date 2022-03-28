# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

library(rpart)

#Présence-absence YE
ers$pa[ers$totalnumber>0]<-1
ers$pa[ers$totalnumber==0]<-0

#Regression tree
f1<-formula(as.factor(pa)~elev_mean+distance_sea+distance_source+cs_nbdams)
pa_tree<-rpart(f1,data=ers,method="class",minsplit=8,cp=0.002)

par(xpd = NA, mar = c(1.5, 1.5, 1.5, 1.5))
plot(pa_tree,uniform=TRUE, margin=0.1)
text(pa_tree, use.n = T, cex = 0.5)
par(xpd = F, mar = c(4.5, 4.5, 0.5, 0.5))

# Cross-validation
par(mar = c(4.5, 4.5, 4.5, 0.5))
plotcp(pa_tree)
par(mar = c(4.5, 4.5, 0.5, 0.5))





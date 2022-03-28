# Spatial correlation
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#sum(acf(resid(model),type="p")$acf)
#http://www.stat.pitt.edu/stoffer/tsa2/R_time_series_quick_fix.htm

md210<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
model<-md210
sum(acf(resid(model),type="p")$acf)

x11();plot(acf(resid(model),type="p"))
x11();plot(acf(resid(model)))

lag.plot(resid(model),9,do.lines=FALSE)

library(mgcv)
md2<-gam(d~s(month,annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

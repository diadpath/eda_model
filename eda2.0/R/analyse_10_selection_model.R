# 
# Modèle densité S=3 (lignes 24-293), S=2 (301-569), S (577-846), Modèle présence/absence (
# Modèle densité avec UGA S=3 (
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

ersini<-ers
ers<-ersini
ers<-split(ers,ers$uga)
ers<-ers[[8]]
md186<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log));par(mfrow=c(2,3));plot(md186,se=T)

#Modèle nulle
md0<-gam(d~1,data=ers[ers$totalnumber>0,],family=Gamma(link=log))  #or mdu0
mpa0<-gam(totalnumber!=0~1,data=ers,family=binomial()) #or mdu0

AIC(md0,mpa0)

#Nouvelles variables
ers$p_unimpact<-ers$p_no_impact+ers$p_wet

#..........................................................................................
#MODELE DE DENSITE avec S=3#
#..........................................................................................
load(file=paste(datawd,"/dataEDAccm/result11022011.RData",sep=""))
print.aic.glm(resultat=result,nb_model=15,delta.aic=2000,kappa=FALSE,nb_digit_aic=1)
#Modèles avec p de la CLC
md1<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md2<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md3<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md4<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md5<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md6<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md7<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md8<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md9<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md10<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md11<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md12<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Changement avec les p_up pour la CLC
md13<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md14<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md15<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md16<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md17<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md18<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md19<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md20<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md21<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md22<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md23<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md24<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))


#Mixte p_up et p pour la CLC - p_up_agricultural
md25<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md26<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md27<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md28<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md29<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md30<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md31<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md32<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md33<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md34<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md35<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md36<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Mixte p_up et p pour la CLC - p_up_no_impact
md37<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md38<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md39<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md40<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md41<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md42<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md43<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md44<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md45<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md46<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md47<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md48<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Mixte p_up et p pour la CLC - p_up_urban
md49<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md50<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md51<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md52<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md53<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md54<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md55<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md56<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md57<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md58<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md59<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md60<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_urban
md61<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md62<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md63<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md64<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md65<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md66<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md67<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md68<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md69<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md70<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md71<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md72<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_no_impact
md73<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md74<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md75<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md76<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md77<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md78<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md79<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md80<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md81<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md82<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md83<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md84<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))


#Nouvelles variables
ers$p_unimpact<-ers$p_no_impact+ers$p_wet

#Modèles avec p de la CLC
md85<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md86<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md87<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md88<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md89<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md90<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md91<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md92<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md93<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md94<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md95<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md96<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md97<-gam(d~s(annee,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md98<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md99<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md100<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md101<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md102<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md103<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md104<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md105<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md106<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md107<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md108<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md109<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md110<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md111<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md112<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md113<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md114<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md115<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md116<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md117<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md118<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md119<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md120<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md121<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md122<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md123<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md124<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md125<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md126<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md127<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md128<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md129<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md130<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md131<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md132<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md133<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md134<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md135<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md136<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md137<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md138<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md139<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md140<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md141<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md142<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md143<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md144<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md145<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Avec 3 classes CLC (urban, agricultural, unimpact) mais que deux variables sélectionnées
md146<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md147<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md148<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md149<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md150<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md151<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md152<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md153<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md154<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md155<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md156<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md157<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md158<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md159<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md160<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md161<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md162<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md163<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md164<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md165<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md166<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md167<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md168<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md169<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md170<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md171<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md172<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md173<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md174<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md175<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md176<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md177<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md178<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md179<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md180<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md181<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md182<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md183<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md184<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md185<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md186<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md187<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md188<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md189<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md190<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md191<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md192<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md193<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md194<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md195<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md196<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md197<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md198<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md199<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md200<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md201<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md202<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md203<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md204<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md205<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md206<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md207<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md208<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md209<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md210<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md211<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md212<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md213<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md214<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md215<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md216<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md217<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Avec distance_sea+distance_source
md218<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md219<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md220<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md221<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md222<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md223<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md224<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md225<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md226<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md227<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_unimpact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md228<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md229<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md230<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#..........................................................................................
#MODELE DE DENSITE #  #S=2
#..........................................................................................
load(file=paste(datawd,"/dataEDAccm/result11022011.RData",sep=""))
print.aic.glm(resultat=result,nb_model=15,delta.aic=2000,kappa=FALSE,nb_digit_aic=1)
#Modèles avec p de la CLC
md1<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md2<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md3<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md4<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md5<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md6<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md7<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md8<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md9<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md10<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md11<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md12<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Changement avec les p_up pour la CLC
md13<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md14<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md15<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md16<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md17<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md18<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md19<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md20<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md21<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md22<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md23<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md24<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))


#Mixte p_up et p pour la CLC - p_up_agricultural
md25<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md26<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md27<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md28<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md29<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md30<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md31<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md32<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md33<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md34<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md35<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md36<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Mixte p_up et p pour la CLC - p_up_no_impact
md37<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md38<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md39<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md40<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md41<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md42<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md43<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md44<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md45<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md46<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md47<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md48<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Mixte p_up et p pour la CLC - p_up_urban
md49<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md50<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md51<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md52<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md53<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md54<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md55<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md56<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md57<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md58<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md59<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md60<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_urban
md61<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md62<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md63<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md64<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md65<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md66<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md67<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md68<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md69<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md70<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md71<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md72<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_no_impact
md73<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md74<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md75<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md76<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md77<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md78<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md79<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md80<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md81<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md82<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md83<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md84<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))


#Nouvelles variables
ers$p_unimpact<-ers$p_no_impact+ers$p_wet

#Modèles avec p de la CLC
md85<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md86<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md87<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md88<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md89<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md90<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md91<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md92<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md93<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md94<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md95<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md96<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md97<-gam(d~s(annee,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md98<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md99<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md100<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md101<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md102<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md103<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md104<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md105<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md106<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md107<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md108<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md109<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md110<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md111<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md112<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md113<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md114<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md115<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md116<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md117<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md118<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md119<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md120<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md121<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md122<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md123<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md124<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md125<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md126<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md127<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md128<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md129<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md130<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md131<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md132<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md133<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md134<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md135<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md136<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md137<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md138<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md139<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md140<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md141<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md142<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md143<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md144<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md145<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Avec 3 classes CLC (urban, agricultural, unimpact) mais que deux variables sélectionnées
md146<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md147<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md148<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md149<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md150<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md151<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md152<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md153<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md154<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md155<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md156<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md157<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md158<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md159<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md160<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md161<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md162<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md163<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md164<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md165<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md166<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md167<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md168<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md169<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md170<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md171<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md172<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md173<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md174<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md175<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md176<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md177<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md178<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md179<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md180<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md181<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md182<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md183<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md184<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md185<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md186<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md187<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md188<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md189<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md190<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md191<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md192<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md193<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md194<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md195<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md196<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md197<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md198<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md199<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md200<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md201<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md202<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md203<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md204<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md205<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md206<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md207<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md208<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md209<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md210<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md211<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md212<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md213<-gam(d~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md214<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md215<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md216<-gam(d~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md217<-gam(d~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Avec distance_sea+distance_source
md218<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md219<-gam(d~s(annee,2)+
				s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md220<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md221<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md222<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md223<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md224<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md225<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md226<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md227<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_unimpact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md228<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md229<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md230<-gam(d~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#..........................................................................................
#MODELE DE DENSITE #  #S par défaut
#..........................................................................................
load(file=paste(datawd,"/dataEDAccm/result11022011.RData",sep=""))
print.aic.glm(resultat=result,nb_model=15,delta.aic=2000,kappa=FALSE,nb_digit_aic=1)
#Modèles avec p de la CLC
md1<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md2<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md3<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md4<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md5<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md6<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md7<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md8<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md9<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md10<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md11<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md12<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Changement avec les p_up pour la CLC
md13<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md14<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md15<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md16<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md17<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md18<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md19<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md20<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md21<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md22<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md23<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md24<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))


#Mixte p_up et p pour la CLC - p_up_agricultural
md25<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md26<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md27<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md28<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md29<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md30<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md31<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md32<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md33<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md34<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md35<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md36<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Mixte p_up et p pour la CLC - p_up_no_impact
md37<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md38<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md39<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md40<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md41<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md42<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md43<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md44<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md45<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md46<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md47<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md48<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Mixte p_up et p pour la CLC - p_up_urban
md49<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md50<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md51<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md52<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md53<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md54<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md55<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md56<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md57<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md58<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md59<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md60<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_urban
md61<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md62<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md63<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md64<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md65<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md66<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md67<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md68<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md69<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md70<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md71<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md72<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_no_impact
md73<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md74<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md75<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md76<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md77<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md78<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md79<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md80<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md81<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md82<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md83<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md84<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))


#Nouvelles variables
ers$p_unimpact<-ers$p_no_impact+ers$p_wet

#Modèles avec p de la CLC
md85<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md86<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md87<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md88<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md89<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md90<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md91<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md92<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md93<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md94<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md95<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md96<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md97<-gam(d~s(annee),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md98<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md99<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md100<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md101<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md102<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md103<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md104<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md105<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md106<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md107<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md108<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md109<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md110<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md111<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md112<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md113<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md114<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md115<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md116<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md117<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md118<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md119<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md120<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md121<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md122<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md123<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md124<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md125<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md126<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md127<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md128<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md129<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md130<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md131<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md132<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md133<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md134<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md135<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md136<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md137<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md138<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md139<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md140<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md141<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md142<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md143<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md144<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md145<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Avec 3 classes CLC (urban, agricultural, unimpact) mais que deux variables sélectionnées
md146<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md147<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md148<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md149<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md150<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md151<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md152<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md153<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md154<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md155<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md156<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md157<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md158<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md159<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md160<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md161<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md162<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md163<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md164<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md165<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md166<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md167<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md168<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md169<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md170<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md171<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md172<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md173<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md174<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md175<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md176<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md177<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md178<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md179<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md180<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md181<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md182<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md183<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md184<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md185<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md186<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md187<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md188<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md189<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md190<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md191<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md192<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md193<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md194<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md195<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md196<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md197<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md198<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md199<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md200<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md201<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md202<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md203<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md204<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md205<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md206<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md207<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md208<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md209<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md210<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md211<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md212<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md213<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

md214<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md215<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md216<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md217<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))

#Avec distance_sea+distance_source
md218<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md219<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md220<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md221<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md222<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md223<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md224<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md225<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md226<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md227<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_unimpact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md228<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md229<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))
md230<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers[ers$totalnumber>0,],family=Gamma(link=log))


#........................................................................................................
#MODELE DE PRESENCE ABSENCE  #S=3
#........................................................................................................
#Modèles avec p de la CLC
mpa1<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa2<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa3<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa4<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())

mpa5<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa6<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa7<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa8<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())

mpa9<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa10<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa11<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa12<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())

#Changement avec les p_up pour la CLC
mpa13<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa14<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa15<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa16<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())

mpa17<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa18<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa19<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa20<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())

mpa21<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa22<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa23<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa24<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())


#Mixte p_up et p pour la CLC - p_up_agricultural
mpa25<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa26<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa27<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa28<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())

mpa29<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa30<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa31<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa32<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())

mpa33<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa34<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa35<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa36<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet,3),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_no_impact
mpa37<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa38<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa39<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa40<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())

mpa41<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa42<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa43<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa44<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())

mpa45<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa46<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa47<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa48<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_urban
mpa49<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa50<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa51<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa52<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())

mpa53<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa54<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa55<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa56<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet),data=ers,family=binomial())

mpa57<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa58<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa59<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa60<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())


#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_urban
mpa61<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa62<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa63<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa64<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())

mpa65<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa66<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa67<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa68<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())

mpa69<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa70<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa71<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())
mpa72<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet,3),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_no_impact
mpa73<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa74<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa75<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa76<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())

mpa77<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa78<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa79<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa80<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())

mpa81<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa82<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa83<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa84<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban,3),data=ers,family=binomial())

#Nouvelles variables
ers$p_unimpact<-ers$p_no_impact+ers$p_wet

#Modèles avec p de la CLC
mpa85<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa86<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa87<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa88<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())

mpa89<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa90<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa91<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa92<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())

mpa93<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa94<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa95<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa96<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())

mpa97<-gam(totalnumber!=0~s(annee,3),data=ers,family=binomial())


mpa98<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa99<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa100<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa101<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())

mpa102<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa103<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa104<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa105<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())

mpa106<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa107<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa108<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa109<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())

mpa110<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial())
mpa111<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial())
mpa112<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial())
mpa113<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial())

mpa114<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial())
mpa115<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial())
mpa116<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial())
mpa117<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial())

mpa118<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial())
mpa119<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial())
mpa120<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial())
mpa121<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_wet,3),data=ers,family=binomial())

mpa122<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa123<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa124<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa125<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())

mpa126<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa127<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa128<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa129<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())

mpa130<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa131<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa132<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())
mpa133<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_no_impact,3)+s(p_urban,3),data=ers,family=binomial())

mpa134<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa135<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa136<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa137<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())

mpa138<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa139<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa140<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa141<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())

mpa142<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa143<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa144<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa145<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_wet,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())

#Avec 3 classes CLC (urban, agricultural, unimpact) mais que deux variables sélectionnées
mpa146<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())
mpa147<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())
mpa148<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())
mpa149<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())

mpa150<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())
mpa151<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())
mpa152<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())
mpa153<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())

mpa154<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())
mpa155<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())
mpa156<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())
mpa157<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())

mpa158<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa159<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa160<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa161<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())

mpa162<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa163<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa164<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa165<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())

mpa166<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa167<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa168<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa169<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())

mpa170<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa171<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa172<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa173<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())

mpa174<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa175<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa176<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa177<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())

mpa178<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa179<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa180<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa181<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())

mpa182<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())
mpa183<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())
mpa184<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())
mpa185<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())

mpa186<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())
mpa187<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())
mpa188<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())
mpa189<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())

mpa190<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())
mpa191<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())
mpa192<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())
mpa193<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())

mpa194<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa195<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa196<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa197<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())

mpa198<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa199<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa200<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa201<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())

mpa202<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa203<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa204<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa205<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())

mpa206<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa207<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa208<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa209<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())

mpa210<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa211<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa212<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa213<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())

mpa214<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa215<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa216<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa217<-gam(totalnumber!=0~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())

#Avec distance_sea+distance_source
mpa218<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa219<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa220<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa221<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa222<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_unimpact,3)+s(p_urban,3),data=ers,family=binomial())
mpa223<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_urban,3),data=ers,family=binomial())
mpa224<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_urban,3),data=ers,family=binomial())
mpa225<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3),data=ers,family=binomial())
mpa226<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_urban,3),data=ers,family=binomial())
mpa227<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_unimpact,3),data=ers,family=binomial())
mpa228<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3),data=ers,family=binomial())
mpa229<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_urban,3),data=ers,family=binomial())
mpa230<-gam(totalnumber!=0~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_no_impact,3)+s(p_up_urban,3),data=ers,family=binomial())

#........................................................................................................
#MODELE DE PRESENCE ABSENCE  #S=2
#........................................................................................................
#Modèles avec p de la CLC
mpa1<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa2<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa3<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa4<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())

mpa5<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa6<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa7<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa8<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())

mpa9<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa10<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa11<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa12<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())

#Changement avec les p_up pour la CLC
mpa13<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa14<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa15<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa16<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())

mpa17<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa18<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa19<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa20<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())

mpa21<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa22<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa23<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa24<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())


#Mixte p_up et p pour la CLC - p_up_agricultural
mpa25<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa26<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa27<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa28<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())

mpa29<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa30<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa31<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa32<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())

mpa33<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa34<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa35<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa36<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_urban,2)+s(p_wet,2),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_no_impact
mpa37<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa38<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa39<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa40<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())

mpa41<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa42<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa43<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa44<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())

mpa45<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa46<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa47<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa48<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_urban
mpa49<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa50<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa51<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa52<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())

mpa53<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa54<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa55<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa56<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())

mpa57<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa58<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa59<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa60<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())


#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_urban
mpa61<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa62<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa63<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa64<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())

mpa65<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa66<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa67<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa68<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())

mpa69<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa70<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa71<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())
mpa72<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_no_impact,2)+s(p_up_urban,2)+s(p_wet,2),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_no_impact
mpa73<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa74<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa75<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa76<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())

mpa77<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa78<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa79<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa80<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())

mpa81<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa82<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa83<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa84<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2)+s(p_urban,2),data=ers,family=binomial())

#Nouvelles variables
ers$p_unimpact<-ers$p_no_impact+ers$p_wet

#Modèles avec p de la CLC
mpa85<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa86<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa87<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa88<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())

mpa89<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa90<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa91<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa92<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())

mpa93<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa94<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa95<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa96<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())

mpa97<-gam(totalnumber!=0~s(annee,2),data=ers,family=binomial())

mpa98<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa99<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa100<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa101<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())

mpa102<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa103<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa104<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa105<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())

mpa106<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa107<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa108<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa109<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())

mpa110<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers,family=binomial())
mpa111<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers,family=binomial())
mpa112<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers,family=binomial())
mpa113<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers,family=binomial())

mpa114<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers,family=binomial())
mpa115<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers,family=binomial())
mpa116<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers,family=binomial())
mpa117<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers,family=binomial())

mpa118<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers,family=binomial())
mpa119<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers,family=binomial())
mpa120<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers,family=binomial())
mpa121<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_no_impact,2)+s(p_wet,2),data=ers,family=binomial())

mpa122<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa123<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa124<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa125<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())

mpa126<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa127<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa128<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa129<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())

mpa130<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa131<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa132<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())
mpa133<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_wet,2)+s(p_no_impact,2)+s(p_urban,2),data=ers,family=binomial())

mpa134<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa135<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa136<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa137<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())

mpa138<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa139<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa140<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa141<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())

mpa142<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa143<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa144<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa145<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_wet,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())

#Avec 3 classes CLC (urban, agricultural, unimpact) mais que deux variables sélectionnées
mpa146<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())
mpa147<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())
mpa148<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())
mpa149<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())

mpa150<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())
mpa151<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())
mpa152<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())
mpa153<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())

mpa154<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())
mpa155<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())
mpa156<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())
mpa157<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())

mpa158<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa159<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa160<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa161<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())

mpa162<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa163<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa164<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa165<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())

mpa166<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa167<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa168<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa169<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())

mpa170<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa171<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa172<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa173<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())

mpa174<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa175<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa176<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa177<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())

mpa178<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa179<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa180<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa181<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())

mpa182<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())
mpa183<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())
mpa184<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())
mpa185<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())

mpa186<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())
mpa187<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())
mpa188<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())
mpa189<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())

mpa190<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())
mpa191<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())
mpa192<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())
mpa193<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())

mpa194<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa195<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa196<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa197<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())

mpa198<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa199<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa200<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa201<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())

mpa202<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa203<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa204<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa205<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())

mpa206<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa207<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa208<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa209<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())

mpa210<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa211<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa212<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa213<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(distance_sea,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())

mpa214<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa215<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa216<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa217<-gam(totalnumber!=0~s(annee,2)+s(temp_mean,2)+s(relative_distance,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())

#Avec distance_sea+distance_source
mpa218<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa219<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa220<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa221<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa222<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_unimpact,2)+s(p_urban,2),data=ers,family=binomial())
mpa223<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_urban,2),data=ers,family=binomial())
mpa224<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_urban,2),data=ers,family=binomial())
mpa225<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_agricultural,2)+s(p_unimpact,2),data=ers,family=binomial())
mpa226<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(cs_nbdams,2)+s(p_urban,2),data=ers,family=binomial())
mpa227<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_unimpact,2),data=ers,family=binomial())
mpa228<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(cs_nbdams,2)+s(p_up_agricultural,2)+s(p_up_no_impact,2),data=ers,family=binomial())
mpa229<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_agricultural,2)+s(p_up_urban,2),data=ers,family=binomial())
mpa230<-gam(totalnumber!=0~s(annee,2)+s(elev_mean,2)+s(distance_sea,2)+s(distance_source,2)+s(nbdams,2)+s(p_up_no_impact,2)+s(p_up_urban,2),data=ers,family=binomial())

#........................................................................................................
#MODELE DE PRESENCE ABSENCE  #S par défaut
#........................................................................................................
#Modèles avec p de la CLC
mpa1<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa2<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa3<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa4<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mpa5<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa6<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa7<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa8<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mpa9<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa10<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa11<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa12<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

#Changement avec les p_up pour la CLC
mpa13<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa14<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa15<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa16<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())

mpa17<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa18<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa19<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa20<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())

mpa21<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa22<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa23<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa24<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())


#Mixte p_up et p pour la CLC - p_up_agricultural
mpa25<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa26<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa27<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa28<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mpa29<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa30<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa31<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa32<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mpa33<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa34<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa35<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpa36<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_no_impact
mpa37<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa38<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa39<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa40<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

mpa41<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa42<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa43<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa44<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

mpa45<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa46<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa47<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa48<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_urban
mpa49<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa50<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa51<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa52<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

mpa53<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa54<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa55<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa56<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

mpa57<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa58<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa59<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa60<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())


#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_urban
mpa61<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa62<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa63<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa64<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

mpa65<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa66<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa67<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa68<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

mpa69<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa70<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa71<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpa72<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_no_impact
mpa73<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa74<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa75<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa76<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

mpa77<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa78<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa79<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa80<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

mpa81<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa82<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa83<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpa84<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

#Nouvelles variables
ers$p_unimpact<-ers$p_no_impact+ers$p_wet

#Modèles avec p de la CLC
mpa85<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa86<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa87<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa88<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())

mpa89<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa90<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa91<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa92<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())

mpa93<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa94<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa95<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa96<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())

mpa97<-gam(totalnumber!=0~s(annee),data=ers,family=binomial())

mpa98<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa99<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa100<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa101<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())

mpa102<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa103<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa104<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa105<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())

mpa106<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa107<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa108<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa109<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())

mpa110<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers,family=binomial())
mpa111<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers,family=binomial())
mpa112<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers,family=binomial())
mpa113<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers,family=binomial())

mpa114<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers,family=binomial())
mpa115<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers,family=binomial())
mpa116<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers,family=binomial())
mpa117<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers,family=binomial())

mpa118<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers,family=binomial())
mpa119<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers,family=binomial())
mpa120<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers,family=binomial())
mpa121<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_wet),data=ers,family=binomial())

mpa122<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa123<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa124<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa125<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())

mpa126<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa127<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa128<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa129<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())

mpa130<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa131<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa132<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())
mpa133<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_wet)+s(p_no_impact)+s(p_urban),data=ers,family=binomial())

mpa134<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa135<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa136<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa137<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())

mpa138<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa139<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa140<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa141<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())

mpa142<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa143<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa144<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa145<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_wet)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())

#Avec 3 classes CLC (urban, agricultural, unimpact) mais que deux variables sélectionnées
mpa146<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())
mpa147<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())
mpa148<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())
mpa149<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())

mpa150<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())
mpa151<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())
mpa152<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())
mpa153<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())

mpa154<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())
mpa155<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())
mpa156<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())
mpa157<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())

mpa158<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa159<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa160<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa161<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())

mpa162<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa163<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa164<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa165<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())

mpa166<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa167<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa168<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa169<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())

mpa170<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa171<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa172<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa173<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())

mpa174<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa175<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa176<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa177<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())

mpa178<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa179<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa180<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa181<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())

mpa182<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())
mpa183<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())
mpa184<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())
mpa185<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())

mpa186<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())
mpa187<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())
mpa188<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())
mpa189<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())

mpa190<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())
mpa191<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())
mpa192<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())
mpa193<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())

mpa194<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())
mpa195<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())
mpa196<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())
mpa197<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())

mpa198<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())
mpa199<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())
mpa200<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())
mpa201<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())

mpa202<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())
mpa203<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())
mpa204<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())
mpa205<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())

mpa206<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa207<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa208<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa209<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())

mpa210<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa211<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa212<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa213<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())

mpa214<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa215<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa216<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa217<-gam(totalnumber!=0~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())

#Avec distance_sea+distance_source
mpa218<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpa219<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())
mpa220<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_urban),data=ers,family=binomial())
mpa221<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_up_urban),data=ers,family=binomial())
mpa222<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpa223<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_urban),data=ers,family=binomial())
mpa224<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_urban),data=ers,family=binomial())
mpa225<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact),data=ers,family=binomial())
mpa226<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_urban),data=ers,family=binomial())
mpa227<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_unimpact),data=ers,family=binomial())
mpa228<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact),data=ers,family=binomial())
mpa229<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban),data=ers,family=binomial())
mpa230<-gam(totalnumber!=0~s(annee)+s(elev_mean)+s(distance_sea)+s(distance_source)+s(nbdams)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())

##########################################################################################
#MODELE PAR UGA mdu et mpau
#..........................................................................................
#..........................................................................................
#MODELE DE DENSITE #
#..........................................................................................
#Modèles avec p de la CLC
mdu1<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu2<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu3<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu4<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mdu5<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu6<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu7<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu8<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mdu9<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu10<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu11<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu12<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

#Changement avec les p_up pour la CLC
mdu13<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mdu14<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mdu15<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mdu16<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())

mdu17<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mdu18<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mdu19<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mdu20<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())

mdu21<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mdu22<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mdu23<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mdu24<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())


#Mixte p_up et p pour la CLC - p_up_agricultural
mdu25<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu26<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu27<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu28<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mdu29<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu30<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu31<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu32<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mdu33<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu34<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu35<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mdu36<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_no_impact
mdu37<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu38<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu39<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu40<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

mdu41<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu42<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu43<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu44<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

mdu45<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu46<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu47<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu48<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_urban
mdu49<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu50<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu51<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu52<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

mdu53<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu54<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu55<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu56<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

mdu57<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu58<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu59<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu60<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_urban
mdu61<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu62<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu63<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu64<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

mdu65<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu66<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu67<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu68<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

mdu69<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu70<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu71<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mdu72<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_no_impact
mdu73<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu74<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu75<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu76<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

mdu77<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu78<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu79<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu80<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

mdu81<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu82<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu83<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mdu84<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())


#Nouvelles variables
ers$p_unimpact<-ers$p_no_impact+ers$p_wet

#Modèles avec p de la CLC
mdu85<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mdu86<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mdu87<-gam(d~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mdu88<-gam(d~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())

mdu89<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mdu90<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mdu91<-gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mdu92<-gam(d~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())

mdu93<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mdu94<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mdu95<-gam(d~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mdu96<-gam(d~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())

mdu97<-gam(d~annee:uga,data=ers,family=binomial())


#........................................................................................................
#MODELE DE PRESENCE ABSENCE
#........................................................................................................
#Modèles avec p de la CLC
mpau1<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau2<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau3<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau4<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mpau5<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau6<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau7<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau8<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mpau9<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau10<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau11<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau12<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

#Changement avec les p_up pour la CLC
mpau13<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpau14<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpau15<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpau16<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())

mpau17<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpau18<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpau19<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpau20<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())

mpau21<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpau22<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpau23<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())
mpau24<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban),data=ers,family=binomial())


#Mixte p_up et p pour la CLC - p_up_agricultural
mpau25<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau26<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau27<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau28<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mpau29<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau30<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau31<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau32<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

mpau33<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau34<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau35<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())
mpau36<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_no_impact
mpau37<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau38<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau39<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau40<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

mpau41<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau42<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau43<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau44<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

mpau45<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau46<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau47<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau48<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_urban
mpau49<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau50<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau51<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau52<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

mpau53<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau54<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau55<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau56<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

mpau57<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau58<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau59<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau60<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())


#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_urban
mpau61<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau62<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau63<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau64<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

mpau65<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau66<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau67<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau68<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

mpau69<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau70<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau71<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
mpau72<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_no_impact
mpau73<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau74<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau75<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau76<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

mpau77<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau78<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau79<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau80<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

mpau81<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau82<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau83<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())
mpau84<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban),data=ers,family=binomial())

#Nouvelles variables
ers$p_unimpact<-ers$p_no_impact+ers$p_wet

#Modèles avec p de la CLC
mpau85<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpau86<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpau87<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpau88<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())

mpau89<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpau90<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpau91<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpau92<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())

mpau93<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpau94<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpau95<-gam(totalnumber!=0~annee:uga+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())
mpau96<-gam(totalnumber!=0~annee:uga+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban),data=ers,family=binomial())

mpau97<-gam(totalnumber!=0~annee:uga,data=ers,family=binomial())


#..........................................................................................
#MODELE DE DENSITE avec S=3 # + as.factor(uga)
#..........................................................................................
load(file=paste(datawd,"/dataEDAccm/result11022011.RData",sep=""))
print.aic.glm(resultat=result,nb_model=15,delta.aic=2000,kappa=FALSE,nb_digit_aic=1)
#Modèles avec p de la CLC
md1<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md2<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md3<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md4<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md5<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md6<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md7<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md8<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md9<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md10<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md11<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md12<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

#Changement avec les p_up pour la CLC
md13<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md14<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md15<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md16<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())

md17<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md18<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md19<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md20<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())

md21<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md22<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md23<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md24<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())


#Mixte p_up et p pour la CLC - p_up_agricultural
md25<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md26<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md27<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md28<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md29<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md30<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md31<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md32<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md33<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md34<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md35<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md36<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_no_impact
md37<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md38<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md39<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md40<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md41<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md42<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md43<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md44<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md45<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md46<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md47<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md48<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_urban
md49<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md50<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md51<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md52<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md53<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md54<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md55<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md56<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md57<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md58<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md59<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md60<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_urban
md61<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md62<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md63<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md64<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md65<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md66<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md67<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md68<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md69<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md70<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md71<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md72<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_no_impact
md73<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md74<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md75<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md76<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md77<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md78<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md79<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md80<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md81<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md82<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md83<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md84<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_up_agricultural,3)+s(p_up_no_impact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())


#Nouvelles variables
ers$p_unimpact<-ers$p_no_impact+ers$p_wet

#Modèles avec p de la CLC
md85<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md86<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md87<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md88<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_source,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md89<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md90<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md91<-gam(d~s(annee,3)+s(elev_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md92<-gam(d~s(annee,3)+s(temp_mean,3)+s(distance_sea,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md93<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md94<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md95<-gam(d~s(annee,3)+s(elev_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md96<-gam(d~s(annee,3)+s(temp_mean,3)+s(relative_distance,3)+s(nbdams,3)+s(p_agricultural,3)+s(p_unimpact,3)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md97<-gam(d~s(annee,3)+as.factor(uga),data=ers,family=binomial())


#..........................................................................................
#MODELE DE DENSITE avec S=2 # +as.factor(uga)
#..........................................................................................
load(file=paste(datawd,"/dataEDAccm/result11022011.RData",sep=""))
print.aic.glm(resultat=result,nb_model=15,delta.aic=2000,kappa=FALSE,nb_digit_aic=1)
#Modèles avec p de la CLC
md1<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md2<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md3<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md4<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md5<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md6<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md7<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md8<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md9<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md10<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md11<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md12<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

#Changement avec les p_up pour la CLC
md13<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md14<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md15<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md16<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())

md17<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md18<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md19<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md20<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())

md21<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md22<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md23<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())
md24<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_up_urban)+as.factor(uga),data=ers,family=binomial())


#Mixte p_up et p pour la CLC - p_up_agricultural
md25<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md26<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md27<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md28<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md29<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md30<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md31<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md32<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md33<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md34<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md35<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md36<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_no_impact
md37<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md38<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md39<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md40<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md41<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md42<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md43<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md44<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md45<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md46<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md47<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md48<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_urban
md49<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md50<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md51<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md52<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md53<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md54<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md55<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md56<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md57<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md58<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md59<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md60<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_urban
md61<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md62<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md63<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md64<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md65<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md66<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md67<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md68<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

md69<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md70<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md71<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())
md72<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet)+as.factor(uga),data=ers,family=binomial())

#Mixte p_up et p pour la CLC - p_up_agricultural et p_up_no_impact
md73<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md74<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md75<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md76<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md77<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md78<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md79<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md80<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md81<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md82<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md83<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md84<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_up_agricultural)+s(p_up_no_impact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())


#Nouvelles variables
ers$p_unimpact<-ers$p_no_impact+ers$p_wet

#Modèles avec p de la CLC
md85<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md86<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md87<-gam(d~s(annee)+s(elev_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md88<-gam(d~s(annee)+s(temp_mean)+s(distance_source)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md89<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md90<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md91<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md92<-gam(d~s(annee)+s(temp_mean)+s(distance_sea)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md93<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md94<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(cs_nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md95<-gam(d~s(annee)+s(elev_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())
md96<-gam(d~s(annee)+s(temp_mean)+s(relative_distance)+s(nbdams)+s(p_agricultural)+s(p_unimpact)+s(p_urban)+as.factor(uga),data=ers,family=binomial())

md97<-gam(d~s(annee)+as.factor(uga),data=ers,family=binomial())

#...........................................................................................................................................................
#SELECTION DU MODELE (AIC...) 
#paste("md",1:112,[,],sep="")
paste(",md",98:205,sep="")

#AIC Modèle densité
min(AIC(md1,md2,md3,md4,md5,md6,md7,md8,md9,md10,
	    md11,md12,md13,md14,md15,md16,md17,md18,md19,md20,
	    md21,md22,md23,md24,md25,md26,md27,md28,md29,md30,
	    md31,md32)$AIC)
min(AIC(md33,md34,md35,md36,md37,md38,md39,md40,
		md41,md42,md43,md44,md45,md46,md47,md48,md49,md50,
	    md51,md52,md53,md54,md55,md56,md57,md58,md59,md60,md61,md62)$AIC)
min(AIC(md63,md64,md65,md66,md67,md68,md69,md70,
		md71,md72,md73,md74,md75,md76,md77,md78,md79,md80,
		md81,md82,md83,md84,md85,md86,md87,md88,md89,md90,md91,md92,md93,md94,md95,md96)$AIC)
min(AIC(md98,md99,md100,md101,md102,md103,md104,md105,md106,
		md107,md108,md109,md110,md111,md112,md113,md114,md115,
		md116,md117,md118,md119,md120,md121,md122,md123,md124,
		md125,md126)$AIC)
min(AIC(md127,md128,md129,md130,md131,md132,md133,md134,md135,md136,
		md137,md138,md139,md140,md141,md142,md143,md144,md145,md146,
		md147,md148,md149,md150,md151,md152,md153,md154,md155,md156)$AIC)
min(AIC(md157,md158,md159,md160,md161,md162,md163,md164,md165,md166,
		md167,md168,md169)$AIC)
min(AIC(md170,md171,md172,md173,md174,md175,md176,
		md177,md178,md179,md180,md181)$AIC)
min(AIC(md182,md183,md184,md185,md186,
		md187,md188,md189,md190,md191,md192,md193)$AIC)
min(AIC(md194,md195,md196,md197,md198,md199,md200,md201,
		md202,md203,md204,md205,md206,md207,md208,md209,
		md210,md211,md212,md213,md214,md215,md216,md217)$AIC)


#AIC Modele Presence/absence
min(AIC(mpa1,mpa2,mpa3,mpa4,mpa5,mpa6,mpa7,mpa8,mpa9,mpa10,
				mpa11,mpa12,mpa13,mpa14,mpa15,mpa16,mpa17,mpa18,mpa19,mpa20,
				mpa21,mpa22,mpa23,mpa24,mpa25,mpa26,mpa27,mpa28,mpa29,mpa30,
				mpa31,mpa32)$AIC)
min(AIC(mpa33,mpa34,mpa35,mpa36,mpa37,mpa38,mpa39,mpa40,
				mpa41,mpa42,mpa43,mpa44,mpa45,mpa46,mpa47,mpa48,mpa49,mpa50,
				mpa51,mpa52,mpa53,mpa54,mpa55,mpa56,mpa57,mpa58,mpa59,mpa60,mpa61,mpa62)$AIC)
min(AIC(mpa63,mpa64,mpa65,mpa66,mpa67,mpa68,mpa69,mpa70,
				mpa71,mpa72,mpa73,mpa74,mpa75,mpa76,mpa77,mpa78,mpa79,mpa80,
				mpa81,mpa82,mpa83,mpa84,mpa85,mpa86,mpa87,mpa88,mpa89,mpa90,mpa91,mpa92,mpa93,mpa94,mpa95,mpa96)$AIC)
min(AIC(mpa98,mpa99,mpa100,mpa101,mpa102,mpa103,mpa104,mpa105,mpa106,
				mpa107,mpa108,mpa109,mpa110,mpa111,mpa112,mpa113,mpa114,mpa115,
				mpa116,mpa117,mpa118,mpa119,mpa120,mpa121,mpa122,mpa123,mpa124,
				mpa125,mpa126))
min(AIC(mpa127,mpa128,mpa129,mpa130,mpa131,mpa132,mpa133,mpa134,mpa135,mpa136,
				mpa137,mpa138,mpa139,mpa140,mpa141,mpa142,mpa143,mpa144,mpa145,mpa146,
				mpa147,mpa148,mpa149,mpa150,mpa151,mpa152,mpa153,mpa154,mpa155,mpa156))
min(AIC(mpa157,mpa158,mpa159,mpa160,mpa161,mpa162,mpa163,mpa164,mpa165,mpa166,
				mpa167,mpa168,mpa169,mpa170,mpa171,mpa172,mpa173,mpa174,mpa175,mpa176,
				mpa177,mpa178,mpa179,mpa180,mpa181,mpa182,mpa183,mpa184,mpa185,mpa186,
				mpa187,mpa188,mpa189,mpa190,mpa191,mpa192,mpa193,mpa194,mpa195,mpa196))
min(AIC(mpa197,mpa198,mpa199,mpa200,mpa201,mpa202,mpa203,mpa204,mpa205))

#AIC Modèle densité par UGA
min(AIC(mdu1,mdu2,mdu3,mdu4,mdu5,mdu6,mdu7,mdu8,mdu9,mdu10,
				mdu11,mdu12,mdu13,mdu14,mdu15,mdu16,mdu17,mdu18,mdu19,mdu20,
				mdu21,mdu22,mdu23,mdu24,mdu25,mdu26,mdu27,mdu28,mdu29,mdu30,
				mdu31,mdu32)$AIC)
min(AIC(mdu33,mdu34,mdu35,mdu36,mdu37,mdu38,mdu39,mdu40,
				mdu41,mdu42,mdu43,mdu44,mdu45,mdu46,mdu47,mdu48,mdu49,mdu50,
				mdu51,mdu52,mdu53,mdu54,mdu55,mdu56,mdu57,mdu58,mdu59,mdu60,mdu61,mdu62)$AIC)
min(AIC(mdu63,mdu64,mdu65,mdu66,mdu67,mdu68,mdu69,mdu70,
				mdu71,mdu72,mdu73,mdu74,mdu75,mdu76,mdu77,mdu78,mdu79,mdu80,
				mdu81,mdu82,mdu83,mdu84,mdu85,mdu86,mdu87,mdu88,mdu89,mdu90,mdu91,mdu92,mdu93,mdu94,mdu95,mdu96)$AIC)

#AIC Modele Presence/absence par UGA
min(AIC(mpau1,mpau2,mpau3,mpau4,mpau5,mpau6,mpau7,mpau8,mpau9,mpau10,
				mpau11,mpau12,mpau13,mpau14,mpau15,mpau16,mpau17,mpau18,mpau19,mpau20,
				mpau21,mpau22,mpau23,mpau24,mpau25,mpau26,mpau27,mpau28,mpau29,mpau30,
				mpau31,mpau32)$AIC)
min(AIC(mpau33,mpau34,mpau35,mpau36,mpau37,mpau38,mpau39,mpau40,
				mpau41,mpau42,mpau43,mpau44,mpau45,mpau46,mpau47,mpau48,mpau49,mpau50,
				mpau51,mpau52,mpau53,mpau54,mpau55,mpau56,mpau57,mpau58,mpau59,mpau60,mpau61,mpau62)$AIC)
min(AIC(mpau63,mpau64,mpau65,mpau66,mpau67,mpau68,mpau69,mpau70,
				mpau71,mpau72,mpau73,mpau74,mpau75,mpau76,mpau77,mpau78,mpau79,mpau80,
				mpau81,mpau82,mpau83,mpau84,mpau85,mpau86,mpau87,mpau88,mpau89,mpau90,mpau91,mpau92,mpau93,mpau94,mpau95,mpau96)$AIC)

#kappa
require(PresenceAbsence)
mpa<-mpa174
confusion_matrix<-cmx(data.frame(plotID=rownames(ers),observed=ers$totalnumber!=0,predicted=predict(mpa,newdata=ers,type="response")))
Kappa(confusion_matrix)
glm.kappa(mpa)
anova(mpa,test="F")


m1<-gam(d~s(annee,3)+as.factor(UGA1)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet),data=ers,family=binomial())
m2<-gam(d~s(annee,3)+as.factor(UGA2)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet),data=ers,family=binomial())
m3<-gam(d~s(annee,3)+as.factor(UGA3)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet),data=ers,family=binomial())
m4<-gam(d~s(annee,3)+as.factor(UGA4)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet),data=ers,family=binomial())
m5<-gam(d~s(annee,3)+as.factor(UGA5)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet),data=ers,family=binomial())
m6<-gam(d~s(annee,3)+as.factor(UGA6)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet),data=ers,family=binomial())
m7<-gam(d~s(annee,3)+as.factor(UGA7)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet),data=ers,family=binomial())
m8<-gam(d~s(annee,3)+as.factor(UGA8)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet),data=ers,family=binomial())
m9<-gam(d~s(annee,3)+as.factor(UGA9)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet),data=ers,family=binomial())
m10<-gam(d~s(annee,3)+as.factor(UGA10)+s(elev_mean,3)+s(distance_sea,3)+s(cs_nbdams,3)+s(p_agricultural,3)+s(p_no_impact,3)+s(p_up_urban,3)+s(p_wet),data=ers,family=binomial())

as.numeric(as.factor(ers$uga))
mod<-m2
summary(mod)
x11()
par(mfrow=c(2,5))
plot(mod,se=T)
namemod<-labels(mod)[1]
plot.gam(mod,se=T,terms="s(annee, 3)")
par(mfrow=c(2,5))
termplot(mod,se=T)
vis.gam(mod,view=c("annee","elev_mean"))

#detach("package:gam")
library(mgcv)
md<-gam(d~as.factor(uga)+s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=Gamma(link=log))
par(mfrow=c(2,5))
plot(md,all.terms=T)
summary(md)
anova(md)
x11()
plot(md,all.terms=T,pages=1)


#Meilleur modèle
x11();par(mfrow=c(2,4));plot(md77,se=T)
summary(md77)

#Modèle 77 par UGA
AIC(gam(d~annee:uga+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial()))
par(mfrow=c(2,4));plot(gam(d~annee:uga+annee+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial()),se=T)
par(mfrow=c(2,4));plot(gam(d~annee:uga+annee+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial()),se=T)


#Meilleurs modèles
#France
#AIC(md173,md189,md171)
#md189<-gam(d~s(annee)+s(elev_mean)+s(work)+s(cs_height)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
#Problème variable work à revoir pour le modele md189
#md173<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_height)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
#md171<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_no_impact)+s(p_up_urban)+s(p_wet),data=ers,family=binomial())
#Adour md97
#Artois Picardie md246
#Bretagne md81

x11()
plot(md173,se=T,residuals=T,page=1)
#Problème avec un point où elev_mean>1500 m
ers[ers$totalnumber>0&ers$cs_height>100,c("st_id","gid","wso1_id","up_area","elev_mean","temp_mean","uga","totalnumber","cs_height")]

#choose k
library(mgcv)
detach(gam)
md1713<-gam(d~s(elev_mean,k=3)+s(p_urban,k=3),data=ers,family=binomial(),method="REML")




#Bretagne
md1712<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban)+s(p_unimpact),data=ers[ers$totalnumber>0&ers$uga=="Bretagne",],family=binomial())
x11()
plot(md1712,se=T,page=1)

#Corse
md1712<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_up_agricultural)+s(p_up_urban)+s(p_unimpact),data=ers[ers$totalnumber>0&ers$uga=="Corse",],family=binomial())
x11()
plot(md1712,se=T,page=1)


#Modèles dans result11022011
#Meilleurs modèles TOUTES les variables de la CLC sont intégrées dans le modèle 
#impossible d'intégrer p_art_14 message d'erreur 
load(file=paste(datawd,"/dataEDAccm/result11022011.RData",sep=""))
print.aic.glm(resultat=result,nb_model=15,delta.aic=2000,kappa=FALSE,
		nb_digit_aic=1)
#1         s(elev_mean) + s(work) + s(cs_height) + s(p_hetagr_24) + s(p_pasture_23) + s(p_arable_21) + s(p_forest_31) + s(p_art_11_13) + s(p_natural_32_33) + s(p_wetlands_4) + s(p_inwat_51) 12243.9       1
#2  s(elev_mean) + s(distance_sea) + s(cs_height) + s(p_hetagr_24) + s(p_pasture_23) + s(p_arable_21) + s(p_forest_31) + s(p_art_11_13) + s(p_natural_32_33) + s(p_wetlands_4) + s(p_inwat_51) 12244.1       2
#3                           s(elev_mean) + s(work) + s(cs_height) + s(p_hetagr_24) + s(p_pasture_23) + s(p_arable_21) + s(p_forest_31) + s(p_art_11_13) + s(p_natural_32_33) + s(p_inwat_51) 12245.3       3
#4                    s(elev_mean) + s(distance_sea) + s(cs_height) + s(p_hetagr_24) + s(p_pasture_23) + s(p_arable_21) + s(p_forest_31) + s(p_art_11_13) + s(p_natural_32_33) + s(p_inwat_51) 12245.4       4

mdc1<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_height)+s(p_hetagr_24)+s(p_pasture_23)+s(p_arable_21)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33)+s(p_wetlands_4)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc2<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_height)+s(p_hetagr_24)+s(p_pasture_23)+s(p_arable_21)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc3<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_height)+s(p_hetagr_24)+s(p_pasture_23)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc4<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_height)+s(p_hetagr_24)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc5<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_height)+s(p_hetagr_24)+s(p_art_11_13)+s(p_natural_32_33)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc6<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_height)+s(p_hetagr_24)+s(p_pasture_23)+s(p_arable_21)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33),data=ers,family=Gamma(link=log()))
mdc7<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_height)+s(p_hetagr_24)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33),data=ers,family=Gamma(link=log()))

mdc8<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_hetagr_24)+s(p_pasture_23)+s(p_arable_21)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33)+s(p_wetlands_4)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc9<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_hetagr_24)+s(p_pasture_23)+s(p_arable_21)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc10<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_hetagr_24)+s(p_pasture_23)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc11<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_hetagr_24)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc12<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_hetagr_24)+s(p_art_11_13)+s(p_natural_32_33)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc13<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_hetagr_24)+s(p_pasture_23)+s(p_arable_21)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33),data=ers,family=Gamma(link=log()))
mdc14<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(nbdams)+s(p_hetagr_24)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33),data=ers,family=Gamma(link=log()))

mdc15<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_hetagr_24)+s(p_pasture_23)+s(p_arable_21)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33)+s(p_wetlands_4)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc16<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_hetagr_24)+s(p_pasture_23)+s(p_arable_21)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc17<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_hetagr_24)+s(p_pasture_23)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc18<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_hetagr_24)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc19<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_hetagr_24)+s(p_art_11_13)+s(p_natural_32_33)+s(p_inwat_51),data=ers,family=Gamma(link=log()))
mdc20<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_hetagr_24)+s(p_pasture_23)+s(p_arable_21)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33),data=ers,family=Gamma(link=log()))
mdc21<-gam(d~s(annee)+s(elev_mean)+s(distance_sea)+s(cs_nbdams)+s(p_hetagr_24)+s(p_forest_31)+s(p_art_11_13)+s(p_natural_32_33),data=ers,family=Gamma(link=log()))


AIC(mdc1,mdc2,mdc3,mdc4,mdc5,mdc6,mdc7,mdc8,mdc9,mdc10,mdc11,mdc12,mdc13,mdc14,mdc15,mdc16,mdc17,mdc18,mdc19,mdc20,mdc21)
summary(mdc7)
#x11();plot(mdc7,se=T,page=1)
x11();par(mfrow=c(3,4));plot(mdc2,se=T)
summary(mdc2)
x11();par(mfrow=c(3,4));plot(mdc9,se=T)
summary(mdc9)
x11();par(mfrow=c(3,4));plot(mdc15,se=T)
summary(mdc15)

x11();par(mfrow=c(2,4));plot(md1,se=T)
summary(md1)
x11();par(mfrow=c(2,4));plot(md3,se=T)
summary(md3)




min(AIC(mpa1,mpa2,mpa3,mpa4,mpa5,mpa6,mpa7,mpa8,mpa9,mpa10,
				mpa11,mpa12,mpa13,mpa14,mpa15,mpa16,mpa17,mpa18,mpa19,mpa20,
				mpa21,mpa22,mpa23,mpa24,mpa25,mpa26,mpa27,mpa28,mpa29,mpa30,
				mpa31,mpa32)$AIC)
min(AIC(mpa33,mpa34,mpa35,mpa36,mpa37,mpa38,mpa39,mpa40,
				mpa41,mpa42,mpa43,mpa44,mpa45,mpa46,mpa47,mpa48,mpa49,mpa50,
				mpa51,mpa52,mpa53,mpa54,mpa55,mpa56,mpa57,mpa58,mpa59,mpa60,mpa61,mpa62)$AIC)
min(AIC(mpa63,mpa64,mpa65,mpa66,mpa67,mpa68,mpa69,mpa70,
				mpa71,mpa72,mpa73,mpa74,mpa75,mpa76,mpa77,mpa78,mpa79,mpa80,
				mpa81,mpa82,mpa83,mpa84,mpa85,mpa86,mpa87,mpa88,mpa89,mpa90,mpa91,mpa92,mpa93,mpa94,mpa95,mpa96)$AIC)




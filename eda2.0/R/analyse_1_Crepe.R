# Integrating data from CREPE
# Virtual data from Patrick
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

source("EDACCM/init.r")

#.........................................................................................................................
#Version 12 octobre 2011

ers<-read.table(file=paste(datawd,"/dataEDAccm/VirtualData/Crepe_test_october/EDASurvey.csv",sep=""),sep=";",h=TRUE)
head(ers)
dim(ers)

names(ers)[grep("stationId",names(ers))]<-"st_id"
names(ers)[grep("distSea",names(ers))]<-"distance_sea"
names(ers)[grep("distSource",names(ers))]<-"distance_source"
names(ers)[grep("upstreamStreamingArea",names(ers))]<-"up_area"
names(ers)[grep("catchment",names(ers))]<-"wso_id"
#names(ers)[grep("stretchID",names(ers))]<-"wso1_id"
names(ers)[grep("shreve",names(ers))]<-"shree"
names(ers)[grep("year",names(ers))]<-"annee"
names(ers)[grep("nbDownstreamDams",names(ers))]<-"cs_nbdams"

ers$relative_distance<-ers$distance_sea/(ers$distance_sea+ers$distance_source)
ers$uga<-"Crepe"
ers$d<-(ers$eff0_15+ers$eff15_30+ers$eff30_45+ers$eff45_60+ers$effSup60)/ers$fishedSurface  #nb eel/km²
ers$totalnumber<-ers$eff0_15+ers$eff15_30+ers$eff30_45+ers$eff45_60+ers$effSup60

save(ers,file=paste(datawd,"/dataEDAccm/ersokCrepe.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ersokCrepe.RData",sep=""))

ccm<-read.table(file=paste(datawd,"/dataEDAccm/VirtualData/Crepe_test_october/reachSurvey.csv",sep=""),sep=";",h=TRUE)
head(ccm)

names(ccm)[grep("catchment",names(ccm))]<-"wso_id"
names(ccm)[grep("reachId",names(ccm))]<-"wso1_id"
names(ccm)[grep("distSea",names(ccm))]<-"distance_sea"
names(ccm)[grep("distSource",names(ccm))]<-"distance_source"
names(ccm)[grep("upstreamStreamingArea",names(ccm))]<-"up_area"
names(ccm)[grep("shreve",names(ccm))]<-"shree"
names(ccm)[grep("length",names(ccm))]<-"shape_leng"
names(ccm)[grep("nbDownstreamDams",names(ccm))]<-"cs_nbdams"
ccm$relative_distance<-ccm$distance_sea/(ccm$distance_sea+ccm$distance_source)
ccm$uga<-"Crepe"

save(ccm,file=paste(datawd,"/dataEDAccm/ccm_Crepe.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ccm_Crepe.RData",sep=""))

biology<-read.table(file=paste(datawd,"/dataEDAccm/VirtualData/Crepe_test_october/fisheryBiologicalSurvey.csv",sep=""),sep=";",h=TRUE)
head(biology)
save(biology,file=paste(datawd,"/dataEDAccm/biology_Crepe.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/biology_Crepe.RData",sep=""))

fishing<-read.table(file=paste(datawd,"/dataEDAccm/VirtualData/Crepe_test_october/electroFishingSurvey.csv",sep=""),sep=";",h=TRUE)
head(fishing)
save(fishing,file=paste(datawd,"/dataEDAccm/fishing_Crepe.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/fishing_Crepe.RData",sep=""))

halieutic<-read.table(file=paste(datawd,"/dataEDAccm/VirtualData/Crepe_test_october/fisheryHalieuticSurvey.csv",sep=""),sep=";",h=TRUE)
head(halieutic)
save(halieutic,file=paste(datawd,"/dataEDAccm/halieutic_Crepe.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/halieutic_Crepe.RData",sep=""))

ccmtest<-read.table(file=paste(datawd,"/dataEDAccm/VirtualData/Crepe_test_october/electroFishingOmnicient.csv",sep=""),sep=";",h=TRUE)
head(ccmtest)
save(ccmtest,file=paste(datawd,"/dataEDAccm/electroFishingOmnicient_Crepe.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/electroFishingOmnicient_Crepe.RData",sep=""))
names(ccmtest)[grep("catchment",names(ccmtest))]<-"wso_id"
names(ccmtest)[grep("reachId",names(ccmtest))]<-"wso1_id"

#...................................................................................................................
#Version 8 July 2011
ers<-read.table(file=paste(datawd,"/dataEDAccm/VirtualData/EDASurvey.csv",sep=""),sep=";",h=TRUE)
head(ers)

names(ers)[grep("stationId",names(ers))]<-"st_id"
names(ers)[grep("distSea",names(ers))]<-"distance_sea"
names(ers)[grep("distSource",names(ers))]<-"distance_source"
names(ers)[grep("upstreamStreamingArea",names(ers))]<-"up_area"
names(ers)[grep("catchment",names(ers))]<-"wso_id"
names(ers)[grep("stretchID",names(ers))]<-"wso1_id"
names(ers)[grep("shreve",names(ers))]<-"shree"
names(ers)[grep("year",names(ers))]<-"annee"
names(ers)[grep("nbDownstreamDams",names(ers))]<-"cs_nbdams"

ers$relative_distance<-ers$distance_sea/(ers$distance_sea+ers$distance_source)
ers$uga<-"Crepe"
ers$d<-(ers$eff0_15+ers$eff15_30+ers$eff30_45+ers$eff45_60+ers$effSup60)/ers$fishedSurface  #nb eel per km²
ers$totalnumber<-ers$eff0_15+ers$eff15_30+ers$eff30_45+ers$eff45_60+ers$effSup60

save(ers,file=paste(datawd,"/dataEDAccm/ersokCrepe.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ersokCrepe.RData",sep=""))

ccm<-read.table(file=paste(datawd,"/dataEDAccm/VirtualData/reachSurvey.csv",sep=""),sep=";",h=TRUE)
head(ccm)

names(ccm)[grep("catchment",names(ccm))]<-"wso_id"
names(ccm)[grep("reachId",names(ccm))]<-"wso1_id"
names(ccm)[grep("distSea",names(ccm))]<-"distance_sea"
names(ccm)[grep("distSource",names(ccm))]<-"distance_source"
names(ccm)[grep("upstreamStreamingArea",names(ccm))]<-"up_area"
names(ccm)[grep("shreve",names(ccm))]<-"shree"
names(ccm)[grep("length",names(ccm))]<-"shape_leng"
names(ccm)[grep("nbDownstreamDams",names(ccm))]<-"cs_nbdams"
ccm$relative_distance<-ccm$distance_sea/(ccm$distance_sea+ccm$distance_source)
ccm$uga<-"Crepe"

save(ccm,file=paste(datawd,"/dataEDAccm/ccm_Crepe.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ccm_Crepe.RData",sep=""))

biology<-read.table(file=paste(datawd,"/dataEDAccm/VirtualData/fisheryBiologicalSurvey.csv",sep=""),sep=";",h=TRUE)
head(biology)
save(biology,file=paste(datawd,"/dataEDAccm/biology_Crepe.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/biology_Crepe.RData",sep=""))

fishing<-read.table(file=paste(datawd,"/dataEDAccm/VirtualData/electroFishingSurvey.csv",sep=""),sep=";",h=TRUE)
head(fishing)
save(fishing,file=paste(datawd,"/dataEDAccm/fishing_Crepe.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/fishing_Crepe.RData",sep=""))

halieutic<-read.table(file=paste(datawd,"/dataEDAccm/VirtualData/fisheryHalieuticSurvey.csv",sep=""),sep=";",h=TRUE)
head(halieutic)
save(halieutic,file=paste(datawd,"/dataEDAccm/halieutic_Crepe.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/halieutic_Crepe.RData",sep=""))


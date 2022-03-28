# Hierarchical cluster analysis with the function varclus in Hmisc package
# To test the collinearity in the candidate predictors
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

# relancer l'init et le choix du secteur

load(file=paste(datawd,"/dataEDAccm/ersMeuse",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers_fullMeuse",secteur,".RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ccmMeuse",secteur,".RData",sep=""))
#ccm<-ccm$data
summary(ers)
dim(ers)


require(Hmisc)

names(ers)[grep("elev_mean",names(ers))]<-"elevation_mean"
names(ers)[grep("alt_gradie",names(ers))]<-"altitudinal_gradie"
names(ers)[grep("temp_mean",names(ers))]<-"temperature_mean"


#FRANCE - BRITTANY and RHONE
if(secteur%in%c("Brittany","Rhone")){
	mycol<-c("elevation_mean","altitudinal_gradie","slope_mean","temperature_mean","rain_mean",
		"relative_distance","distance_sea","distance_source",
		"cs_nbdams","p_up_agricultural","p_up_no_impact","p_up_urban",
		"p_urban","p_unimpact","p_agricultural")
}
#ANGLIAN
if(secteur%in%c("Anglian")){
	mycol<-c("elevation_mean","altitudinal_gradie","slope_mean","temperature_mean","rain_mean",
			"relative_distance","distance_sea","distance_source",
			"p_up_agricultural","p_up_no_impact","p_up_urban",
			"p_urban","p_unimpact","p_agricultural")
}
#BASQUE
if(secteur=="Basque"){
	mycol<-c("elevation_mean","altitudinal_gradie","slope_mean","temperature_mean","rain_mean",
		"relative_distance","distance_sea","distance_source","cs_score",
		"cs_nbdams","p_up_no_impact","p_up_urban",
		"p_urban","p_unimpact")
}
#WESTERN
if (secteur=="Western"){
	mycol<-c("elevation_mean","altitudinal_gradie","slope_mean","temperature_mean","rain_mean",
			"relative_distance","distance_sea","distance_source",
			"p_up_agricultural","p_up_no_impact",
			"p_unimpact","p_agricultural")
}
#IRELAND
if (secteur=="Ireland"){
	mycol<-c("elevation_mean","altitudinal_gradie","slope_mean","temperature_mean","rain_mean",
			"relative_distance","distance_sea",
			"p_up_agricultural","p_up_no_impact",
			"p_unimpact","p_agricultural",
			"p_non_calc_surf","p_very_calc_surf","p_mod_calc_surf",
			"cs_nbdams","cs_score")
}
#colnames(ers)
#MEUSE
if (secteur=="Meuse"){
	mycol<-c("elevation_mean","altitudinal_gradie","slope_mean","temperature_mean","rain_mean",
			"relative_distance","distance_sea","distance_source","strahler","shree" ,"scheid","c_height",
			"cs_height" ,"p_up_agricultural","p_up_no_impact",
			"p_unimpact","p_agricultural",
			"cs_nbdams", "c_area")
}
#colnames(ers)
#CREPE
if (secteur=="Crepe"){
	mycol<-c("relative_distance","distance_sea","distance_source","cs_nbdams","up_area")
}

mycol<-mycol[mycol%in%colnames(ers)]   #Problem cs_score =0 for france !!! 
mycol<-mycol[colSums(ers[mycol])!=0]

#EMU
v<-as.formula(paste("~",mycol,collapse="+"))
vc<-varclus(v,data=ers[,mycol],similarity="spearman") 
x11();
ugaList<-levels(as.factor(ers$uga))
x11()
png(filename=paste(datawd,"/dataEDAccm/graphiques/Hierarchical_clustering_1",ugaList,".png",sep=""))
par(mar=c(0,4.5,3.5,1));
plot.varclus(vc)
abline(h=0.6,col="red")  #to fix the threshold
mtext(secteur,side=3,padj=-1.7,font=2)
dev.off()
#End of the lauching for POSE project

#Scatter plot
#see in analyse_51_correlation

#UGA
#french emu

if (secteur!="Meuse"){
ugaList<-levels(as.factor(ers$fUGA))  #Rhin and Meuse merged
for(i in 1:length(ugaList)){
v<-as.formula(paste("~",mycol,collapse="+"))
vc<-varclus(v,data=ers[ers$fUGA==ugaList[i],mycol],similarity="spearman")
x11();par(mar=c(0,4.5,3.5,1));plot.varclus(vc)
mtext(paste(ugaList[i]),side=3,padj=-1.7,font=2)
dev.off()
} # must be >4 observations
}


#colnames(ers)


#clus8 <- cutree(vc$hclust,8)
#table(clus8)
#
#ddist<-dist(ers[,c("distance_sea","annee","cs_nbdams")],method="euclidian")
#hddist<-hclust(ddist,method="ward")
#plot(hddist,hang=-1,labels=ers[,"uga"])
#rm(mycol)




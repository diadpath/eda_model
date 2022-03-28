# Comparaison RHT et ERS
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Celine Jouanin
###############################################################################


#Création d'une colonne dans rht relative à la table ers_full et ers
rht$eff<-rht$wso1_id%in%ers_full$wso1_id  #ensemble des données de pêches
rht$efc<-rht$wso1_id%in%ers$wso1_id  #ensemble des données pêches complétes uniquemet
rht$es<-0  #RHT global
rht$es[rht$efc==TRUE]<-1  #ers
rht$es[rht$eff==TRUE&rht$efc==FALSE]<-2
#es=1 : ERS, es>=1 : ERS_full

#Colonnes à sélectionner dans la rht :
#names(rht) 7,8,11,13:21,25:29,31:58
for(i in c(7,8,13:16,18:20,25:29,32:55,57:58)){
	x11()
	par(mar=c(2.2,3.8,1.4,1.2))
	boxplot(rht[,i],rht[rht$es>=1,i],rht[rht$es==1,i],ylab=names(rht)[i],axis=F)
	axis(1,1:3,c("rht","ers_full","ers"))
	lines(c(0.6,1.4),c(mean(rht[,i],na.rm=T),mean(rht[,i],na.rm=T)),col="red")
	lines(c(1.6,2.4),c(mean(rht[rht$es>=1,i],na.rm=T),mean(rht[rht$es>=1,i],na.rm=T)),col="red")
	lines(c(2.6,3.4),c(mean(rht[rht$es==1,i],na.rm=T),mean(rht[rht$es==1,i],na.rm=T)),col="red")
}

#Test statistique de la Différence entre RHT et ERS (Test de Mann-Whitney)
for(i in c(7,8,13:16,18:20,25:29,32:55,57:58)){
	print(names(rht)[i])
	print(wilcox.test(rht[,i],rht[rht$es==1,i]))
}
#Pas de différence significative pour :up_marwat_52, up_art_14, marwat_52, inwat_51
	
#Test statistique de la Différence entre RHT et ERS_full (Test de Mann-Whitney)
for(i in c(7,8,13:16,18:20,25:29,32:55,57:58)){
	print(names(rht)[i])
	print(wilcox.test(rht[,i],rht[rht$es>=1,i]))
}
#Pas de différence significative pour :up_marwat_52, marwat_52


#En fonction du rang de strahler
for(j in 1:8){
for(i in c(13:16,18:20,25:29,32:55,57:58)){
	x11()
	par(mar=c(2.2,3.8,1.1,1.2))
	boxplot(rht[rht$strahler==j,i],rht[rht$es>=1&rht$strahler==j,i],rht[rht$es==1&rht$strahler==j,i],ylab=names(rht)[i],axis=F,main=paste("strahler=",j))
	axis(1,1:3,c("rht","ers_full","ers"))
	lines(c(0.6,1.4),c(mean(rht[rht$strahler==j,i]),mean(rht[rht$strahler==j,i])),col="red")
	lines(c(1.6,2.4),c(mean(rht[rht$es>=1&rht$strahler==j,i]),mean(rht[rht$es>=1&rht$strahler==j,i])),col="red")
	lines(c(2.6,3.4),c(mean(rht[rht$es==1&rht$strahler==j,i]),mean(rht[rht$es==1&rht$strahler==j,i])),col="red")
	}
}

#Strahler
x11()
par(mfrow=c(1,3))
barplot(tapply(rht$strahler,rht$strahler,sum)/length(rht$strahler),main="rht")
barplot(tapply(rht[rht$es>=1,"strahler"],rht[rht$es>=1,"strahler"],sum)/length(rht[rht$es>=1,"strahler"]),main="ers_full")
barplot(tapply(rht[rht$es==1,"strahler"],rht[rht$es==1,"strahler"],sum)/length(rht[rht$es==1,"strahler"]),main="ers")
  #--> privilégie les ordres de strahler 2-5 plutot que 1

#UGA
x11()
par(mfrow=c(1,3))
barplot(tapply(rht$uga,rht$uga,sum)/length(rht$uga),main="rht")
barplot(tapply(rht[rht$es>=1,"uga"],rht[rht$es>=1,"uga"],sum)/length(rht[rht$es>=1,"uga"]),main="ers_full")
barplot(tapply(rht[rht$es==1,"uga"],rht[rht$es==1,"uga"],sum)/length(rht[rht$es==1,"uga"]),main="ers")
#problémes avec UGA=NA  wso_id=442529, 291495, 342310
#summary(as.factor(rht[is.na(rht$uga),"wso_id"]))


#Distribution des trois jeux de données - density plot
#Problème : cum_len_sea avec NA dans RHT et ers_full
#Variables contenant des NA : cum_len_sea14, c_height 16,c_score17
for(i in c(7,8,13,15,17:20,25:29,32:55,57:58)){
	x11()
	plot(density(rht[,i]), 
			xlim=range(c(rht[,i],rht[rht$es>=1,i],rht[rht$es==1,i])),
			ylim=range(c(density(rht[,i])$y,density(rht[rht$es>=1,i])$y,density(rht[rht$es==1,i])$y)))
	lines(density(rht[rht$es>=1,i]), col=2)
	lines(density(rht[rht$es==1,i]), col=3)
	rug(rht[,i], col=1, ticksize=0.01, line=2.5)
	rug(rht[rht$es>=1,i], col=2, ticksize=0.01, line=3.0)
	rug(rht[rht$es==1,i], col=3, ticksize=0.01, line=3.5)
}

#Description des variables par classes
#for(i in c(13:21,25:29,32:55,57:58)){
#	print(assign(paste("rht$cl",names(rht)[i],sep=""),cut(rht[,i],12)))
#}


rht$CLdistance_sea<-cut(rht$distance_sea,12)
rht$CLdistance_source<-cut(rht$distance_source,12)
rht$CLnbdams<-cut(rht$nbdams,12)
rht$CLcs_nbdams<-cut(rht$cs_nbdams,12)
rht$CLelev_mean<-cut(rht$elev_mean,12)
rht$CLslope_mean<-cut(rht$slope_mean,12)
rht$CLt_juil<-cut(rht$tjuil_moy,12)
rht$CLt_janv<-cut(rht$tjanv_moy,12)
rht$CLcatchment_area<-cut(rht$catchment_area,12)
rht$CLup_catchment_area<-cut(rht$up_catchment_area,12)
rht$CLrelative_distance<-cut(rht$relative_distance,12)

for(i in 62:76){
all <- c(table(rht[,i])/dim(rht)[1],
		table(rht[rht$es>=1,i])/dim(rht[rht$es>=1,])[1],
		table(rht[rht$es==1,i])/dim(rht[rht$es==1,])[1])
x11()
barplot(table(rht[,i])/dim(rht)[1],ylim=c(0,max(all)),las=3,ylab=names(rht)[i])
barplot(table(rht[rht$es>=1,i])/dim(rht[rht$es>=1,])[1],ylim=c(0,max(all)),las=3,col="red",add=TRUE)
barplot(table(rht[rht$es==1,i])/dim(rht[rht$es==1,])[1],ylim=c(0,max(all)),las=3,col="blue",add=TRUE)
legend("topright",c("rht","ers","ers_full"),col=c("grey","red","blue"),bty="n",box.lty=1,fill=c("grey","red","blue"))
}

#RHT et ERS
for(i in 62:76){
	par(mar=c(3,3.8,1.4,1.2))
	all <- c(table(rht[,i])/dim(rht)[1],
			table(rht[rht$es==1,i])/dim(rht[rht$es==1,])[1])
	x11()
	barplot(table(rht[,i])/dim(rht)[1],ylim=c(0,max(all)),las=3,ylab=substring(names(rht)[i],3))
	barplot(table(rht[rht$es==1,i])/dim(rht[rht$es==1,])[1],ylim=c(0,max(all)),las=3,col="blue",add=TRUE)
	legend("topright",c("rht","ers"),col=c("grey","blue"),bty="n",box.lty=1,fill=c("grey","blue"))
}



#Histogramme - Stacking boxplot - A FINIR
for(i in c(7,8,13:16,18:20,25:29,32:55,57:58)){
	all <- c(rht[,i],rht[rht$es>=1,i],rht[rht$es==1,i]);
	hist(rht[,i], breaks=seq(min(all), max(all)+300, by=300),
		xlim = c(min(all), max(all+0.01)),
		main = "hist", xlab = "distribution", ylab= "", col=1);
	box();
	par(new=T);
	hist(rht[rht$es>=1,i], breaks=seq(min(all), max(all)+300, by=300),
		xlim = c(min(all), max(all+0.01)),
		main = "", xlab = "", ylab= "", col=2);
	box();
	par(new=T);
	hist(rht[rht$es==1,i], breaks=seq(min(all), max(all)+300, by=300),
		xlim = c(min(all), max(all+0.01)),
		main = "", xlab = "", ylab= "", col=3);
	box();
}




#Détermination de classes : bin.var(rht$elev_mean, bins=10, method='intervals',labels=NULL)

# calcul des pentes moyennes
#rht$work<-(rht$elev_mean*rht$distance_sea)^(1/2) #Problème dans le calcul, je comprend pas

boxplot()
hist(rht$elev_mean, col = "yellow",
		border = "red",
		main= paste("Elev_mean", nrow(rht),
				"river segments" ),
		xlab = "Elev_mean", proba = TRUE,
		ylim=c(0,max(densrht$y)))
lines(density(rht$elev_mean), lwd = 3,
		col = "darkblue" )
lines(density(ers_full$elev_mean), lwd = 3,
		col = "green" )
lines(density(ers$elev_mean), lwd = 3,
		col = "violet" )



#Détermination des classes de variables
analyse_cl_dsea<-function(data){
	data$cl_dsea<-rep(1,dim(data)[1])
	data$cl_dsea[data$distance_sea<=50]<-"]0-50]"
	data$cl_dsea[data$distance_sea>50]<-"]50-100]"
	data$cl_dsea[data$distance_sea>100]<-"]100-150]"
	data$cl_dsea[data$distance_sea>150]<-"]150-200]"
	data$cl_dsea[data$distance_sea>200]<-"]200-250]"
	data$cl_dsea[data$distance_sea>250]<-"]250-300]"
	data$cl_dsea[data$distance_sea>300]<-"]300-350]"
	data$cl_dsea[data$distance_sea>350]<-"]350-400]"
	data$cl_dsea[data$distance_sea>400]<-"]400-450]"
	data$cl_dsea[data$distance_sea>450]<-"]450-500]"
	data$cl_dsea[data$distance_sea>500]<-">500"
	#data$cl_dsea[data$distance_sea==0]<-"0"
	data$cl_dsea <- ordered(data$cl_dsea, levels=c("]0-50]","]50-100]","]100-150]","]150-200]","]200-250]","]250-300]","]300-350]","]350-400]","]400-450]","]450-500]",">500"))
	return(data)
}

analyse_cl_dsource<-function(data){
	data$cl_dsource<-rep(1,dim(data)[1])
	data$cl_dsource[data$distance_source<=50]<-"]0-50]"
	data$cl_dsource[data$distance_source>50]<-"]50-100]"
	data$cl_dsource[data$distance_source>100]<-"]100-150]"
	data$cl_dsource[data$distance_source>150]<-"]150-200]"
	data$cl_dsource[data$distance_source>200]<-"]200-250]"
	data$cl_dsource[data$distance_source>250]<-"]250-300]"
	data$cl_dsource[data$distance_source>300]<-"]300-350]"
	data$cl_dsource[data$distance_source>350]<-"]350-400]"
	data$cl_dsource[data$distance_source>400]<-"]400-450]"
	data$cl_dsource[data$distance_source>450]<-"]450-500]"
	data$cl_dsource[data$distance_source>500]<-">500"
	#data$cl_dsource[data$distance_source==0]<-"0"
	data$cl_dsource <- ordered(data$cl_dsource, levels=c("]0-50]","]50-100]","]100-150]","]150-200]","]200-250]","]250-300]","]300-350]","]350-400]","]400-450]","]450-500]",">500"))
	return(data)
}

analyse_cl_purban<-function(data){
	data$cl_purban<-rep(1,dim(data)[1])
	data$cl_purban[data$p_urban<=0.2]<-"[0-20]"
	data$cl_purban[data$p_urban>0.2]<-"]20-40]"
	data$cl_purban[data$p_urban>0.4]<-"]40-60]"
	data$cl_purban[data$p_urban>0.6]<-"]60-80]"
	data$cl_purban[data$p_urban>0.8]<-"]80-100]"
	data$cl_purban <- ordered(data$cl_purban, levels=c("[0-20]","]20-40]","]40-60]","]60-80]","]80-100]"))
	return(data)
}

analyse_cl_pupurban<-function(data){
	data$cl_pupurban<-rep(1,dim(data)[1])
	data$cl_pupurban[data$p_up_urban<=0.2]<-"[0-20]"
	data$cl_pupurban[data$p_up_urban>0.2]<-"]20-40]"
	data$cl_pupurban[data$p_up_urban>0.4]<-"]40-60]"
	data$cl_pupurban[data$p_up_urban>0.6]<-"]60-80]"
	data$cl_pupurban[data$p_up_urban>0.8]<-"]80-100]"
	data$cl_pupurban <- ordered(data$cl_pupurban, levels=c("[0-20]","]20-40]","]40-60]","]60-80]","]80-100]"))
	return(data)
}

analyse_cl_pagricultural<-function(data){
	data$cl_pagricultural<-rep(1,dim(data)[1])
	data$cl_pagricultural[data$p_agricultural<=0.2]<-"[0-20]"
	data$cl_pagricultural[data$p_agricultural>0.2]<-"]20-40]"
	data$cl_pagricultural[data$p_agricultural>0.4]<-"]40-60]"
	data$cl_pagricultural[data$p_agricultural>0.6]<-"]60-80]"
	data$cl_pagricultural[data$p_agricultural>0.8]<-"]80-100]"
	data$cl_pagricultural <- ordered(data$cl_pagricultural, levels=c("[0-20]","]20-40]","]40-60]","]60-80]","]80-100]"))
	return(data)
}


analyse_cl_pupagricultural<-function(data){
	data$cl_pupagricultural<-rep(1,dim(data)[1])
	data$cl_pupagricultural[data$p_up_agricultural<=0.2]<-"[0-20]"
	data$cl_pupagricultural[data$p_up_agricultural>0.2]<-"]20-40]"
	data$cl_pupagricultural[data$p_up_agricultural>0.4]<-"]40-60]"
	data$cl_pupagricultural[data$p_up_agricultural>0.6]<-"]60-80]"
	data$cl_pupagricultural[data$p_up_agricultural>0.8]<-"]80-100]"
	data$cl_pupagricultural <- ordered(data$cl_pupagricultural, levels=c("[0-20]","]20-40]","]40-60]","]60-80]","]80-100]"))
	return(data)
}

analyse_cl_punimpact<-function(data){
	data$cl_punimpact<-rep(1,dim(data)[1])
	data$cl_punimpact[data$p_unimpact<=0.2]<-"[0-20]"
	data$cl_punimpact[data$p_unimpact>0.2]<-"]20-40]"
	data$cl_punimpact[data$p_unimpact>0.4]<-"]40-60]"
	data$cl_punimpact[data$p_unimpact>0.6]<-"]60-80]"
	data$cl_punimpact[data$p_unimpact>0.8]<-"]80-100]"
	data$cl_punimpact <- ordered(data$cl_punimpact, levels=c("[0-20]","]20-40]","]40-60]","]60-80]","]80-100]"))
	return(data)
}

analyse_cl_pupnoimpact<-function(data){
	data$cl_pupnoimpact<-rep(1,dim(data)[1])
	data$cl_pupnoimpact[data$p_up_no_impact<=0.2]<-"[0-20]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.2]<-"]20-40]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.4]<-"]40-60]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.6]<-"]60-80]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.8]<-"]80-100]"
	data$cl_pupnoimpact <- ordered(data$cl_pupnoimpact, levels=c("[0-20]","]20-40]","]40-60]","]60-80]","]80-100]"))
	return(data)
}

analyse_cl_elevmean<-function(data){
	data$cl_elevmean<-rep(1,dim(data)[1])
	data$cl_elevmean[data$elev_mean<=100]<-"<=100"
	data$cl_elevmean[data$elev_mean>100]<-"]100-200]"
	data$cl_elevmean[data$elev_mean>200]<-"]200-300]"
	data$cl_elevmean[data$elev_mean>300]<-"]300-400]"
	data$cl_elevmean[data$elev_mean>400]<-"]400-500]"
	data$cl_elevmean[data$elev_mean>500]<-"]500-600]"
	data$cl_elevmean[data$elev_mean>600]<-"]600-700]"
	data$cl_elevmean[data$elev_mean>700]<-"]700-800]"
	data$cl_elevmean[data$elev_mean>800]<-"]800-900]"
	data$cl_elevmean[data$elev_mean>900]<-">900"
	#data$cl_elevmean[data$elev_mean==0]<-"0"
	data$cl_elevmean <- ordered(data$cl_elevmean, levels=c("<=100","]100-200]","]200-300]","]300-400]","]400-500]","]500-600]",
					"]600-700]","]700-800]","]800-900]",">900"))
	return(data)
}

analyse_cl_csnbdams<-function(data){
	data$cl_csnbdams<-rep(0,dim(data)[1])
	data$cl_csnbdams[data$cs_nbdams<=20]<-"<=20"
	data$cl_csnbdams[data$cs_nbdams>20]<-"]20-40]"
	data$cl_csnbdams[data$cs_nbdams>40]<-"]40-60]"
	data$cl_csnbdams[data$cs_nbdams>60]<-"]60-80]"
	data$cl_csnbdams[data$cs_nbdams>80]<-"]80-100]"
	data$cl_csnbdams[data$cs_nbdams>100]<-"]100-150]"
	data$cl_csnbdams[data$cs_nbdams>150]<-"]150-200]"
	data$cl_csnbdams[data$cs_nbdams>200]<-"]200-270]"
	data$cl_csnbdams <- ordered(data$cl_csnbdams, levels=c("<=20","]20-40]",
					"]40-60]","]60-80]","]80-100]","]100-150]","]150-200]",
					"]200-270]"))
	return(data)
}

analyse_cl_tjuilmoy<-function(data){
	data$cl_tjuilmoy<-rep(0,dim(data)[1])
	data$cl_tjuilmoy[data$tjuil_moy<=12]<-"]0-12]"
	data$cl_tjuilmoy[data$tjuil_moy>12]<-"]12-14]"
	data$cl_tjuilmoy[data$tjuil_moy>14]<-"]14-16]"
	data$cl_tjuilmoy[data$tjuil_moy>16]<-"]16-18]"
	data$cl_tjuilmoy[data$tjuil_moy>18]<-"]18-20]"
	data$cl_tjuilmoy[data$tjuil_moy>20]<-"]20-22]"
	data$cl_tjuilmoy[data$tjuil_moy>22]<-"]22-24]"
	data$cl_tjuilmoy[data$tjuil_moy>24]<-"]24-26]"
	data$cl_tjuilmoy <- ordered(data$cl_tjuilmoy, levels=c("]0-12]","]12-14]","]14-16]",
					"]16-18]","]18-20]","]20-22]","]22-24]","]24-26]"))
	return(data)
}

analyse_cl_tjanmoy<-function(data){
	data$cl_janmoy<-rep(0,dim(data)[1])
	data$cl_janmoy[data$tjan_moy<=0]<-"<=0"
	data$cl_janmoy[data$tjan_moy>0]<-"]0-2]"
	data$cl_janmoy[data$tjan_moy>2]<-"]2-4]"
	data$cl_janmoy[data$tjan_moy>4]<-"]4-6]"
	data$cl_janmoy[data$tjan_moy>6]<-"]6-8]"
	data$cl_janmoy[data$tjan_moy>8]<-">8"
	data$cl_janmoy <- ordered(data$cl_janmoy, levels=c("<=0","]0-2]","]2-4]",
					"]4-6]","]6-8]",">8"))
	return(data)
}

analyse_cl_slope<-function(data){
	data$cl_slope<-rep(0,dim(data)[1])
	data$cl_slope[data$slope<=50]<-"[0-50]"
	data$cl_slope[data$slope>50]<-"]50-100]"
	data$cl_slope[data$slope>100]<-"]100-150]"
	data$cl_slope[data$slope>150]<-"]150-200]"
	data$cl_slope[data$slope>200]<-">200"
	data$cl_slope <- ordered(data$cl_slope, levels=c("[0-50]","]50-100]",
					"]100-150]","]150-200]",">200"))
	return(data)
}

analyse_cl_module<-function(data){
	data$cl_module<-rep(0,dim(data)[1])
	data$cl_module[data$module<=20]<-"[0-20]"
	data$cl_module[data$module>20]<-"]20-40]"
	data$cl_module[data$module>40]<-"]40-60]"
	data$cl_module[data$module>60]<-"]60-80]"
	data$cl_module[data$module>80]<-"]80-100]"
	data$cl_module[data$module>100]<-"]100-200]"
	data$cl_module[data$module>200]<-">200"
	data$cl_module <- ordered(data$cl_module, levels=c("[0-20]","]20-40]",
					"]40-60]","]60-80]","]80-100]","]100-200]",">200"))
	return(data)
}

analyse_cl_minqmx<-function(data){
	data$cl_minqmx<-rep(0,dim(data)[1])
	data$cl_minqmx[data$minqmx<=20]<-"[0-20]"
	data$cl_minqmx[data$minqmx>20]<-"]20-40]"
	data$cl_minqmx[data$minqmx>40]<-"]40-60]"
	data$cl_minqmx[data$minqmx>60]<-"]60-80]"
	data$cl_minqmx[data$minqmx>80]<-"]80-100]"
	data$cl_minqmx[data$minqmx>100]<-"]100-200]"
	data$cl_minqmx[data$minqmx>200]<-">200"
	data$cl_minqmx <- ordered(data$cl_minqmx, levels=c("[0-20]","]20-40]",
					"]40-60]","]60-80]","]80-100]","]100-200]",">200"))
	return(data)
}

analyse_cl_relativedistance<-function(data){
	data$cl_relativedistance<-rep(1,dim(data)[1])
	data$cl_relativedistance[data$relative_distance<=0.2]<-"[0-20]"
	data$cl_relativedistance[data$relative_distance>0.2]<-"]20-40]"
	data$cl_relativedistance[data$relative_distance>0.4]<-"]40-60]"
	data$cl_relativedistance[data$relative_distance>0.6]<-"]60-80]"
	data$cl_relativedistance[data$relative_distance>0.8]<-"]80-100]"
	data$cl_relativedistance <- ordered(data$cl_relativedistance, levels=c("[0-20]","]20-40]","]40-60]","]60-80]","]80-100]"))
	return(data)
}

analyse_cl_riverareakm<-function(data){
	data$cl_riverareakm<-rep(1,dim(data)[1])
	data$cl_riverareakm[data$riverareakm<=0.002]<-"[0-0.002]"
	data$cl_riverareakm[data$riverareakm>2000]<-"]0.002-0.004]"
	data$cl_riverareakm[data$riverareakm>4000]<-"]0.004-0.006]"
	data$cl_riverareakm[data$riverareakm>6000]<-"]0.006-0.008]"
	data$cl_riverareakm[data$riverareakm>8000]<-"]0.008-0.01]"
	data$cl_riverareakm[data$riverareakm>10000]<-">0.01"
	data$cl_riverareakm <- ordered(data$cl_riverareakm, levels=c("[0-0.002]","]0.002-0.004]","]0.004-0.006]","]0.006-0.008]","]0.0080-0.01]",">0.01"))
	return(data)
}

analyse_cl_upcatcharea<-function(data){
	data$cl_upcatcharea<-rep(1,dim(data)[1])
	data$cl_upcatcharea[data$up_catchment_area<=5*10^6]<-"[0-5*10^6]"
	data$cl_upcatcharea[data$up_catchment_area>5*10^6]<-"]5*10^6-10^7]"
	data$cl_upcatcharea[data$up_catchment_area>1*10^7]<-"]10^7-4*10^7]"
	data$cl_upcatcharea[data$up_catchment_area>4*10^7]<-">4*10^7"
	data$cl_upcatcharea <- ordered(data$cl_upcatcharea, levels=c("[0-5*10^6]","]5*10^6-10^7]","]10^7-4*10^7]",">4*10^7"))
	return(data)
}

rht<-analyse_cl_dsea(rht)
rht<-analyse_cl_dsource(rht)
rht<-analyse_cl_punimpact(rht)
rht<-analyse_cl_pupnoimpact(rht)
rht<-analyse_cl_purban(rht)
rht<-analyse_cl_pupurban(rht)
rht<-analyse_cl_pagricultural(rht)
rht<-analyse_cl_pupagricultural(rht)
rht<-analyse_cl_elevmean(rht)
rht<-analyse_cl_tjuilmoy(rht)
rht<-analyse_cl_tjanmoy(rht)
rht<-analyse_cl_csnbdams(rht)
rht<-analyse_cl_relativedistance(rht)
rht<-analyse_cl_slope(rht)
rht<-analyse_cl_module(rht)
rht<-analyse_cl_minqmx(rht)
rht<-analyse_cl_riverareakm(rht)
rht<-analyse_cl_upcatcharea(rht)



#Comparaison ERS -RHT

for(i in c(129,141:155)){
	x11();
	boxplot(rht$surf_bv~rht[,i],las=2)
	boxplot(rht$surf_bv[rht$ersdata==2]~rht[,i][rht$ersdata==2],add=TRUE,col="red",las=2)
}


#Suivant la surface en eau
for(i in c(129,141:155)){
	x11(); 
	nf<-layout(matrix(c(1,1,2,2), 2, 2, byrow=TRUE))
	all<-c(tapply(rht$riverareakm,rht[,i],sum)/sum(rht$riverareakm)*100,
			tapply(rht$riverareakm,list(rht$ersdata,rht[,i]),sum)[2,]/sum(rht$riverareakm[rht$ersdata==2])*100)
	all<-all[!is.na(all)]
	par(mar=c(4.6,2.5,3.1,0.5))
	barplot(tapply(rht$riverareakm,rht[,i],sum)/sum(rht$riverareakm)*100,ylim=c(0,max(all)),las=2,col="grey",main=names(rht)[i])
	legend("topleft",c("rht","ers"),col=c("grey","red"),bty="n",box.lty=1,fill=c("grey","red"))
	par(mar=c(6,2.5,1.5,0.5))
	barplot(tapply(rht$riverareakm,list(rht$ersdata,rht[,i]),sum)[2,]/sum(rht$riverareakm[rht$ersdata==2])*100,ylim=c(0,max(all)),las=2,col="red")
}

#Test de Chiq2
T1<-as.data.frame(list((tapply(rht$riverareakm,rht[,i],sum)/sum(rht$riverareakm)*100),
(tapply(rht$riverareakm,list(rht$ersdata,rht[,i]),sum)[2,])/sum(rht$riverareakm[rht$ersdata==2])*100))
colnames(T1)<-c("RHT","ERS")
chisq.test(T1,correct=T)
fisher.test(T1)
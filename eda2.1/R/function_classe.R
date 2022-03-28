# Function to create class from each variable
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Celine Jouanin
###############################################################################


analyse_cl_dsea<-function(data){
	data$cl_dsea<-rep(1,dim(data)[1])
	data$cl_dsea[data$distance_sea<=25]<-"]0-25]"
	data$cl_dsea[data$distance_sea>25]<-"]25-50]"
	data$cl_dsea[data$distance_sea>50]<-"]50-75]"
	data$cl_dsea[data$distance_sea>75]<-"]75-100]"
	data$cl_dsea[data$distance_sea>100]<-"]100-125]"
	data$cl_dsea[data$distance_sea>125]<-"]125-150]"
	data$cl_dsea[data$distance_sea>150]<-"]150-175]"
	data$cl_dsea[data$distance_sea>175]<-"]175-200]"
	data$cl_dsea[data$distance_sea>200]<-"]200-225]"
	data$cl_dsea[data$distance_sea>225]<-"]225-250]"
	data$cl_dsea[data$distance_sea>250]<-"]250-275]"
	data$cl_dsea[data$distance_sea>275]<-"]275-300]"
	data$cl_dsea[data$distance_sea>300]<-"]300-325]"
	data$cl_dsea[data$distance_sea>325]<-"]325-350]"
	data$cl_dsea[data$distance_sea>350]<-"]350-375]"
	data$cl_dsea[data$distance_sea>375]<-"]375-400]"
	data$cl_dsea[data$distance_sea>400]<-"]400-425]"
	data$cl_dsea[data$distance_sea>425]<-"]425-450]"
	data$cl_dsea[data$distance_sea>450]<-"]450-475]"
	data$cl_dsea[data$distance_sea>475]<-"]475-500]"
	data$cl_dsea[data$distance_sea>500]<-">500"
	#data$cl_dsea[data$distance_sea==0]<-"0"
	data$cl_dsea <- ordered(data$cl_dsea, levels=c("]0-25]","]25-50]","]50-75]","]75-100]","]100-125]","]125-150]","]150-175]","]175-200]","]200-225]","]225-250]","]250-275]","]275-300]","]300-325]","]325-350]","]350-375]","]375-400]","]400-425]","]425-450]","]450-475]","]475-500]",">500"))
	return(data)
}


analyse_cl_dsource<-function(data){
	data$cl_dsource<-rep(1,dim(data)[1])
	data$cl_dsource[data$distance_source<=25]<-"]0-25]"
	data$cl_dsource[data$distance_source>25]<-"]25-50]"
	data$cl_dsource[data$distance_source>50]<-"]50-75]"
	data$cl_dsource[data$distance_source>75]<-"]75-100]"
	data$cl_dsource[data$distance_source>100]<-"]100-125]"
	data$cl_dsource[data$distance_source>125]<-"]125-150]"
	data$cl_dsource[data$distance_source>150]<-"]150-175]"
	data$cl_dsource[data$distance_source>175]<-"]175-200]"
	data$cl_dsource[data$distance_source>200]<-"]200-225]"
	data$cl_dsource[data$distance_source>225]<-"]225-250]"
	data$cl_dsource[data$distance_source>250]<-"]250-275]"
	data$cl_dsource[data$distance_source>275]<-"]275-300]"
	data$cl_dsource[data$distance_source>300]<-"]300-325]"
	data$cl_dsource[data$distance_source>325]<-"]325-350]"
	data$cl_dsource[data$distance_source>350]<-"]350-375]"
	data$cl_dsource[data$distance_source>375]<-"]375-400]"
	data$cl_dsource[data$distance_source>400]<-"]400-425]"
	data$cl_dsource[data$distance_source>425]<-"]425-450]"
	data$cl_dsource[data$distance_source>450]<-"]450-475]"
	data$cl_dsource[data$distance_source>475]<-"]475-500]"
	data$cl_dsource[data$distance_source>500]<-">500"
	#data$cl_dsource[data$distance_source==0]<-"0"
	data$cl_dsource <- ordered(data$cl_dsource, levels=c("]0-25]","]25-50]","]50-75]","]75-100]","]100-125]","]125-150]","]150-175]","]175-200]","]200-225]","]225-250]","]250-275]","]275-300]","]300-325]","]325-350]","]350-375]","]375-400]","]400-425]","]425-450]","]450-475]","]475-500]",">500"))
	return(data)
}


analyse_cl_purban<-function(data){
	data$cl_purban<-rep(1,dim(data)[1])
	data$cl_purban[data$p_urban<=0.1]<-"]0-10]"
	data$cl_purban[data$p_urban>0.1]<-"]10-20]"
	data$cl_purban[data$p_urban>0.2]<-"]20-30]"
	data$cl_purban[data$p_urban>0.3]<-"]30-40]"
	data$cl_purban[data$p_urban>0.4]<-"]40-50]"
	data$cl_purban[data$p_urban>0.5]<-"]50-60]"
	data$cl_purban[data$p_urban>0.6]<-"]60-70]"
	data$cl_purban[data$p_urban>0.7]<-"]70-80]"
	data$cl_purban[data$p_urban>0.8]<-"]80-90]"
	data$cl_purban[data$p_urban>0.9]<-"]90-100]"
	data$cl_purban[data$p_urban==0]<-"0"
	data$cl_purban <- ordered(data$cl_purban, levels=c("0","]0-10]","]10-20]","]20-30]","]30-40]","]40-50]","]50-60]","]60-70]","]70-80]","]80-90]","]90-100]"))
	return(data)
}

analyse_cl_pupurban<-function(data){
	data$cl_pupurban<-rep(1,dim(data)[1])
	data$cl_pupurban[data$p_up_urban<=0.1]<-"]0-10]"
	data$cl_pupurban[data$p_up_urban>0.1]<-"]10-20]"
	data$cl_pupurban[data$p_up_urban>0.2]<-"]20-30]"
	data$cl_pupurban[data$p_up_urban>0.3]<-"]30-40]"
	data$cl_pupurban[data$p_up_urban>0.4]<-"]40-50]"
	data$cl_pupurban[data$p_up_urban>0.5]<-"]50-60]"
	data$cl_pupurban[data$p_up_urban>0.6]<-"]60-70]"
	data$cl_pupurban[data$p_up_urban>0.7]<-"]70-80]"
	data$cl_pupurban[data$p_up_urban>0.8]<-"]80-90]"
	data$cl_pupurban[data$p_up_urban>0.9]<-"]90-100]"
	data$cl_pupurban[data$p_up_urban==0]<-"0"
	data$cl_purban <- ordered(data$cl_purban, levels=c("0","]0-10]","]10-20]","]20-30]","]30-40]","]40-50]","]50-60]","]60-70]","]70-80]","]80-90]","]90-100]"))
	return(data)
}


analyse_cl_pagricultural<-function(data){
	data$cl_pagricultural<-rep(1,dim(data)[1])
	data$cl_pagricultural[data$p_agricultural<=0.1]<-"]0-10]"
	data$cl_pagricultural[data$p_agricultural>0.1]<-"]10-20]"
	data$cl_pagricultural[data$p_agricultural>0.2]<-"]20-30]"
	data$cl_pagricultural[data$p_agricultural>0.3]<-"]30-40]"
	data$cl_pagricultural[data$p_agricultural>0.4]<-"]40-50]"
	data$cl_pagricultural[data$p_agricultural>0.5]<-"]50-60]"
	data$cl_pagricultural[data$p_agricultural>0.6]<-"]60-70]"
	data$cl_pagricultural[data$p_agricultural>0.7]<-"]70-80]"
	data$cl_pagricultural[data$p_agricultural>0.8]<-"]80-90]"
	data$cl_pagricultural[data$p_agricultural>0.9]<-"]90-100]"
	data$cl_pagricultural[data$p_agricultural==0]<-"0"
	data$cl_pagricultural <- ordered(data$cl_pagricultural, levels=c("0","]0-10]","]10-20]","]20-30]","]30-40]","]40-50]","]50-60]","]60-70]","]70-80]","]80-90]","]90-100]"))
	return(data)
}


analyse_cl_pupnoimpact<-function(data){
	data$cl_pupnoimpact<-rep(1,dim(data)[1])
	data$cl_pupnoimpact[data$p_up_no_impact<=0.1]<-"]0-10]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.1]<-"]10-20]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.2]<-"]20-30]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.3]<-"]30-40]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.4]<-"]40-50]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.5]<-"]50-60]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.6]<-"]60-70]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.7]<-"]70-80]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.8]<-"]80-90]"
	data$cl_pupnoimpact[data$p_up_no_impact>0.9]<-"]90-100]"
	data$cl_pupnoimpact[data$p_agricultural==0]<-"0"
	data$cl_pupnoimpact <- ordered(data$cl_pupnoimpact, levels=c("0","]0-10]","]10-20]","]20-30]","]30-40]","]40-50]","]50-60]","]60-70]","]70-80]","]80-90]","]90-100]"))
	return(data)
}

analyse_cl_elevmean<-function(data){
	data$cl_elevmean<-rep(1,dim(data)[1])
	data$cl_elevmean[data$elev_mean<0]<-"<=0"
	data$cl_elevmean[data$elev_mean>0]<-"]0-20]"
	data$cl_elevmean[data$elev_mean>20]<-"]20-40]"
	data$cl_elevmean[data$elev_mean>40]<-"]40-60]"
	data$cl_elevmean[data$elev_mean>60]<-"]60-80]"
	data$cl_elevmean[data$elev_mean>80]<-"]80-100]"
	data$cl_elevmean[data$elev_mean>100]<-"]100-150]"
	data$cl_elevmean[data$elev_mean>150]<-"]150-200]"
	data$cl_elevmean[data$elev_mean>200]<-"]200-250]"
	data$cl_elevmean[data$elev_mean>250]<-"]250-300]"
	data$cl_elevmean[data$elev_mean>300]<-"]300-350]"
	data$cl_elevmean[data$elev_mean>350]<-"]350-400]"
	data$cl_elevmean[data$elev_mean>400]<-"]400-450]"
	data$cl_elevmean[data$elev_mean>450]<-"]450-500]"
	data$cl_elevmean[data$elev_mean>500]<-"]500-550]"
	data$cl_elevmean[data$elev_mean>550]<-"]550-600]"
	data$cl_elevmean[data$elev_mean>600]<-"]600-650]"
	data$cl_elevmean[data$elev_mean>650]<-"]650-700]"
	data$cl_elevmean[data$elev_mean>700]<-"]700-750]"
	data$cl_elevmean[data$elev_mean>750]<-"]750-800]"
	data$cl_elevmean[data$elev_mean>800]<-"]800-850]"
	data$cl_elevmean[data$elev_mean>850]<-"]850-900]"
	data$cl_elevmean[data$elev_mean>900]<-"]900-950]"
	data$cl_elevmean[data$elev_mean>950]<-"]950-1000]"
	data$cl_elevmean[data$elev_mean>1000]<-">1000"
	#data$cl_elevmean[data$elev_mean==0]<-"0"
	data$cl_elevmean <- ordered(data$cl_elevmean, levels=c("<=0","]0-20]","]20-40]","]40-60]","]60-80]",
					"]80-100]","]100-150]","]150-200]","]200-250]","]250-300]","]300-350]","]350-400]","]400-450]","]450-500]","]500-550]",
					"]550-600]","]600-650]","]650-700]","]700-750]","]750-800]","]800-850]","]850-900]","]900-950]","]950-1000]",">1000"))
	return(data)
}

analyse_cl_csnbdams<-function(data){
	data$cl_csnbdams<-rep(0,dim(data)[1])
	data$cl_csnbdams[data$cs_nbdams<=10]<-"]0-10]"
	data$cl_csnbdams[data$cs_nbdams>10]<-"]10-20]"
	data$cl_csnbdams[data$cs_nbdams>20]<-"]20-30]"
	data$cl_csnbdams[data$cs_nbdams>30]<-"]30-40]"
	data$cl_csnbdams[data$cs_nbdams>40]<-"]40-50]"
	data$cl_csnbdams[data$cs_nbdams>50]<-"]50-60]"
	data$cl_csnbdams[data$cs_nbdams>60]<-"]60-70]"
	data$cl_csnbdams[data$cs_nbdams>70]<-"]70-80]"
	data$cl_csnbdams[data$cs_nbdams>80]<-"]80-90]"
	data$cl_csnbdams[data$cs_nbdams>90]<-"]90-100]"
	data$cl_csnbdams[data$cs_nbdams>100]<-"]100-150]"
	data$cl_csnbdams[data$cs_nbdams>150]<-"]150-200]"
	data$cl_csnbdams[data$cs_nbdams>200]<-"]200-270]"
	data$cl_csnbdams[data$cs_nbdams==0]<-"0"
	data$cl_csnbdams <- ordered(data$cl_csnbdams, levels=c("0","]0-10]","]10-20]","]20-30]","]30-40]",
					"]40-50]","]50-60]","]60-70]","]70-80]","]80-90]","]90-100]","]100-150]","]150-200]",
					"]200-270]"))
	return(data)
}

analyse_cl_tjuilmoy<-function(data){
	data$cl_tjuilmoy<-rep(0,dim(data)[1])
	data$cl_tjuilmoy[data$tjuil_moy<=12]<-"]0-12]"
	data$cl_tjuilmoy[data$tjuil_moy>12]<-"]12-13]"
	data$cl_tjuilmoy[data$tjuil_moy>13]<-"]13-14]"
	data$cl_tjuilmoy[data$tjuil_moy>14]<-"]14-15]"
	data$cl_tjuilmoy[data$tjuil_moy>15]<-"]15-16]"
	data$cl_tjuilmoy[data$tjuil_moy>16]<-"]16-17]"
	data$cl_tjuilmoy[data$tjuil_moy>17]<-"]17-18]"
	data$cl_tjuilmoy[data$tjuil_moy>18]<-"]18-19]"
	data$cl_tjuilmoy[data$tjuil_moy>19]<-"]19-20]"
	data$cl_tjuilmoy[data$tjuil_moy>20]<-"]20-21]"
	data$cl_tjuilmoy[data$tjuil_moy>21]<-"]21-22]"
	data$cl_tjuilmoy[data$tjuil_moy>22]<-"]22-23]"
	data$cl_tjuilmoy[data$tjuil_moy>23]<-"]23-26]"
	data$cl_tjuilmoy <- ordered(data$cl_tjuilmoy, levels=c("]0-12]","]12-13]","]13-14]","]14-15]",
					"]15-16]","]16-17]","]17-18]","]18-19]","]19-20]","]20-21]","]21-22]","]22-23]","]23-26]"))
	return(data)
}

rht<-analyse_cl_dsea(rht)
rht<-analyse_cl_dsource(rht)
rht<-analyse_cl_pupnoimpact(rht)
rht<-analyse_cl_purban(rht)
rht<-analyse_cl_pagricultural(rht)
rht<-analyse_cl_elevmean(rht)
rht<-analyse_cl_tjuilmoy(rht)
rht<-analyse_cl_csnbdams(rht)

#width<-	width<-tapply(rht$cl_dsea,rht$cl_dsea,length)
x11();
ggplot(aes(y = mdxmpa, x =cl_dsea), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Densité (ind/100m²) - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")

x11();
ggplot(aes(y = mdxmpa, x =cl_dsource), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Densité (ind/100m²) - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = mdxmpa, x =cl_elevmean), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Densité (ind/100m²) - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = mdxmpa, x =cl_csnbdams), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Densité (ind/100m²) - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = mdxmpa, x =cl_purban), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Densité (ind/100m²) - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = mdxmpa, x =cl_pupnoimpact), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Densité (ind/100m²) - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = mdxmpa, x =cl_pagricultural), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Densité (ind/100m²) - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = mdxmpa, x =cl_tjuilmoy), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Densité (ind/100m²) - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
rht$uga<-ordered(rht$uga,levels=c("Artois-Picardie","Meuse","Rhin","Seine-Normandie","Bretagne","Loire","Adour","Garonne","Rhone-Mediterranee","Corse"))
ggplot(aes(y = mdxmpa, x =uga), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Densité (ind/100m²) - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="point",col="red")
#ABONDANCE
x11();
ggplot(aes(y = abondance, x =cl_dsea), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Abondance - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = abondance, x =cl_dsource), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Abondance - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = abondance, x =cl_elevmean), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Abondance - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = abondance, x =cl_csnbdams), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Abondance - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = abondance, x =cl_purban), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Abondance - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = abondance, x =cl_pupnoimpact), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Abondance - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = abondance, x =cl_pagricultural), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Abondance - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = abondance, x =cl_tjuilmoy), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Abondance - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="line", aes(group=1),col="red")  + 
		stat_summary(fun.y=mean, geom="point",col="red")
x11();
ggplot(aes(y = mdxmpa, x =cl_dsea), data = rht) + geom_boxplot()+ scale_y_log10() +opts(axis.text.x = theme_text(angle=90))

x11();
ggplot(aes(y = abondance, x =uga), data = rht) + geom_boxplot()+opts(	axis.text.x = theme_text(angle = 90,hjust=1))+
		xlab("")+
		ylab(iconv("Abondance - Modèle delta-gamma","UTF8"))+
		stat_summary(fun.y=mean, geom="point",col="red")


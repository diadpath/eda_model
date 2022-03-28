# Response curves for the delta-gamma model for Western river basin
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
p3<-funresponsecurve(var="slope_mean")
p4<-funresponsecurve(var="rain_mean")
p5<-funresponsecurve(var="distance_source")
p6<-funresponsecurve(var="distance_sea")
p7<-funresponsecurve(var="alt_gradie")
p8<-funresponsecurve(var="p_up_agricultural",preprint=TRUE)
p9<-funresponsecurve(var="relative_distance")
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
x11();print(p9)
# RESTART R
#########################################################################################################



# the default below must correspond to c(model_var,add_model_var)
default_model_var<-apply(ccm[,model_var],2,median)
default_model_var["distance_sea"]<-0
default_model_var["slope_mean"]<-mean(ccm$slope_mean)
default_model_var["relative_distance"]<-0
default_model_var["p_up_agricultural"]<-0
default_model_var["p_up_no_impact"]<-1
default_add_model_var<-c("annee"=2008,"month"=6)
datdef<-data.frame(nam=names(default_model_var),val=round(default_model_var,2))
dat<-paste("predictions for :\n month=6 \n",paste(paste(datdef$nam,"=",datdef$val),collapse="\n"))

#..........
# year
tapply(ccm$annee,ccm$annee,function(X) length(X))
don1<-funpredmodele(data=ccm,
		var="annee",
		model_var,
		add_model_var,
		niveautest=min(ccm$annee):max(ccm$annee),
		default_model_var,
		default_add_model_var,
		newvar1="mdxmpa", # new name for the combined prediction
		newvar2="year", # name for the year variable
		mpa,
		md
)

don1[,"year"]=as.factor(don1[,"year"])
don1[,"label"]<-NA
# for the label
don2<-don1[1,]
don2[1,1]<-1.8
don2[1,2]<-min(ccm$annee)+5
don2[1,"label"]<-dat
x11();
old_theme <- theme_update(
		axis.text.x = theme_text(angle=90,hjust=1,col="grey10"),
		axis.text.y = theme_text(col="grey10",hjust=1)
)
p<-ggplot(don1,aes(y=mdxmpa,x=year))+ylab("densities model delta-gamma")
p<-p+geom_text(aes(y=mdxmpa,x=year,label=label),size=4,col="grey10",hjust=0,data=don2)
print(p + geom_point() +geom_line(aes(group=1)))
theme_set(old_theme)

#..........
# month
table(ccm$month)

don1<-funpredmodele(data=ccm,
		var="month",
		model_var,
		add_model_var,
		niveautest=6:11,
		default_model_var,
		default_add_model_var,
		newvar1="mdxmpa", # new name for the combined prediction
		newvar2="month", # name for the variable chosen
		mpa,
		md
)
don1[,"month"]=as.factor(don1[,"month"])
x11();
old_theme <- theme_update(
		axis.text.x = theme_text(hjust=0.5,vjust=1,col="grey10"),
		axis.text.y = theme_text(col="grey10",hjust=1)
)
p<-ggplot(don1,aes(y=mdxmpa,x=month))+ylab("densities model delta-gamma")
dat<-paste("predictions for :\n year=2008 \n",paste(paste(datdef$nam,"=",datdef$val),collapse="\n"))
don2<-don1[1,]
don2[1,1]<-1.5
don2[1,2]<-7
don2[1,"label"]<-dat
p<-p+geom_text(aes(y=mdxmpa,x=month,label=label),size=4,col="grey10",hjust=0,data=don2)
print(p + geom_point() +geom_line(aes(group=1)))

#..........
# slope_mean
summary(ccm$slope_mean)

don1<-funpredmodele(data=ccm,
		var="slope_mean",
		model_var,
		add_model_var,
		niveautest=round(seq(min(ccm$slope_mean),max(ccm$slope_mean),length.out=25),2),
		default_model_var,
		default_add_model_var,
		newvar1="mdxmpa", # new name for the combined prediction
		newvar2="slope_mean", # name for the variable choosen
		mpa,
		md
)

x11();
old_theme <- theme_update(
		axis.text.x = theme_text(hjust=1,col="grey10",angle=90),
		axis.text.y = theme_text(col="grey10",hjust=1)
)
p<-ggplot(don1,aes(y=mdxmpa,x=slope_mean))+ylab("densities model delta-gamma") +scale_x_continuous() 
dat<-paste("predictions for :\n year=2008 \n month=6 \n",paste(paste(datdef$nam[!datdef$nam=="slope_mean"],"=",datdef$val[!datdef$nam=="slope_mean"]),collapse="\n"))
don2<-don1[1,]
don2[1,1]<-6
don2[1,2]<-round(seq(min(ccm$slope_mean),max(ccm$slope_mean),length.out=25),2)[15]
don2[1,"label"]<-dat
p<-p+geom_text(aes(y=mdxmpa,x=slope_mean,label=label),size=4,col="grey10",hjust=0,data=don2)
print(p + geom_point() +geom_line(aes(group=1))  )

#..........
# relative_distance
summary(ccm$relative_distance)

don1<-funpredmodele(data=ccm,
		var="relative_distance",
		model_var,
		add_model_var,
		niveautest=round(seq(min(ccm$relative_distance),max(ccm$relative_distance),length.out=25),2),
		default_model_var,
		default_add_model_var,
		newvar1="mdxmpa", # new name for the combined prediction
		newvar2="relative_distance", # name for the variable choosen
		mpa,
		md
)
x11();
old_theme <- theme_update(
		axis.text.x = theme_text(hjust=1,col="grey10",angle=90),
		axis.text.y = theme_text(col="grey10",hjust=1)
)
p<-ggplot(don1,aes(y=mdxmpa,x=relative_distance))+ylab("densities model delta-gamma")
dat<-paste("predictions for :\n year=2008 \n month=6 \n",paste(paste(datdef$nam[!datdef$nam=="relative_distance"],"=",datdef$val[!datdef$nam=="relative_distance"]),collapse="\n"))
don2<-don1[1,]
don2[1,1]<-20
don2[1,2]<-round(seq(min(ccm$relative_distance),max(ccm$relative_distance),length.out=25),2)[15]
don2[1,"label"]<-dat
p<-p+geom_text(aes(label=label),size=4,col="grey10",hjust=0,data=don2)
p<-p + geom_point(col="tomato") +geom_line(group=1,col="tomato")+
		geom_rug(data=ccm[,colnames(don2)[-3]]) +
		geom_point(data=ccm[,colnames(don2)[-3]],col="forestgreen")+
		geom_smooth(col="darkgreen",data=ccm[,colnames(don2)[-3]] ) 
print(p)


#..........
# p_up_no_impact
summary(ccm$p_up_no_impact)

don1<-funpredmodele(data=ccm,
		var="p_up_no_impact",
		model_var,
		add_model_var,
		niveautest=round(seq(min(ccm$p_up_no_impact),max(ccm$p_up_no_impact),length.out=25),2),
		default_model_var,
		default_add_model_var,
		newvar1="mdxmpa", # new name for the combined prediction
		newvar2="p_up_no_impact", # name for the variable choosen
		mpa,
		md
)
don1[,"p_up_no_impact"]=as.factor(don1[,"p_up_no_impact"])
x11();
old_theme <- theme_update(
		axis.text.x = theme_text(hjust=1,col="grey10",angle=90),
		axis.text.y = theme_text(col="grey10",hjust=1)
)
p<-ggplot(don1,aes(y=mdxmpa,x=p_up_no_impact))+ylab("densities model delta-gamma")
dat<-paste("predictions for :\n year=2008 \n month=6 \n",paste(paste(datdef$nam[!datdef$nam=="p_up_no_impact"],"=",datdef$val[!datdef$nam=="p_up_no_impact"]),collapse="\n"))
don2<-don1[1,]
don2[1,1]<-45
don2[1,2]<-round(seq(min(ccm$p_up_no_impact),max(ccm$p_up_no_impact),length.out=25),2)[15]
don2[1,"label"]<-dat
p<-p+geom_text(aes(y=mdxmpa,x=p_up_no_impact,label=label),size=4,col="grey10",hjust=0,data=don2)
print(p + geom_point() +geom_line(aes(group=1))  +scale_y_continuous(limits=c(0, 60))) 


#..........
# p_up_no_impact
summary(ccm$p_up_no_impact)

don1<-funpredmodele(data=ccm,
		var="p_up_no_impact",
		model_var,
		add_model_var,
		niveautest=round(seq(min(ccm$p_up_no_impact),max(ccm$p_up_no_impact),length.out=25),2),
		default_model_var,
		default_add_model_var,
		newvar1="mdxmpa", # new name for the combined prediction
		newvar2="p_up_no_impact", # name for the variable choosen
		mpa,
		md
)
don1[,"p_up_no_impact"]=as.factor(don1[,"p_up_no_impact"])
x11();
old_theme <- theme_update(
		axis.text.x = theme_text(hjust=1,col="grey10",angle=90),
		axis.text.y = theme_text(col="grey10",hjust=1)
)
p<-ggplot(don1,aes(y=mdxmpa,x=p_up_no_impact))+ylab("densities model delta-gamma")
dat<-paste("predictions for :\n year=2008 \n month=6 \n",paste(paste(datdef$nam[!datdef$nam=="p_up_no_impact"],"=",datdef$val[!datdef$nam=="p_up_no_impact"]),collapse="\n"))
don2<-don1[1,]
don2[1,1]<-45
don2[1,2]<-round(seq(min(ccm$p_up_no_impact),max(ccm$p_up_no_impact),length.out=25),2)[3]
don2[1,"label"]<-dat
p<-p+geom_text(aes(y=mdxmpa,x=p_up_no_impact,label=label),size=4,col="grey10",hjust=0,data=don2)
print(p + geom_point() +geom_line(aes(group=1))  +scale_y_continuous(limits=c(0, 60))) 



#..........
# relative_distance
summary(ccm$relative_distance)

don1<-funpredmodele(data=ccm,
		var="relative_distance",
		model_var,
		add_model_var,
		niveautest=round(seq(min(ccm$relative_distance),max(ccm$relative_distance),length.out=25),2),
		default_model_var,
		default_add_model_var,
		newvar1="mdxmpa", # new name for the combined prediction
		newvar2="relative_distance", # name for the variable choosen
		mpa,
		md
)
don1[,"relative_distance"]=as.factor(don1[,"relative_distance"])
x11();
old_theme <- theme_update(
		axis.text.x = theme_text(hjust=1,col="grey10",angle=90),
		axis.text.y = theme_text(col="grey10",hjust=1)
)
p<-ggplot(don1,aes(y=mdxmpa,x=relative_distance))+ylab("densities model delta-gamma")
dat<-paste("predictions for :\n year=2008 \n month=6 \n",paste(paste(datdef$nam[!datdef$nam=="relative_distance"],"=",datdef$val[!datdef$nam=="relative_distance"]),collapse="\n"))
don2<-don1[1,]
don2[1,1]<-45
don2[1,2]<-round(seq(min(ccm$relative_distance),max(ccm$relative_distance),length.out=25),2)[17]
don2[1,"label"]<-dat
p<-p+geom_text(aes(y=mdxmpa,x=relative_distance,label=label),size=4,col="grey10",hjust=0,data=don2)
print(p + geom_point() +geom_line(aes(group=1))  +scale_y_continuous(limits=c(0, 60))) 



#..........
# p_up_agricultural
summary(ccm$p_up_agricultural)

don1<-funpredmodele(data=ccm,
		var="p_up_agricultural",
		model_var,
		add_model_var,
		niveautest=round(seq(min(ccm$p_up_agricultural),max(ccm$p_up_agricultural),length.out=25),2),
		default_model_var,
		default_add_model_var,
		newvar1="mdxmpa", # new name for the combined prediction
		newvar2="p_up_agricultural", # name for the variable choosen
		mpa,
		md
)
don1[,"p_up_agricultural"]=as.factor(don1[,"p_up_agricultural"])
x11();
old_theme <- theme_update(
		axis.text.x = theme_text(hjust=1,col="grey10",angle=90),
		axis.text.y = theme_text(col="grey10",hjust=1)
)
p<-ggplot(don1,aes(y=mdxmpa,x=p_up_agricultural))+ylab("densities model delta-gamma")
dat<-paste("predictions for :\n year=2008 \n month=6 \n",paste(paste(datdef$nam[!datdef$nam=="p_up_agricultural"],"=",datdef$val[!datdef$nam=="p_up_agricultural"]),collapse="\n"))
don2<-don1[1,]
don2[1,1]<-51
don2[1,2]<-round(seq(min(ccm$p_up_agricultural),max(ccm$p_up_agricultural),length.out=25),2)[15]
don2[1,"label"]<-dat
p<-p+geom_text(aes(y=mdxmpa,x=p_up_agricultural,label=label),size=4,col="grey10",hjust=0,data=don2)
print(p + geom_point() +geom_line(aes(group=1))  +scale_y_continuous(limits=c(0, 60))) 


#..........
# p_up_no_impact
summary(ccm$p_up_no_impact)

don1<-funpredmodele(data=ccm,
		var="p_up_no_impact",
		model_var,
		add_model_var,
		niveautest=round(seq(min(ccm$p_up_no_impact),max(ccm$p_up_no_impact),length.out=25),2),
		default_model_var,
		default_add_model_var,
		newvar1="mdxmpa", # new name for the combined prediction
		newvar2="p_up_no_impact", # name for the variable choosen
		mpa,
		md
)
don1[,"p_up_no_impact"]=as.factor(don1[,"p_up_no_impact"])
x11();
old_theme <- theme_update(
		axis.text.x = theme_text(hjust=1,col="grey10",angle=90),
		axis.text.y = theme_text(col="grey10",hjust=1)
)
p<-ggplot(don1,aes(y=mdxmpa,x=p_up_no_impact))+ylab("densities model delta-gamma")
dat<-paste("predictions for :\n year=2008 \n month=6 \n",paste(paste(datdef$nam[!datdef$nam=="p_up_no_impact"],"=",datdef$val[!datdef$nam=="p_up_no_impact"]),collapse="\n"))
don2<-don1[1,]
don2[1,1]<-48
don2[1,2]<-round(seq(min(ccm$p_up_no_impact),max(ccm$p_up_no_impact),length.out=25),2)[15]
don2[1,"label"]<-dat
p<-p+geom_text(aes(y=mdxmpa,x=p_up_no_impact,label=label),size=4,col="grey10",hjust=0,data=don2)
print(p + geom_point() +geom_line(aes(group=1))  +scale_y_continuous(limits=c(0, 60))) 

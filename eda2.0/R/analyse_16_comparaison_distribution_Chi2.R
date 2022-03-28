# Comparing data distribution from ERS and CCM 
# Using graphs, Chi² test and Wilcoxon test 
# Each variables have been classified in several group
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#VarSelected<-select.list(names(ers),multiple=TRUE,title='Select your variable names',graphics=TRUE)

#List of variables (ListVar) used in each EMU
if(secteur%in%c("Brittany","Basque","Crepe","Western","Ireland","Rhone")){
	ListVar<-c("distance_sea","distance_source","relative_distance",
			"elev_mean","slope_mean","temp_mean","rain_mean",
			"riverarea","up_catchment_area","alt_gradie")
}
if(secteur%in%c("Brittany","Basque","Crepe","Western","Ireland","Rhone")){
	ListVarCLC<-c("p_unimpact","p_agricultural","p_up_agricultural","p_up_no_impact","p_urban","p_up_urban")
}
if(secteur%in%c("Brittany","Rhone","Basque","Ireland","Crepe")){
	ListVarDams<-c(ListVar,"cs_nbdams")  #Cumulative number of dams
}
if(secteur%in%"Basque"){
	ListVar<-c(ListVar,"cs_score")    #Cumulative number of score
}
if(secteur%in%"Ireland"){
	ListVarGeo<-c(ListVar,"p_non_calc_surf","p_very_calc_surf","p_mod_calc_surf","pa_calc","pa_dams")  #geology

}
if(secteur%in%"Meuse"){
	# 
	#
	ListVar<-c("distance_sea","distance_source","relative_distance",
			"elev_mean","slope_mean","temp_mean","rain_mean",
			"riverarea","up_catchment_area","alt_gradie","strahler","shree","scheid",
			"p_unimpact","p_agricultural","p_up_agricultural","p_up_no_impact","p_urban","p_up_urban",
			"cs_nbdams")
	         
}

###combining the variables together rather than grouping them as above###
##just copied what laura did for the Meuse
if(secteur%in%"Ireland"){
	ListVar<-c("distance_sea","distance_source","relative_distance",
			"elev_mean","slope_mean","temp_mean","rain_mean",
			"riverarea","up_catchment_area","alt_gradie", 
			"p_unimpact","p_agricultural","p_up_agricultural",
			"p_up_no_impact","p_urban","p_up_urban",
			"cs_nbdams", "p_non_calc_surf","p_very_calc_surf",
			"p_mod_calc_surf","pa_calc","pa_dams")
}

# Function to classify the variables
codage<-function(data,nclass,rdd)
#Function to cut the variable into 4 class with an equal size
{
#Nb of class wanted
	N<-nclass
#Calculating the uper/lower bound
	bornes<-unique(quantile(data, probs = seq(0,1,1/N),include.lowest=T,na.rm = TRUE,names = TRUE))
#Describing the upper/lower bound and numbers corresponding
	Amax<-aggregate(data,list(Nom=cut(data,bornes,include.lowest=T,label=F,right=T)),max)
	Amin<-aggregate(data,list(Nom=cut(data,bornes,include.lowest=T,label=F,right=T)),min)
	Afreq<-as.matrix(summary(as.factor(cut(na.omit(data),bornes, include.lowest=T,label=F,right=T))))
	Bound<-as.matrix(paste("]",paste(round(Amin[,2],rdd),round(Amax[,2],rdd),sep="-"),"]",sep=""))
	limites<-as.data.frame(cbind(Amin[,1],Amin[,2],Amax[,2],Afreq,Bound))
	names(limites)<-c("Class","Mini","Maxi","Effectif","Bound")
#Calculating the number of non available value 
	manques<-length(data)-length(na.omit(data))
#Printing of the bound
	cat(paste("Cutting the variable ",deparse(substitute(data))," - Nb of value non available
							: ", manques, "\n"))
	print(limites)
#Cuting the variable
	varfac<-cut(data,bornes,include.lowest=T,label=F)
#Transformation into factor
	varfac1<-as.factor(varfac)
	varfac<-limites[varfac,5]
}

#Creating the class
ClassVar<-function(data,nclass,rdd){
	ListVar<-ListVar[ListVar%in%colnames(data)]
	#New List of variables (ListClVar) created
	ListClVar<-paste("cl_",ListVar,sep="")
	
	for(i in 1:length(ListVar)){
		print(i)
		print(ListVar[i])
		eval(data[,ListClVar[i]]<-codage(data[,ListVar[i]],nclass=nclass,rdd=rdd))
		
	}
	return(data)
}
ers<-ClassVar(ers,nclass=6,rdd=1) 
ccm<-ClassVar(data=ccm,nclass=6,rdd=1)


if(secteur=="Meuse"){
	ListClVar<-c("cl_distance_sea","cl_distance_source","cl_relative_distance", "cl_elev_mean","cl_slope_mean", "cl_temp_mean"        
			,"cl_rain_mean","cl_up_catchment_area" ,"cl_alt_gradie", "cl_strahler","cl_shree","cl_scheid",           
			"cl_p_unimpact","cl_p_agricultural","cl_p_up_agricultural","cl_p_up_no_impact", "cl_p_urban","cl_p_up_urban",      
			"cl_cs_nbdams") 
}

if(secteur=="Ireland"){
	ListClVar<-c("cl_distance_sea","cl_distance_source","cl_relative_distance",
			"cl_elev_mean","cl_slope_mean","cl_temp_mean","cl_rain_mean",
			"cl_riverarea","cl_up_catchment_area","cl_alt_gradie", 
			"cl_p_unimpact","cl_p_agricultural","cl_p_up_agricultural",
			"cl_p_up_no_impact","cl_p_urban","cl_p_up_urban",
			"cl_cs_nbdams", "cl_p_non_calc_surf","cl_p_very_calc_surf",
			"cl_p_mod_calc_surf","cl_pa_calc","cl_pa_dams") 
}

#ers$Cl_distance_sea[ers$distance_sea>=limites(ccm$distance_sea)[2,4]]<-4
#ers$Cl_distance_sea[ers$distance_sea<limites(ccm$distance_sea)[2,4]]<-3
#ers$Cl_distance_sea[ers$distance_sea<limites(ccm$distance_sea)[2,3]]<-2
#ers$Cl_distance_sea[ers$distance_sea<limites(ccm$distance_sea)[2,2]]<-1
#
#ers$Cl_dams[ers$cs_nbdams>=limites(ccm$cs_nbdams)[2,4]]<-4
#ers$Cl_dams[ers$cs_nbdams<limites(ccm$cs_nbdams)[2,4]]<-3
#ers$Cl_dams[ers$cs_nbdams<limites(ccm$cs_nbdams)[2,3]]<-2
#ers$Cl_dams[ers$cs_nbdams<limites(ccm$cs_nbdams)[2,2]]<-1
#
#ers$Cl_elev_mean[ers$elev_mean>=limites(ccm$elev_mean)[2,4]]<-4
#ers$Cl_elev_mean[ers$elev_mean<limites(ccm$elev_mean)[2,4]]<-3
#ers$Cl_elev_mean[ers$elev_mean<limites(ccm$elev_mean)[2,3]]<-2
#ers$Cl_elev_mean[ers$elev_mean<limites(ccm$elev_mean)[2,2]]<-1
#
#table(ccm$Cl_dams,ccm$Cl_elev_mean)
#table(ers$Cl_dams,ers$Cl_elev_mean)
#
#ccm$Cl_dams_elev<-paste(ccm$Cl_dams,ccm$Cl_elev_mean,sep="_")
#ers$Cl_dams_elev<-paste(ers$Cl_dams,ers$Cl_elev_mean,sep="_")
#
#chisq.test(table(ccm$Cl_dams_elev),table(ers$Cl_dams_elev))
#
#chisq.test(table(ccm$Cl_distance_sea,ccm$Cl_dams,ccm$Cl_elev_mean),
#table(ers$Cl_distance_sea,ers$Cl_dams,ers$Cl_elev_mean))


#Chi² Test 
#Suivant la surface en eau
for(i in c(ListClVar)){
	x11(); 
	nf<-layout(matrix(c(1,1,2,2), 2, 2, byrow=TRUE))
	all<-c(tapply(ccm$riverareakm,ccm[,i],sum)/sum(ccm$riverareakm)*100,
			(tapply(ccm$riverareakm,list(ccm$ersdata,ccm[,i]),sum)[2,]/sum(ccm$riverareakm[ccm$ersdata==2])*100))
	all<-all[!is.na(all)]
	par(mar=c(4.6,2.5,3.1,0.5))
	barplot(tapply(ccm$riverareakm,ccm[,i],sum)/sum(ccm$riverareakm)*100,ylim=c(0,max(all)),las=2,col="grey",main=i,cex.names=1)
	legend("topleft",c("ccm","ers"),col=c("grey","red"),bty="n",box.lty=1,fill=c("grey","red"))
	par(mar=c(6.2,2.5,1.5,0.5))
	ERS1<-tapply(ccm$riverareakm,list(ccm$ersdata,ccm[,i]),sum)[2,]/sum(ccm$riverareakm[ccm$ersdata==2])*100
	barplot(ERS1,ylim=c(0,max(all)),las=2,col="red",cex.names=1)
	dev.off()
}
#Chi² test et Fisher test
ListClVarChi<-ListClVar
if (exists("T2")) rm(T2)
n.rgroup<-vector()
for(i in c(ListClVar)){
	CCM1<-tapply(ccm$riverareakm,ccm[,i],sum)/sum(ccm$riverareakm)*100
	ERS1<-tapply(ccm$riverareakm,list(ccm$ersdata,ccm[,i]),sum)[2,]/sum(ccm$riverareakm[ccm$ersdata==2])*100
	T1<-as.data.frame(list(CCM1,ERS1))
	colnames(T1)<-c("CCM","ERS")
	if (!exists("T2")) T2<-T1 else T2<-rbind(T2,T1)
	n.rgroup[i]<-nrow(T1)
	ListClVarChi[ListClVarChi==i]<-str_c(i," p= ",signif(chisq.test(T1,correct=T)$p.value,3))
	print(i)
	print(chisq.test(T1,correct=T))
#	if(min(T1)<5){
#		print(fisher.test(T1))
#	}
#	T1m<-as.matrix(T1)
#	prop.test(T1m)
}
T2<-round(T2,1)
T2$Class<-rownames(T2)
T2<-T2[,c(3,1,2)]

colnames(T2)<-c(
		"Class",
		"CCM $\\sum(S_j)/\\sum(S)$",
		"ERS$\\sum(S_j)/\\sum(S)$"
)
# require(Hmisc)
o<-latex(T2,title=str_c("table_chi_square"),
		rowname="",
		rowlabel="",
		where="ht",
		col.just=strsplit("l l l", " ")[[1]],
		rgroup=ListClVarChi,
		n.rgroup=n.rgroup,
# cellTexCmds=form.mat,
		label="table_chi_square",
# longtable=TRUE,
		caption="Comparison of the percentage of wetted area per discrete class created for the tested variable, for two datasets : the ers and the ccm",
		caption.lot=str_c("blabla"),
		file=str_c(ddatawd,"/table_chi_square.tex"))
##Wilcoxon Test - Distribution
#for(i in c(ListClVar)){
#	print(i)
#	print(wilcox.test(ccm[,i],ers[,i],paired=F))
#	x11();boxplot(ccm[,i],ers[,i])
}


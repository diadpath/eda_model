# functions used ind EDACCM\prediction_1_dbeel.R
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand and Céline Jouanin
###############################################################################

fn_pred.set<-function(mod,
		data=rht
		){
	#browser()
	the_terms<-labels(terms(mod))
	the_terms<-gsub(pattern="s[(]",replacement="",x=the_terms)
	the_terms<-gsub(pattern="[)]",replacement="",x=the_terms)
	the_terms<-gsub(pattern=" ",replacement="",x=the_terms)
	the_terms<-gsub(pattern="[,][[:digit:]]",replacement="",x=the_terms)
	the_terms<-gsub(pattern="as.factor[(]",replacement="",x=the_terms)  #pour le cas des modèles avec intéraction UGA
	the_terms<-unlist(strsplit(the_terms,":"))
	the_terms<-unique(the_terms)
	
	if (!all(the_terms%in%colnames(data))) stop(str_c("manque ",the_terms[!the_terms%in%colnames(data)]), " dans le tableau de données source")
	pred.set<-data[,the_terms]	
	return(list("pred.set"=pred.set,"the_terms"=the_terms))
}

# this functions provides a summary for density model
gamcheck<-function(density_model){
	print(form_md)
	print(summary(density_model))
	x11();
	bmp(filename=paste(datawd,"/dataEDArht/graphiques/Response_curve_MD_",secteur,".bmp",sep=""),width=600,height=600)
	par(mfrow=c(2,min(4,round(length(labels(terms(density_model)))/2))));plot.gam(density_model,se=T,ask=FALSE)
	dev.off()
	x11();par(mfrow=c(2,min(4,round(length(labels(terms(density_model)))/2))));plot(density_model,residuals=T)
	#x11();test_distribution(density_model,graph=1)
	#x11();test_distribution(density_model,graph=2)
	
	#QQplot or histogram of the residuals for normality
	jpeg(filename=paste(datawd,"/dataEDArht/graphiques/Histogramme_residus_MD_",secteur,".jpeg",sep=""), width = 480, height = 480,quality=100)
	hist(residuals(density_model))
	dev.off()
	#Residuals versus fitted values to verify homogeneity
	
	x11();plot(fitted(density_model),residuals(density_model))
	
	x11();plot(density_model$y,residuals(density_model))
	x11();plot(density_model$data$d,density_model$data$d-fitted(density_model))
	#Spearman correlation between fitted and observed values
	print(cor.test(density_model$data$d,fitted(density_model),method="spearman",exact=FALSE))	
	print(cor.test(density_model$data$d,density_model$data$d-fitted(density_model),method="spearman",exact=FALSE))
	
	jpeg(filename=paste(datawd,"/dataEDArht/graphiques/Fitted_Density_MD_",secteur,".jpeg",sep=""), width = 480, height = 480,quality=100)
	mdlm<-lm(density_model$data$d~fitted(density_model))
	mdlm2<-lm(fitted(density_model)~density_model$data$d)
	plot(density_model$data$d~fitted(density_model),xlab=expression(paste("Predicted",hat(Y))),ylab="Observed Y")
	points(predict(mdlm)~fitted(density_model),type="l",col="red")
	dev.off()
	#AIC
	
	#Pourcentage de déviance
	df=density_model$df.residual
	#DévianceExpliquée=1-DévianceRésiduelle/DévianceNulle
	#Le degré de concordance entre les observations et les valeurs ajustées par le modèle (Pearce & Ferrier 2000) est mesuré
	#Plus un modèle explique convenablement les variations de la réponse et plus la proportion de déviance expliquée est proche de 1.
	pdev=1-(deviance(density_model)/density_model$null.deviance)
	print(c("percentage deviance explained",round(pdev,2)))
}

# this functions provides a summary for presence absence model
gamcheck2<-function(mod,threshold=0.5){
	x11();
	bmp(filename=paste(datawd,"/dataEDArht/graphiques/Response_curve_MPA_",secteur,".bmp",sep=""), width = 600, height = 600)
	par(mfrow=c(2,min(4,round(length(labels(terms(mod)))/2))))
	plot.gam(mod,se=T)
	dev.off()
	x11();par(mfrow=c(3,min(4,round(length(labels(terms(mod)))/2))))
	plot(mod,residuals=T)
	#x11();test_distribution(mod,graph=1)
	#x11();test_distribution(mod,graph=2)
	
	#QQplot or histogram of the residuals for normality
	jpeg(filename=paste(datawd,"/dataEDArht/graphiques/Histogramme_residus_MPA_",secteur,".jpeg",sep=""), width = 480, height = 480,quality=100)
	hist(residuals(mod))
	dev.off()
	print(form_mpa)
	print(summary(mod))
	#Residuals versus fitted values to verify homogeneity
	DATA=data.frame(ers[,"op_id"],ers[,"d"]>0,predict(mod,type="response"))
	jpeg(filename=paste(datawd,"/dataEDArht/graphiques/Model_quality_MPA_",secteur,".jpeg",sep=""), width = 480, height = 480,quality=100)
	presence.absence.summary(DATA)
	dev.off()
	presence.absence.accuracy(DATA)
	matrice_confusion=cmx(DATA,threshold)
	cat(str_c("threshold chosen"=threshold))
	cat("matrice confusion \n")
	print(matrice_confusion)
	aic=AIC(mod)
	print(str_c("aic=",round(aic,2),"\n"))
	(pdev=(1-deviance(mod)/mod$null.deviance))
	cat(str_c("percentage deviance =",round(pdev,2)," \n"))
	pbcl=sum(diag(matrice_confusion))/sum(matrice_confusion)# correctement prédits
	print(paste("correctly predicted",round(pbcl,2)))	
	pcp=matrice_confusion[1,1]/sum (matrice_confusion[,1]) # present correctement prédits
	print(paste("present correctly predicted",round(pcp,2)))
	acp=matrice_confusion[2,2]/sum (matrice_confusion[,2]) # absent correctement prédit
	print(paste("absents correctly predicted",round(acp,2)))
	(K=Kappa(matrice_confusion))
	print("kappa=")
	print(K)
}

# this functions provides a summary for lm model
gamchecklm<-function(modlm,mydata){
	summary(modlm)
	print("Model coefficients")
	print(coefficients(modlm))
	print("CIs for model parameters")
	print(confint(modlm,level=0.95))
	fitted(modlm)  #predicted values
	residuals(modlm) #residuals
	print(anova(modlm))
	print("Covariance matrix for model parameters")
	print(vcov(modlm)) 
	print("Regression diagnostics")
	print(influence(modlm)) #regression diagnostics
	layout(matrix(c(1,2,3,4),2,2))
	plot(modlm)
	#K-fold cross validation
	library(DAAG)
	print(cv.lm(df=mydata, modlm, m=3))
}


funpredmodele=function(data=rht, # just to get all the variables right, be transformed in don, a new dataset later
		var="annee", # this is the variable to test
		model_var, # the variables of the model that are in the rht
		add_model_var,	# additional variables not in the rht	
		niveautest=1982:2010, # range of values to test on
		default_model_var=tapply(colMeans(rht[,model_var])),
		default_add_model_var=c("annee"=2008,"month"=6),
		newvar1="pres-abs model x density model", # new name for the combined prediction
		newvar2="year", # name for the year variable
		mpa,
		md){
	stopifnot(all(names(default_model_var)==model_var))
	l=length(niveautest)
	data=data[1:l,model_var] 
	for (i in 1:length(model_var)){
		data[,model_var[i]]<-default_model_var[i]
	}	
	if ("annee"%in% add_model_var) data$annee=default_add_model_var["annee"]  # might be modified later
	if ("month"%in%add_model_var) data$month=as.numeric(default_add_model_var["month"]) # might be modified later
	if ("uga"%in%add_model_var) data$uga=default_add_model_var["uga"] # might be modified later
	data[,var]=niveautest
	data$pred=predict(mpa,newdata=data,type="response")*predict(md,newdata=data,type="response")
	# I want new fancy names
	data=chnames(object=data,                  
			old_variable_name=c(var,"pred"),          
			new_variable_name=c(
					newvar2,
					newvar1
			))
	data=data[,c(newvar1,newvar2)] 
	return(data)
}

# function that produces the response curve. Never print the output otherwise gam model go awry. So just print in the end....
funresponsecurve<-function(
		var,
		niveautest=NULL,
		preprint=FALSE,
		rug=TRUE,
		methodsmooth="auto"
){
	#load(str_c(datawd,"/dataEDArht/predictions/",secteur,"md.Rdata"))
	#load(str_c(datawd,"/dataEDArht/predictions/",secteur,"mpa.Rdata"))
	add_model_var_md<-fn_pred.set(mod=md,data=rht)$full_terms[!fn_pred.set(mod=md,data=rht)$full_terms%in%fn_pred.set(mod=md,data=rht)$the_terms]
	model_var_md<-fn_pred.set(mod=md,data=rht)$the_terms
	add_model_var_mpa<-fn_pred.set(mod=mpa,data=rht)$full_terms[!fn_pred.set(mod=mpa,data=rht)$full_terms%in%fn_pred.set(mod=mpa,data=rht)$the_terms]
	model_var_mpa<-fn_pred.set(mod=mpa,data=rht)$the_terms
	model_var<-unique(c(model_var_md,model_var_mpa))
	add_model_var<-unique(c(add_model_var_md,add_model_var_mpa))
	# the default below must correspond to c(model_var,add_model_var)
	dmv<-apply(rht[,model_var],2,median) # default model variable
	fnsetdefault<-function(var,default,dmv){
		if (var%in%names(dmv)) dmv[var]<-default
		dmv
	}
	# "alt_gradie" mean
	# "slope_mean" mean
	# "temp_mean" mean
	# "rain_mean" mean
	# below all variables are set to default value
	dmv<-fnsetdefault("distance_sea",0,dmv)
	dmv<-fnsetdefault("elev_mean",0,dmv)	
#	dmv<-fnsetdefault("cs_score",0,dmv)
	dmv<-fnsetdefault("cs_nbdams",0,dmv)
#	dmv<-fnsetdefault("nbdams",0,dmv)
#	dmv<-fnsetdefault("cnbdams_dsea",0,dmv)
	dmv<-fnsetdefault("distance_source",max(rht$"distance_source",na.rm=TRUE),dmv)
	#dmv<-fnsetdefault("up_area",max(rht$"up_area",na.rm=TRUE),dmv)
	dmv<-fnsetdefault("relative_distance",0,dmv)
	dmv<-fnsetdefault("p_up_agricultural",0,dmv)
	dmv<-fnsetdefault("p_up_urban",0,dmv)	
	dmv<-fnsetdefault("p_up_no_impact",1,dmv)
	dmv<-fnsetdefault("p_agricultural",0,dmv)
	dmv<-fnsetdefault("p_urban",0,dmv)	
	dmv<-fnsetdefault("p_no_impact",1,dmv)
	damv<-c("annee"=2009,"month"=9) # default_additional_model_variable
	whichdamv<-match(var,names(damv))
	if (! is.na(whichdamv)) {
		damvsub<-damv[-match(var,names(damv))] # this is done for labels later
	} else damvsub<-damv
	
	if (is.null(niveautest) & var%in%names(dmv)) {
		niveautest<-round(seq(min(rht[,var]),max(rht[,var]),length.out=25),2)
	}	else if (is.null(niveautest) & var%in%names(damv)) niveautest<-seq(min(ers[,var]),max(ers[,var]),by=1)
	
# this one is in source("EDArht/prediction_functions.R")
# crée un tableau de donnée avec les variables par défaut créé ci dessous et l'écrit dans don1
# une seule variable bouge, c'est var, et la variation est donnée par niveautest
	don1<-funpredmodele(data=rht,
			var,
			model_var,
			add_model_var,
			niveautest=niveautest,
			default_model_var=dmv,
			default_add_model_var=damv,
			newvar1="mdxmpa", 
			newvar2=var, # the name could be different but not there
			mpa=get("mpa",".GlobalEnv"),
			md=get("md",".GlobalEnv")
	
	)
# text to be pasted in the graph later
	datdef<-data.frame(nam=names(dmv),val=round(dmv,2))
	datdef1<-data.frame(nam=names(damvsub),val=damvsub)
	datdef<-rbind(datdef,datdef1)
	dat<-paste("predictions for : \n",paste(paste(datdef$nam,"=",datdef$val),collapse="\n"))
	x11();
	old_theme <- theme_update(
			axis.text.x = element_text(hjust=1,colour="grey10",angle=90),
			axis.text.y = element_text(colour="grey10",hjust=1)
	)
	p<-ggplot(don1,aes_string(y="mdxmpa",x=var))+ylab("densities model delta-gamma")

	if (var%in%names(damv)) {
		if (secteur!="Crepe"){
		ers1<-merge(ers[,c("id_drain",var)],rht[c("id_drain","mdxmpa")],by="id_drain",all.x=TRUE,all.y=FALSE)
		} else if (secteur=="Crepe"){
		ers$mdxmpa<-predict(mpa,newdata=ers,type="response")*predict(md,newdata=ers,type="response")
		ers1<-ers[,c(var,"mdxmpa")]
		}
		#===========================================================
		# création d'un nouveau data frame juste pour écrire le texte
		datdef$nam<-gsub("annee","year",datdef$nam)
		dat<-paste("predictions for :\n",paste(paste(datdef$nam[!datdef$nam==var],"=",datdef$val[!datdef$nam==var]),collapse="\n"))
		don2<-don1[1,]
		don2[1,1]<-max(min(ers1$mdxmpa)+diff(range(ers1$mdxmpa))*2/3,min(don1$mdxmpa)+diff(range(don1$mdxmpa))*2/3)
		don2[1,2]<-min(ers[,var])+diff(range(ers[,var]))*2/3
		don2[1,"label"]<-dat
		p<-p+geom_text(aes(label=label),size=4,col="firebrick1",hjust=0,data=don2)
		#===========================================================
		p<-p + geom_point(col="tomato") +geom_line(group=1,col="firebrick1")+				
				geom_point(data=ers1[,colnames(don2)[-3]],col="forestgreen",alpha=0.8)+
				ggtitle(paste(secteur,"model predictions :",gsub("annee","year",var)))
		if (rug) p<-p+geom_rug(data=ers1[,colnames(don2)[-3]],position="jitter",alpha=0.5) 
		p1<-p+geom_smooth(col="darkgreen",data=ers1[,colnames(don2)[-3]])
	} else {
		#===========================================================
		# création d'un nouveau data frame juste pour écrire le texte
		datdef$nam<-gsub("annee","year",datdef$nam)
		dat<-paste("predictions for :\n",paste(paste(datdef$nam[!datdef$nam==var],"=",datdef$val[!datdef$nam==var]),collapse="\n"))
		don2<-don1[1,]
		don2[1,1]<-max(min(rht$mdxmpa)+diff(range(rht$mdxmpa))*2/3,min(don1$mdxmpa)+diff(range(don1$mdxmpa))*2/3)
		don2[1,2]<-min(rht[,var])+diff(range(rht[,var]))*2/3
		don2[1,"label"]<-dat
		p<-p+geom_point(data=rht[,colnames(don2)[-3]],col="forestgreen",alpha=0.8)
#===========================================================
		p<-p + geom_line(group=1,col="firebrick1")+					
				geom_text(aes(label=label),size=4,col="firebrick1",hjust=0,data=don2)+
				geom_point(col="tomato")+
				ggtitle(paste(secteur,"model predictions :",var))
		p1<-p+stat_smooth(col="darkgreen",data=rht[,colnames(don2)[-3]],method=methodsmooth)
	}
		if (preprint)print(p) 

	
	return(p1)
}


# function that produces the response curve. 
# this one does not use stat smooth, but produces boxplots
funresponsecurvebox<-function(
		var,
		niveautest=NULL		
){
	#load(str_c(datawd,"/dataEDArht/predictions/",secteur,"md.Rdata"))
	#load(str_c(datawd,"/dataEDArht/predictions/",secteur,"mpa.Rdata"))
	add_model_var_md<-fn_pred.set(mod=md,data=rht)$full_terms[!fn_pred.set(mod=md,data=rht)$full_terms%in%fn_pred.set(mod=md,data=rht)$the_terms]
	model_var_md<-fn_pred.set(mod=md,data=rht)$the_terms
	add_model_var_mpa<-fn_pred.set(mod=mpa,data=rht)$full_terms[!fn_pred.set(mod=mpa,data=rht)$full_terms%in%fn_pred.set(mod=mpa,data=rht)$the_terms]
	model_var_mpa<-fn_pred.set(mod=mpa,data=rht)$the_terms
	model_var<-unique(c(model_var_md,model_var_mpa))
	add_model_var<-unique(c(add_model_var_md,add_model_var_mpa))
	# the default below must correspond to c(model_var,add_model_var)
	dmv<-apply(rht[,model_var],2,median) # default model variable
	fnsetdefault<-function(var,default,dmv){
		if (var%in%names(dmv)) dmv[var]<-default
		dmv
	}
	# "alt_gradie" mean
	# "slope_mean" mean
	# "temp_mean" mean
	# "rain_mean" mean
	# below all variables are set to default value
	dmv<-fnsetdefault("ef_wetted_area",1e-4,dmv)#100 m2
	dmv<-fnsetdefault("distance_sea",0,dmv)
	dmv<-fnsetdefault("elev_mean",0,dmv)	
#	dmv<-fnsetdefault("cs_score",0,dmv)
	dmv<-fnsetdefault("cs_nbdams",0,dmv)
#	dmv<-fnsetdefault("nbdams",0,dmv)
#	dmv<-fnsetdefault("cnbdams_dsea",0,dmv)
	dmv<-fnsetdefault("distance_source",max(rht$"distance_source",na.rm=TRUE),dmv)
	#dmv<-fnsetdefault("up_area",max(rht$"up_area",na.rm=TRUE),dmv)
	dmv<-fnsetdefault("relative_distance",0,dmv)
	dmv<-fnsetdefault("p_up_agricultural",0,dmv)
	dmv<-fnsetdefault("p_up_urban",0,dmv)	
	dmv<-fnsetdefault("p_up_no_impact",1,dmv)
	dmv<-fnsetdefault("p_agricultural",0,dmv)
	dmv<-fnsetdefault("p_urban",0,dmv)	
	dmv<-fnsetdefault("p_no_impact",1,dmv)
	damv<-c("annee"=2009,"month"=9,"uga"="Bretagne") # default_additional_model_variable
	whichdamv<-match(var,names(damv))
	if (! is.na(whichdamv)) {
		damvsub<-damv[-match(var,names(damv))] # this is done for labels later
	} else damvsub<-damv
	
	if (is.null(niveautest) & var%in%names(dmv)) {
		niveautest<-round(seq(min(rht[,var]),max(rht[,var]),length.out=25),2)
	}	else if (is.null(niveautest) & var%in%names(damv)) 
		if (class(ers[,var])=="factor"){
		niveautest<-seq(min(as.numeric(as.character(ers[,var]))),max(as.numeric(as.character(ers[,var]))),by=1)		
		} else {
		niveautest<-seq(min(ers[,var]),max(ers[,var]),by=1)
		}
	
# this one is in source("EDArht/prediction_functions.R")
# crée un tableau de donnée avec les variables par défaut créé ci dessous et l'écrit dans don1
# une seule variable bouge, c'est var, et la variation est donnée par niveautest
	don1<-funpredmodele(data=rht,
			var,
			model_var,
			add_model_var,
			niveautest=niveautest,
			default_model_var=dmv,
			default_add_model_var=damv,
			newvar1="mdxmpa", 
			newvar2=var, # the name could be different but not there
			mpa=get("mpa",".GlobalEnv"),
			md=get("md",".GlobalEnv")
	
	)
# creation d'un facteur ou utilisation si existe déjà
if (var%in%names(damv)) {
	don1[,var]<-as.factor(don1[,var])	
} else {
	don1[,var]<-as.factor(don1[,var])	# correspond à chaque classe de niveau test
	#TODO	
}
# text to be pasted in the graph later
	datdef<-data.frame(nam=names(dmv),val=round(dmv,2))
	datdef1<-data.frame(nam=names(damvsub),val=damvsub)
	datdef<-rbind(datdef,datdef1)
	dat<-paste("predictions for : \n",paste(paste(datdef$nam,"=",datdef$val),collapse="\n"))
	x11();
	old_theme <- theme_update(
			axis.text.x = element_text(hjust=1,colour="grey10",angle=90),
			axis.text.y = element_text(colour="grey10",hjust=1)
	)
	don1[,var]<-as.factor(don1[,var])
	p<-ggplot(don1,aes_string(y="mdxmpa",x=var))+ylab("densites modele delta-gamma")
		if (var%in%names(damv)) {
		ers1<-merge(ers[,c("id_drain",var)],rht[c("id_drain","mdxmpa")],by="id_drain",all.x=TRUE,all.y=FALSE)
		ers1[,var]<-as.factor(ers1[,var])
		#===========================================================
		# création d'un nouveau data frame juste pour écrire le texte
		datdef$nam<-gsub("annee","year",datdef$nam)
		dat<-paste("predictions pour :\n",paste(paste(datdef$nam[!datdef$nam==var],"=",datdef$val[!datdef$nam==var]),collapse="\n"))
		don2<-don1[1,]
		don2[1,1]<-max(min(ers1$mdxmpa)+diff(range(ers1$mdxmpa))*1/3,min(don1$mdxmpa)+diff(range(don1$mdxmpa))*1/3)
		don2[1,2]<-don1[round(2/3*length(levels(don2[1,2]))),2]
		don2[1,"label"]<-dat
		
		#===========================================================
		p<-p + geom_point(col="tomato",size=2.5)+ #geom_line(col="firebrick1")+marche pas avec facteurs				
				geom_boxplot(data=ers1[,colnames(don2)[-3]],alpha=0.8,outlier.colour = "grey30", outlier.size = 1.5)+# ,col="forestgreen"
				ggtitle(paste(secteur,"model predictions :",gsub("annee","year",var)))
		p<-p+geom_text(aes(label=label),size=4,col="firebrick1",hjust=0,data=don2)
	} else {
		#===========================================================
		# création d'un nouveau data frame juste pour écrire le texte
		rht1<-rht
		rht1[,var]<-findInterval(rht1[,var],niveautest)
		rht1[,var]<-as.factor(rht1[,var])
		levels(rht1[,var])<-levels(don1[,var])
		datdef$nam<-gsub("annee","year",datdef$nam)
		dat<-paste("predictions pour :\n",paste(paste(datdef$nam[!datdef$nam==var],"=",datdef$val[!datdef$nam==var]),collapse="\n"))
		don2<-don1[1,]
		don2[1,1]<-max(min(rht$mdxmpa)+diff(range(rht$mdxmpa))*1/3,min(don1$mdxmpa)+diff(range(don1$mdxmpa))*1/3)
		don2[1,2]<-don1[round(2/3*length(levels(don2[1,2]))),2]
		don2[1,"label"]<-dat
		p<-p+geom_boxplot(data=rht1[,colnames(don2)[-3]],col="forestgreen",alpha=0.8,outlier.colour = "grey30", outlier.size = 1.5)
#===========================================================
		p<-p + 	geom_text(aes(label=label),size=4,col="firebrick1",hjust=0,data=don2)+
				geom_point(col="tomato")+
				ggtitle(paste(secteur,"model predictions :",var))
		
	}
return(p)
}

#Celine
#funresponsecurvebox<-function(
#		var,
#		niveautest=NULL		
#){
#	#load(str_c(datawd,"/dataEDArht/predictions/",secteur,"md.Rdata"))
#	#load(str_c(datawd,"/dataEDArht/predictions/",secteur,"mpa.Rdata"))
#	add_model_var_md<-fn_pred.set(mod=md,data=rht)$full_terms[!fn_pred.set(mod=md,data=rht)$full_terms%in%fn_pred.set(mod=md,data=rht)$the_terms]
#	model_var_md<-fn_pred.set(mod=md,data=rht)$the_terms
#	add_model_var_mpa<-fn_pred.set(mod=mpa,data=rht)$full_terms[!fn_pred.set(mod=mpa,data=rht)$full_terms%in%fn_pred.set(mod=mpa,data=rht)$the_terms]
#	model_var_mpa<-fn_pred.set(mod=mpa,data=rht)$the_terms
#	model_var<-unique(c(model_var_md,model_var_mpa))
#	add_model_var<-unique(c(add_model_var_md,add_model_var_mpa))
#	# the default below must correspond to c(model_var,add_model_var)
#	dmv<-apply(rht[,model_var],2,median) # default model variable
#	fnsetdefault<-function(var,default,dmv){
#		if (var%in%names(dmv)) dmv[var]<-default
#		dmv
#	}
#	# "alt_gradie" mean
#	# "slope_mean" mean
#	# "temp_mean" mean
#	# "rain_mean" mean
#	# below all variables are set to default value
#	dmv<-fnsetdefault("ef_wetted_area",1e-4,dmv)#100 m2
#	dmv<-fnsetdefault("distance_sea",0,dmv)
#	dmv<-fnsetdefault("elev_mean",0,dmv)	
##	dmv<-fnsetdefault("cs_score",0,dmv)
#	dmv<-fnsetdefault("cs_nbdams",0,dmv)
##	dmv<-fnsetdefault("nbdams",0,dmv)
##	dmv<-fnsetdefault("cnbdams_dsea",0,dmv)
#	dmv<-fnsetdefault("distance_source",max(rht$"distance_source",na.rm=TRUE),dmv)
#	#dmv<-fnsetdefault("up_area",max(rht$"up_area",na.rm=TRUE),dmv)
#	dmv<-fnsetdefault("relative_distance",0,dmv)
#	dmv<-fnsetdefault("p_up_agricultural",0,dmv)
#	dmv<-fnsetdefault("p_up_urban",0,dmv)	
#	dmv<-fnsetdefault("p_up_no_impact",1,dmv)
#	dmv<-fnsetdefault("p_agricultural",0,dmv)
#	dmv<-fnsetdefault("p_urban",0,dmv)	
#	dmv<-fnsetdefault("p_no_impact",1,dmv)
#	damv<-c("annee"=2009,"month"=9,"uga"="Bretagne") # default_additional_model_variable
#	whichdamv<-match(var,names(damv))
#	if (! is.na(whichdamv)) {
#		damvsub<-damv[-match(var,names(damv))] # this is done for labels later
#	} else damvsub<-damv
#	
#	if (is.null(niveautest) & var%in%names(dmv)) {
#		niveautest<-round(seq(min(rht[,var]),max(rht[,var]),length.out=25),2)
#		if(var=="cs_nbdams") {
#			niveautest<-c(0,1,10,20,30,40,50,60,70,80,90,100,150,200,max(rht[,var]))
#		}
#		if(var%in%c("distance_sea","distance_source")) {
#			niveautest<-c(0,seq(25,500,25),max(rht[,var]))
#		}
#		if(var%in%c("elev_mean")) {
#			niveautest<-c(min(rht[,var]),seq(20,100,20),seq(150,1000,50),max(rht[,var]))
#		}
#		if(var%in%c("p_urban","p_up_urban","p_agricultural","p_up_no_impact")) {
#			niveautest<-c(0,seq(0.1,1,0.1),max(rht[,var]))
#		}
#		if(var%in%c("minqmx")) {
#			niveautest<-c(0,seq(5,30,5),50,max(rht[,var]))
#		}
#		if(var%in%c("tjuil_moy")) {
#			niveautest<-c(13,seq(14,26,1))
#		}
#	}	else if (is.null(niveautest) & var%in%names(damv)) 
#		if (class(ers[,var])=="factor"){
#		niveautest<-seq(min(as.numeric(as.character(ers[,var]))),max(as.numeric(as.character(ers[,var]))),by=1)		
#		} else {
#		niveautest<-seq(min(ers[,var]),max(ers[,var]),by=1)
#		}
#	
## this one is in source("EDArht/prediction_functions.R")
## crée un tableau de donnée avec les variables par défaut créé ci dessous et l'écrit dans don1
## une seule variable bouge, c'est var, et la variation est donnée par niveautest
#	don1<-funpredmodele(data=rht,
#			var,
#			model_var,
#			add_model_var,
#			niveautest=niveautest,
#			default_model_var=dmv,
#			default_add_model_var=damv,
#			newvar1="mdxmpa", 
#			newvar2=var, # the name could be different but not there
#			mpa=get("mpa",".GlobalEnv"),
#			md=get("md",".GlobalEnv")
#	
#	)
## creation d'un facteur ou utilisation si existe déjà
#if (var%in%names(damv)) {
#	don1[,var]<-as.factor(don1[,var])	
#} else {
#	don1[,var]<-as.factor(don1[,var])	# correspond à chaque classe de niveau test
#	
#}
## text to be pasted in the graph later
#	datdef<-data.frame(nam=names(dmv),val=round(dmv,2))
#	datdef1<-data.frame(nam=names(damvsub),val=damvsub)
#	datdef<-rbind(datdef,datdef1)
#	dat<-paste("predictions for : \n",paste(paste(datdef$nam,"=",datdef$val),collapse="\n"))
#	x11();
#	old_theme <- theme_update(
#			axis.text.x = element_text(hjust=1,col="grey10",angle=90),
#			axis.text.y = element_text(col="grey10",hjust=1)
#	)
#	don1[,var]<-as.factor(don1[,var])
#	p<-ggplot(don1,aes_string(y="mdxmpa",x=var,label=width))+ylab("densites modele delta-gamma")
#		if (var%in%names(damv)) {
#		ers1<-merge(ers[,c("id_drain",var)],rht[c("id_drain","mdxmpa")],by="id_drain",all.x=TRUE,all.y=FALSE)
#		ers1[,var]<-as.factor(ers1[,var])
#		#===========================================================
#		# création d'un nouveau data frame juste pour écrire le texte
#		datdef$nam<-gsub("annee","year",datdef$nam)
#		dat<-paste("predictions pour :\n",paste(paste(datdef$nam[!datdef$nam==var],"=",datdef$val[!datdef$nam==var]),collapse="\n"))
#		don2<-don1[1,]
#		don2[1,1]<-max(min(ers1$mdxmpa)+diff(range(ers1$mdxmpa))*1/3,min(don1$mdxmpa)+diff(range(don1$mdxmpa))*1/3)
#		don2[1,2]<-don1[round(2/3*length(levels(don2[1,2]))),2]
#		don2[1,"label"]<-dat
#		
#		#===========================================================
#		p<-p + 	geom_boxplot(data=ers1[,colnames(don2)[-3]],alpha=0.8,outlier.colour = "grey30", outlier.size = 1.5)+# ,col="forestgreen"
#				ggtitle=paste(secteur,"model predictions :",gsub("annee","year",var))))
#		p<-p
#	} else {
#		#===========================================================
#		# création d'un nouveau data frame juste pour écrire le texte
#		rht1<-rht
#		rht1[,var]<-findInterval(rht1[,var],niveautest)
#		rht1[,var]<-as.factor(rht1[,var])
#		levels(rht1[,var])<-levels(don1[,var])
#		datdef$nam<-gsub("annee","year",datdef$nam)
#		dat<-paste("predictions pour :\n",paste(paste(datdef$nam[!datdef$nam==var],"=",datdef$val[!datdef$nam==var]),collapse="\n"))
#		don2<-don1[1,]
#		don2[1,1]<-max(min(rht$mdxmpa)+diff(range(rht$mdxmpa))*1/3,min(don1$mdxmpa)+diff(range(don1$mdxmpa))*1/3)
#		don2[1,2]<-don1[round(2/3*length(levels(don2[1,2]))),2]
#		don2[1,"label"]<-dat
#		p<-p+geom_boxplot(data=rht1[,colnames(don2)[-3]],col="forestgreen",alpha=0.8,outlier.colour = "grey30", outlier.size = 1.5)
##===========================================================
#		p<-p + opts(title=paste(secteur,"model predictions :",var))+
#				geom_text(y=20,)
#			
#	}
#return(p)
#}



#Pour l'année  -Densité (ModelYear)
funresponsecurvemodelyears<-function(){
	stopifnot(exists("ModelYear"))
	M<-as.data.frame(ModelYear)
	colnames(M)<-as.character(years)
	M<-cbind("id_drain"=rht[,1],M)
	colnames(M)
	M1<-melt(M,id.vars="id_drain")
	colnames(M1)<-c("id_drain","annee","densite")
	
	fun<-function(dat) return(c(boxplot.stats(dat$densite, coef = 1.5, do.conf = TRUE, do.out = FALSE)$stats,
						boxplot.stats(dat$densite, coef = 1.5, do.conf = TRUE, do.out = FALSE)$conf))
	RES<-ddply(M1,"annee",fun)
	colnames(RES)<-	c("annee","ymin","lower","middle","upper","ymax","lowernotch","uppernotch")
    width<-tapply(erst$annee,erst$annee,length)
	width<-as.data.frame(width)
	RES<-cbind(RES,width)
	p<-ggplot(RES,aes(x=annee,lower=lower,upper=upper,middle=middle,ymin=ymin,ymax=ymax,label=width))+
			geom_boxplot(stat="identity")+
			theme(	axis.text.x = element_text(angle = 90,hjust=1))+
			xlab("")+
			ylab(iconv("Densité (ind/100m²) - Modèle delta-gamma","UTF8")
			)
	return(p)
    
}

#Pour l'année  -Abondance (ModelYearS)
funresponsecurvemodelyearsAbondance<-function(){
	stopifnot(exists("ModelYearS",envir=.GlobalEnv))
	M<-as.data.frame(ModelYearS)
	colnames(M)<-as.character(years)
	M<-cbind("id_drain"=rht[,1],M)
	M2<-melt(M,id.vars="id_drain")
	colnames(M2)<-c("id_drain","annee","abondance")
	save(M2,file=paste(datawd,"/dataEDArht/predictions/M1_Abondance.RData",sep=""))
	load(file=paste(datawd,"/dataEDArht/predictions/M1_Abondance.RData",sep=""))
	
	fun<-function(dat) return(c(boxplot.stats(dat$abondance, coef = 1.5, do.conf = TRUE, do.out = FALSE)$stats,
						boxplot.stats(dat$abondance, coef = 1.5, do.conf = TRUE, do.out = FALSE)$conf))
	RES<-ddply(M2,"annee",fun)
	
	colnames(RES)<-	c("annee","ymin","lower","middle","upper","ymax","lowernotch","uppernotch")
	width<-tapply(ers$annee,ers$annee,length)
	width<-as.data.frame(width)
	RES<-cbind(RES,width)
	(p<-ggplot(RES,aes(x=annee,lower=lower,upper=upper,middle=middle,ymin=ymin,ymax=ymax,label=width))+
				geom_boxplot(stat="identity")+
				#scale_y_continuous( limits=c(0,10))+
				#geom_text(y=10.2,size=2.5)+
				theme(	axis.text.x = element_text(angle = 90,hjust=1))+
				xlab("")+
				ylab(iconv("Abondance - Modèle delta-gamma","UTF8")))
}



#Pour le mois (pour l'année 2009) densité
funresponsecurvemodelyearsde<-function(){
	stopifnot(exists("ModelMonth",envir=.GlobalEnv))
	M<-as.data.frame(ModelMonth)
	months<-min(ers$month):max(ers$month)
	colnames(M)<-as.character(months)
	M<-cbind("id_drain"=rht[,1],M)
	M1<-melt(M,id.vars="id_drain")
	colnames(M1)<-c("id_drain","month","densite")
	save(M1,file=paste(datawd,"/dataEDArht/predictions/M1_Densite_Month.RData",sep=""))
	load(file=paste(datawd,"/dataEDArht/predictions/M1_Densite_Month.RData",sep=""))
	
	fun<-function(dat) return(c(boxplot.stats(dat$densite, coef = 1.5, do.conf = TRUE, do.out = FALSE)$stats,
						boxplot.stats(dat$densite, coef = 1.5, do.conf = TRUE, do.out = FALSE)$conf))
	RES<-ddply(M1,"month",fun)
	
	colnames(RES)<-	c("month","ymin","lower","middle","upper","ymax","lowernotch","uppernotch")
	width<-tapply(ers$month,ers$month,length)
	width<-as.data.frame(width)
	RES<-cbind(RES,width)
	(p<-ggplot(RES,aes(x=month,lower=lower,upper=upper,middle=middle,ymin=ymin,ymax=ymax,label=width))+
				geom_boxplot(stat="identity")+
				scale_y_continuous( limits=c(0,10))+
				geom_text(y=10.2,size=2.5)+
				opts(	axis.text.x = element_text(angle = 90,hjust=1))+
				xlab("")+
				ylab(iconv("Densité (ind/100m²) - Modèle delta-gamma","UTF8")))
}

#Pour le mois (pour l'année 2009) Abondance
funresponsecurvemodelyearsab<-function(){
	stopifnot(exists("ModelMonthS",envir=.GlobalEnv))
	M<-as.data.frame(ModelMonthS)
	months<-min(ers$month):max(ers$month)
	colnames(M)<-as.character(months)
	M<-cbind("id_drain"=rht[,1],M)
	M1<-melt(M,id.vars="id_drain")
	colnames(M1)<-c("id_drain","month","abondance")
	save(M1,file=paste(datawd,"/dataEDArht/predictions/M1_Densite_Month.RData",sep=""))
	load(file=paste(datawd,"/dataEDArht/predictions/M1_Densite_Month.RData",sep=""))
	
	fun<-function(dat) return(c(boxplot.stats(dat$densite, coef = 1.5, do.conf = TRUE, do.out = FALSE)$stats,
						boxplot.stats(dat$densite, coef = 1.5, do.conf = TRUE, do.out = FALSE)$conf))
	RES<-ddply(M1,"month",fun)
	
	colnames(RES)<-	c("month","ymin","lower","middle","upper","ymax","lowernotch","uppernotch")
	width<-tapply(ers$month,ers$month,length)
	width<-as.data.frame(width)
	RES<-cbind(RES,width)
	(p<-ggplot(RES,aes(x=month,lower=lower,upper=upper,middle=middle,ymin=ymin,ymax=ymax,label=width))+
				geom_boxplot(stat="identity")+
				scale_y_continuous( limits=c(0,10))+
				geom_text(y=10.2,size=2.5)+
				theme(	axis.text.x = element_text(angle = 90,hjust=1))+
				xlab("")+
				ylab(iconv("Abondance - Modèle delta-gamma","UTF8")))
}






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


#Pour la distance à la mer  -Densité (ModelYear)
#funresponsecurvemodelyears<-function(){
#  stopifnot(exists("ModelYear",envir=.GlobalEnv))
#  M<-as.data.frame(ModelYear)
#  colnames(M)<-as.character(years)
#  M<-cbind("id_drain"=rht[,1],"cl_dsea"=rht$cl_dsea,M$"2015")
#  colnames(M)<-c("id_drain","cl_dsea","densite")
#  M1<-melt(M)
#  colnames(M1)<-c("id_drain","distance_sea","densite")
#  save(M1,file=paste(datawd,"/dataEDArht/predictions/M1.RData",sep=""))
#  load(file=paste(datawd,"/dataEDArht/predictions/M1.RData",sep=""))
#  
#  fun<-function(dat) return(c(boxplot.stats(dat$densite, coef = 1.5, do.conf = TRUE, do.out = FALSE)$stats,
#			boxplot.stats(dat$densite, coef = 1.5, do.conf = TRUE, do.out = FALSE)$conf))
#  RES<-ddply(M,"cl_dsea",fun)
#  
#  colnames(RES)<-	c("annee","ymin","lower","middle","upper","ymax","lowernotch","uppernotch")
#  width<-tapply(ers$annee,ers$annee,length)
#  width<-as.data.frame(width)
#  RES<-cbind(RES,width)
#  (p<-ggplot(RES,aes(x=annee,lower=lower,upper=upper,middle=middle,ymin=ymin,ymax=ymax,label=width))+
#		geom_boxplot(stat="identity")+
#		scale_y_continuous( limits=c(0,10))+
#		#geom_text(y=10.2,size=2.5)+
#		theme(	axis.text.x = element_text(angle = 90,hjust=1))+
#		xlab("")+
#		ylab(iconv("Densité (ind/100m²) - Modèle delta-gamma","UTF8")))
#}

#boxplot(densite~annee,data=M1,outline=FALSE)
#ggplot(M1,aes(x=annee,y=densite))+geom_boxplot()+scale_y_log()

analyse_2_cl_dams<-function(data){
	data$cl_cs_nbdams<-rep(0,dim(data)[1])
	data$cl_cs_nbdams[data$cs_nbdams<=10]<-"]0-10]"
	data$cl_cs_nbdams[data$cs_nbdams>10]<-"]10-20]"
	data$cl_cs_nbdams[data$cs_nbdams>20]<-"]20-30]"
	data$cl_cs_nbdams[data$cs_nbdams>30]<-"]30-40]"
	data$cl_cs_nbdams[data$cs_nbdams>40]<-"]40-50]"
	data$cl_cs_nbdams[data$cs_nbdams>50]<-"]50-60]"
	data$cl_cs_nbdams[data$cs_nbdams>60]<-"]60-70]"
	data$cl_cs_nbdams[data$cs_nbdams>70]<-"]70-80]"
	data$cl_cs_nbdams[data$cs_nbdams>80]<-"]80-90]"
	data$cl_cs_nbdams[data$cs_nbdams>90]<-"]90-100]"
	data$cl_cs_nbdams[data$cs_nbdams>100]<-"]100-150]"
	data$cl_cs_nbdams[data$cs_nbdams>150]<-"]150-200]"
	data$cl_cs_nbdams[data$cs_nbdams>200]<-"]200-250]"
	data$cl_cs_nbdams[data$cs_nbdams==0]<-"0"
	return(data)
}

#levels(rht$cl_cs_nbdams)<-c("0","]0-10]","]10-20]","]20-30]","]30-40]","]40-50]","]50-60]","]60-70]","]70-80]","]80-90]",
#			"]90-100]","]100-150]","]150-200]","]200-250]")
#rht<-analyse_2_cl_dams(rht)
#rht$log_mdxmpa<-log(rht$mdxmpa)
#p<-ggplot(rht,aes_string(y="mdxmpa",x="uga"))
#p<-p + geom_boxplot() 
#p
#
##rht - cs_nbdams
#p<-ggplot(rht,aes_string(x="cl_cs_nbdams",y="mdxmpa"))
#p<-p + geom_boxplot(alpha=0.8,outlier.colour = "grey30", outlier.size = 1.5) 
#p
#
##ERS - Année
#p<-ggplot(ers,aes_string(x="factor(annee)",y="mdxmpa"))
#p<-p + geom_boxplot(alpha=0.8,outlier.colour = "grey30", outlier.size = 1.5) 
#p
#
##ERS - Month
#p<-ggplot(ers,aes_string(x="factor(month)",y="mdxmpa"))
#p<-p + geom_boxplot(alpha=0.8,outlier.colour = "grey30", outlier.size = 1.5) 
#p
#
#+ scale_y_log10() 

# laurent function
make_interval = function (classe)
{
	n=length(classe)
	paste("[",classe[1:(n-1)],"-", classe[2:n],"[", sep="")
}
# laurent
graph_silver_eel = function(var_to_be_tested="distance_sea", name_to_display=NULL, factor_yellow=1, factor_silver=1, graph_side="right")
{
	if(is.null(name_to_display))
		name_to_display=var_to_be_tested
# use 'hist' function to get a pretty cut of the explaining variable (named bin thereafter)
	h=hist(rht[,var_to_be_tested], plot=FALSE)
	
	
# calculate the sum of yellow eel according this explaining variable and using these bins
	sum_yellow_eel = tapply(rht$nb_eel_per_segment,cut(rht[,var_to_be_tested],round(h$breaks,1), labels=make_interval(round(h$breaks,1))),sum)
# calculate the sum of wetted area according this explaining variable and using these bins
	sum_rht_area = tapply(rht$riverarea/10^4,cut(rht[,var_to_be_tested],round(h$breaks,1), labels=make_interval(round(h$breaks,1))),sum) # in ha
	
# produce the graph giving the production of yellow and silver eel per explaining variable bins as well as the the distribution of cumulated wetted area in the upper right corner
	par(las = 2, mar = c(6, 5, 2, 5) + 0.1)
	barplot(sum_yellow_eel, xlab="", ylab="", ylim=c(0, max(sum_yellow_eel, na.rm=TRUE)*1.05), yaxt="n")
	mtext(name_to_display, side=1, las=0, cex = .85, adj=.5, line=4.5)
	axis(2, at = pretty(sum_yellow_eel) ,label = pretty(sum_yellow_eel)/factor_yellow)
	if(factor_yellow==1)
		mtext("Yellow eel production (#)", side=2, las=0, cex = .85, adj=.5, line=3.5) else
		mtext(paste("Yellow eel production (# x", factor_yellow, ")", sep="") , side=2, las=0, cex = .85, adj=.5, line=3.5)
	axis(4, at=pretty(sum_yellow_eel), label = pretty(sum_yellow_eel)*0.05/factor_silver)
	if(graph_side=="right")
		par(plt)
	# upper right corner graph
	barplot(sum_rht_area, xlab="", ylab="", ylim=c(0, max(sum_rht_area, na.rm=TRUE)*1.05), xaxt="n",yaxt="n",col="navy")
	title("Cumulated wetted area (ha)", font.main=par("font.axis"), cex.main=0.85)
	if(graph_side=="right")
		axis(2) else axis(4)
	box()
}

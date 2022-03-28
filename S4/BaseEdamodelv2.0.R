# BaseEdamodel.r  class for EDA
# done to load data directly from the dbeel
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################

#' @title BaseEdamodel class 
#' @note daughter class of BaseEda
#' the joinschema should be processed ahead the class to contain all usefull informations
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot data="data.frame" inherited from BaseEda
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot zonegeo="character" the area of the ccm selected for the analysis (should contain all sea outlets (wso_id corresponding to the area)
#' @slot namemd the name of the density model
#' @slot namempa the name of the presence abscence model
#' @slot md=an object of class model for density
#' @slot mpa= an object of class model for presence absence
#' @slot predmd=predicted densities for density model 
#' @slot predmpa=predicted densities for presence absence model
#' @slot pred= predicted densities for the multiplication of presence abscence and density model
#' @slot resid the residuals for the pred model
#' @slot annee= year of the prediction
#' @slot mapfond the name(s) of the map to put in background
#' @slot mapstation the name of the shapefilecontaining the stations
#' @slot prkeystation the key file for stations (to join with the shapefile)
#' @slot datasp a spatialpointdataframe corresponding to the stations
#' @slot datafond a spatialpolygondataframe corresponding to fond
#' @slot datariver a spatialLinesdataframe corresponding to rivers
#' @slot datamodelyearccms a dataframe corresponding to the model predictions
#' @slot dataspfort a dataframe fortified and merge between datariver and datamodelyearccms
#' @slot datamodelyearccms a dataframe fortified from datasp
#' @example object=new("BaseEdamodel")
#'object<-model_mod
#'object@namemd="md198"
#'object@namempa="mpa174"
setClass(Class="BaseEdamodel",
		representation=representation(zonegeo="character",
				namemd="character",
				namempa="character",
				md="ANY",
				mpa="ANY",
				predmd="numeric",
				predmpa="numeric",				
				pred="numeric",
				resid="numeric", # résidus du produit des deux modèles
				annee="numeric",
				mapfond="character",
				mapstation="character",
				mapriver="character",
				prkeystation="character",
				datasp="SpatialPointsDataFrame",
				datafond="SpatialPolygonsDataFrame",
				datariver="SpatialLinesDataFrame",
				datamodelyearccms="data.frame",
				dataspfort="data.frame",
				bvlayerfort="data.frame"
		) ,
		prototype=prototype(annee=2005,
				datasp=SpatialPointsDataFrame(matrix(c(0,0),nrow=1,ncol=2),as.data.frame(NA))),
		contains="BaseEda")

setValidity("BaseEdamodel",function(object)
		{			
			rep1=all(class(object@md)==c("gam","glm","lm"))|is.null(object@md)
			tx1="the model md must be of class gam"
			rep2=all(class(object@mpa)==c("gam","glm","lm"))|is.null(object@mpa)
			tx2="the presence absence model must be of class gam"			
			return(ifelse(rep1 & rep2  , TRUE ,c(tx1,tx2)[!c(rep1,rep2)]))	
		})   


#' load method for BaseEdamodel 
#' @note this method will load the models in dataEDAccm/predictions/ according to their name in namemd or namempa
#' @returnType object of class BaseEdamodel
#' @return BaseEdamodel
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-model_mod
setMethod("loadrdata",signature=signature("BaseEdamodel"),definition=function(object) {
			loadm<-function(mod){
				file<-str_c(mod,".Rdata")
				path<-str_c(datawd,"/dataEDAccm/predictions/",file)
				load(path, envir = .GlobalEnv)
				
			}
			if (length(object@namemd)!=0) {
				loadm(object@namemd)
				if (exists(object@namemd)) object@md<-get(object@namemd) else object@md<-md				
			}
			if (length(object@namempa)!=0) {
				loadm(object@namempa)
				if (exists(object@namempa)) object@mpa<-get(object@namempa) else object@mpa<-mpa
			}
			#ModelYearCCMs
			load(file=paste(datawd,"/dataEDAccm/predictions/ModelYearCCMS",secteur,".RData",sep=""))
			object@datamodelyearccms<-ModelYearCCMS
			return(object)
		})

#' load method for BaseEdamodel 
#' @note this method will load the shapefiles and reduce it to the size of the presence absence model data
#' according to the primary key for stations in object@prkeystation 
#' the shape for fond are also loaded and stored in the main environment
#' @returnType object of class BaseEdamodel
#' @return BaseEdamodel
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-model_mod
setMethod("loadshp",signature=signature("BaseEdamodel"),definition=function(object,mpadata,gamsource) {
			necessary = c('sp', 'maptools','rgdal')
			if(!all(necessary %in% installed.packages()[, 'Package']))
				install.packages(c('sp', 'maptools','rgdal'), dep = T)
			##################################
			if (gamsource=="mgcv")  {
				mddata<-ers[ers$d>0,] 
				mpadata<-ers # we suppose there are no missing values but no ways to extract the right bits
				stopifnot(nrow(ers)==nrow(object@mpa$model))
				
			} 	else  { # this is for gam
				mddata<-object@md$data
				mpadata<-object@mpa$data
			}
			##################################
			library(sp)
			library(maptools)
			library(rgdal)
			source(str_c(edawd,"/EDACCM/fonctions_graphiques.r"))
			library(lattice)
			cat("1- loading data for background object@mapfond => object@datafond\n")
			for (i in 1 :length(object@mapfond)){
				dsn=str_c(shpwd,object@mapfond[i],".shp")
				object@datafond<-readOGR(dsn,object@mapfond)
			}
			cat("2- loading data for stations object@mapstation => object@datasp\n")
			dsn=str_c(shpwd,object@mapstation,".shp")
			object@datasp<-readOGR(dsn,object@mapstation)
			if (length(object@mpa)!=0) {
				cat("3- reducing to the number of electrofished analysed in the model presence absence \n")
				object@datasp<-object@datasp[object@datasp@data[,object@prkeystation]%in%tolower(mpadata[,object@prkeystation]),]
			} else {
				cat("3- reducing to the number of electrofished analysed in the density model  \n")
				object@datasp<-object@datasp[object@datasp@data[,object@prkeystation]%in%tolower(mddata[,object@prkeystation]),]
				
			}
			cat(str_c("4- loading data for river object@mapriver => object@datariver", str_c(shpwd,object@mapriver,".shp"),"\n"))
			
			#cat(str_c("1- loading data corresponding to the shapefile : ",bv," named ",bvnom,".shp \n" ))
			object@datariver<-readOGR(dsn=str_c(shpwd,object@mapriver,".shp"),layer=object@mapriver,verbose =FALSE)
			return(object)
		})
# predictions
# les methodses predict et resid sont des défauts dans R, elles doivent prendre comme argument object et pas object
#' predict method for BaseEdamodel 
#' the predict function returns one result per year if annee is set to numeric() in the object
#' @returnType object of class BaseEdamodel
#' @return BaseEdamodel
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-new("BaseEdamodel")
setMethod("predict",signature=signature("BaseEdamodel"),definition=function(object,gamsource="gam") {
#			fn_pred.set<-function(mod,data=ccm,annee=object@annee,anneeasfactor){
#				the_terms<-labels(terms(mod))
#				the_terms<-gsub(pattern="s[(]",replacement="",x=the_terms)
#				the_terms<-gsub(pattern="[)]",replacement="",x=the_terms)
#				the_terms<-gsub(pattern=" ",replacement="",x=the_terms)
#				the_terms<-gsub(pattern="[,][[:digit:]]",replacement="",x=the_terms)	
#				if (length(annee)!=0){
#					the_terms<-the_terms[the_terms!="annee"]
#					pred.set<-data[,the_terms]
#					if (anneeasfactor){
#						pred.set<-cbind("annee"=as.character(annee),pred.set)	
#					}else {
#					pred.set<-cbind("annee"=annee,pred.set)
#					}
#				} else {
#					pred.set<-data[,the_terms]
#				}
#				return(pred.set)
#			}
			# objects named differently in gam and mgcv
			if (gamsource=="mgcv")  {
				mddata<-ers[ers$d>0,] 
				mpadata<-ers # we suppose there are no missing values but no ways to extract the right bits
				stopifnot(nrow(ers)==nrow(object@mpa$model))
				
			} 	else  { # this is for gam
				mddata<-object@md$data
				mpadata<-object@mpa$data
			}
# les predictions sont faites sur le jeu de données du modèle de présence abscence
			if (length(object@md)!=0) object@predmd<-as.vector(predict(object@md,fn_pred.set(mod=object@md,data=mddata,annee=object@annee,anneeasfactor=anneeasfactor)$pred.set,type='response'))
			if (length(object@mpa)!=0) object@predmpa<-as.vector(predict(object@mpa,fn_pred.set(object@mpa,mpadata,object@annee,anneeasfactor=anneeasfactor)$pred.set,type='response'))
			if (length(object@mpa)!=0 & length(object@md)!=0){
				object@predmd<-as.vector(predict(object@md,fn_pred.set(mod=object@md,data=mpadata,annee=object@annee,anneeasfactor=anneeasfactor)$pred.set,type='response'))
				object@predmpa<-as.vector(predict(object@mpa,fn_pred.set(object@mpa,mpadata,object@annee,anneeasfactor=anneeasfactor)$pred.set,type='response'))
				object@pred<-object@predmd*object@predmpa
			} else if (length(object@md)!=0) {
				object@pred<-object@predmd
			} else if (length(object@mpa)!=0) {
				object@pred<-object@predmpa
			} else {
				stop("no model for md or mpa either")
			}
			return(object)
		})

setMethod("resid",signature=signature("BaseEdamodel"),definition=function(object,gamsource="gam") {
			##################################
			if (gamsource=="mgcv")  {
				mddata<-ers[ers$d>0,] 
				mpadata<-ers # we suppose there are no missing values but no ways to extract the right bits
				stopifnot(nrow(ers)==nrow(object@mpa$model))
				
			} 	else  { # this is for gam
				mddata<-object@md$data
				mpadata<-object@mpa$data
			}
			##################################
			object<-predict(object,gamsource)	
			#browser("arret du code")
			if (length(object@predmpa)!=0 & length(object@predmd)!=0){	
				object@predmd<-as.vector(predict(object@md,fn_pred.set(mod=object@md,data=mpadata)$pred.set,type='response'))
				object@predmpa<-as.vector(predict(object@mpa,fn_pred.set(object@mpa,data=mpadata)$pred.set,type='response'))
				object@pred<-object@predmd*object@predmpa
				
				variable_reponse=variable_reponse=strsplit(as.character(formula(object@mpa)), split="~")[[2]]
				object@resid<-mddata[,"d"]-object@pred
			} else if  (length(object@predmd)!=0)  {
				object@resid<-residuals(object@md)
			} else if  (length(object@predmpa)!=0){
				object@resid<-residuals(object@mpa)				
			} else {
				stop ("error, there should be at least one md or mpa model")
			}
			
			return(object)			
		})
#' decale method for BaseEdamodel adapter from cluster.overplot in package plotrix
#' since we have 20 elect stations i adapted to 25 but the method could be changed by adding to the dist vector
#' the predict function returns one result per year if annee is set to numeric() in the object
#' @returnType object of class BaseEdamodel
#' @return BaseEdamodel
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-new("BaseEdamodel")
setMethod("decale",signature=signature("BaseEdamodel"),definition=function(object,cex, away = NULL, ...) {
			x=object@datasp@coords[,1] 	#object@datasp@data[,"x"]
			y=object@datasp@coords[,2]   # object@datasp@data[,"Y"]
			if (is.null(away)) {
				away <- c(strwidth(s="o",cex=cex), 5 * strheight(s="o",cex=cex)/8)
			}
			nbyears=max(object@datasp@data$annee)-min(object@datasp@data$annee)+1
			if (nbyears <=16 )dist=c(0,1,2,3,4) else 	dist=c(0,1,2,3,4,5) 
			grd<-expand.grid(x=dist*away[1],y=-dist*away[2])/2
			stopifnot(nrow(grd)>=nbyears)
			grd$year=NA
			grd$year[1]<-min(object@datasp@data$annee)
			# on remplit avec des NA à la fin
			for (j in 2:nrow(grd)){
				grd$year[j]<-grd$year[j-1]+1
			}
#			ordx<-as.numeric(as.factor(abs(grd[,1])))
#			ordy<-as.numeric(as.factor(abs(grd[,2])))
#			ordx[ordx==min(ordx)]<-min(ordx)-1
#			ordx[ordx==max(ordx)]<-max(ordx)+2
#			ordy[ordy==min(ordy)]<-min(ordy)-1
#			ordy[ordy==max(ordy)]<-max(ordy)+2	
#			ord<-order(ordx+ordy)
#			grd<-grd[ord,]
			count<-tapply(object@datasp@data[,object@prkeystation],object@datasp@data[,object@prkeystation],function(X)length(X))
			count<-count[count>1]
			stationsoverplot<-names(count)
			overplots <- object@datasp@data[,object@prkeystation]%in%names(count)
			if (sum(overplots) > 1) {
				cat(str_c(sum(overplots)," stations en overplot\n"))
				
				for (i in stationsoverplot) {
					# debug i<-stationsoverplot[1]
					index<-which(object@datasp@data[,object@prkeystation]%in%i)
					# index is the line of the repeaded station i
					for (j in 1:length(index)){
						x[index[j]] <- x[index[j]] + grd[match(object@datasp@data[index[j],"annee"],grd$year),1]
						y[index[j]] <- y[index[j]] + grd[match(object@datasp@data[index[j],"annee"],grd$year),2]
					}
				}
			}			
			object@datasp@coords[,1]<-x
			object@datasp@coords[,2]<-y
			#object@datasp@data[,"x"]<-x
			#object@datasp@data[,"y"]<-y
			return(object)
		})
#object<-model_mod;group="size";type="residus";annee="2009"
# this methods prepares a dataset for map.
# gamsource set to mgcv for predictions with smoother calibrated with mgcv
setMethod("map",
		signature=signature("BaseEdamodel"),
		definition=function(object,
				type="residus",    #residus, predites
				group="size", # "size",les points changent de taille "cte" les points sont de taille constante mais les moyennes sont quand même calculées, "decale" 
				zoom=6,
				gamsource="gam") {
			##################################
			if (gamsource=="mgcv")  {
				mddata<-ers[ers$d>0,] 
				mpadata<-ers # we suppose there are no missing values but no ways to extract the right bits
				stopifnot(nrow(ers)==nrow(object@mpa$model))
				
			} 	else  { # this is for gam
				mddata<-object@md$data
				mpadata<-object@mpa$data
			}
			##################################
			# first need to call calculation of resid and hence predict method
			cat(" I loading data \n")
			object<-loadrdata(object) # sometimes we will want to load less than the full dataset
			cat(" II prediction \n")
			object<-predict(object,gamsource)
			cat(" III residuals \n")
			object<-resid(object,gamsource)
			# this can be either density model or presence abscence or the combination see resid
			# loading shape data
			cat(" IV loading shapes \n")
			object<-loadshp(object,mpadata,gamsource)
			# le switch ci dessous renvoit un tapply pour les résidus, les prédites ou une variable quelconque
			switch(type,
					"residus"=dens<-object@resid,
					"predites"=dens<-object@pred,
					{   #par défaut last si rien n'est trouvé avant type="nomcolonne"
						# vérification
						if (!(type %in% names(object@mpa$data))) stop("le nom de la variable n'est pas dans le jeu de données du modèle")
						#calcul
						dens<-object@mpa$data[,type]						
					}
			)
			if (group=="size"|group=="cte") {
				if (length(object@predmpa)!=0) dens=tapply(dens,mpadata[,object@prkeystation],mean) else
					dens=tapply(dens,mddata[,object@prkeystation],mean)	
				index<-match(tolower(names(dens)),object@datasp@data[,object@prkeystation])
				object@datasp@data[index,"donnee_affichee"]<-dens 
				if (length(object@predmpa)!=0) {
					nb=tapply(mpadata[,object@prkeystation],mpadata[,object@prkeystation],length)
				} else {
					nb=tapply(mddata[,object@prkeystation],mddata[,object@prkeystation],length)
				}
				object@datasp@data[index,"nb"]<-nb
			} else if (group=="decale") {
				# il y moins de stations que d'opérations il faut réintégrer les x et y des stations pour chaque opération.
				if (length(object@predmpa)!=0){
					mpadata[,"donnee_affichee"]<-dens
					operations<-merge(object@datasp@data[,c("x","y",object@prkeystation)],mpadata,by=object@prkeystation)
				} else {# values only for density model
					mddata[,"donnee_affichee"]<-dens
					operations<-merge(object@datasp@data[,c("x","y",object@prkeystation)],mddata,by=object@prkeystation)
					
				}
				object@datasp@data<-operations
				dimnam<-dimnames(object@datasp@coords)
				object@datasp@coords<-as.matrix(operations[,c("x","y")])
				dimnames(object@datasp@coords)<-dimnam
			} else { # il s'agit alors de la variable dont on veut afficher la taille
				
				dens=tapply(dens,mpadata[,object@prkeystation],mean)
				index<-match(names(dens),object@datasp@data[,object@prkeystation])
				object@datasp@data[index,"donnee_affichee"]<-dens 
				nb=tapply(mpadata[,group],mpadata[,object@prkeystation],mean)
				object@datasp@data[index,"nb"]<-nb
			}
			# object@datasp@data[,"donnee_affichee"]
			# calcul des effectifs par station, peu
			
			# CALCULS DES GGPLOT
			
			#######################################################################################
			# ci dessous creation du spatiallines fortified pour passer à ggplot
			# dans l'ordre on remet les deux dataframe datamodelyearccms et datariver (spatial lines)
			# au même niveau (mêmes wso1_id). Fortify ne garde que id, on crée deux colonnes id, 
			# dans les deux data frame qu'on a ordonné au préalable.
			# ensuite on refait passer les colonnes intéressantes de datamodelyearccms dans
			# object@bvlayerfort, puis on recalcule la densité de l'année a partir de l'abondance
			#######################################################################################
			#object@datariver<-object@datariver[object@datariver@data$wso1_id%in%object@datamodelyearccms$wso1_id,,drop=FALSE]
			#object@datamodelyearccms<-object@datamodelyearccms[object@datamodelyearccms$wso1_id%in%object@datariver@data$wso1_id,,drop=FALSE]
			# problème en faisant le fortify on perd les autres colonnes
			object@datariver@data$id=0:(nrow(object@datariver@data)-1)
			dim(object@datariver)
			object@datariver@data<-merge(object@datariver@data,object@datamodelyearccms[,c("wso1_id",object@annee,"pred_d","pred_mpa","mdxmpa","riverarea","cum_len_sea")],by="wso1_id",all.x=TRUE,all.y=FALSE)
			object@datariver@data<-object@datariver@data[order(object@datariver@data$id),]
			cat("Running fortify, this is quite long, be patient \n")
			object@bvlayerfort <- fortify(object@datariver)
			# ci dessous annee correspond à l'année de prediction de l'abondance totale (peut être différente de pred_d qui est pour une autre année)
			object@bvlayerfort<-merge(object@bvlayerfort,object@datariver@data,by="id",all.x=TRUE,all.y=FALSE)
			object@bvlayerfort<-object@bvlayerfort[order(object@bvlayerfort$order),]
			colnames(object@bvlayerfort)[8]<-"abundance" # a renommer avec l'annee
			object@bvlayerfort$density<-object@bvlayerfort$abundance/object@bvlayerfort$riverarea
			
			
			#######################################################################################
			# ci dessous creation du spatialpoints fortified pour passer à ggplot
			# il faut transformer le jeu de données en jeu interprétable par ggplot2
			# pour point je récupère juste les latitudes et longitudes avec coordinates 
			# c'est beaucoup plus simple
			#######################################################################################			
			object@dataspfort<-cbind(coordinates(object@datasp),object@datasp@data)
			colnames(object@dataspfort)[1:2]<-c("long","lat")
			cat(str_c("object@bvlayerfort (rivieres) et object@dataspfort (points peche) prets a l'utilisation par ggplot2 \n"))
			if (!file.exists(str_c(datawd,"/dataEDAccm/graphiques/fond",secteur,".Rdata"))){
				fond<-get_map(location=rowMeans(bb),zoom=zoom,source = "google", maptype = 'satellite')
				save(fond,file=str_c(datawd,"/dataEDAccm/graphiques/fond",secteur,".Rdata"))
			} else load(file=str_c(datawd,"/dataEDAccm/graphiques/fond",secteur,".Rdata"))
			api_key<-"c7542bbfd6d64a05977489c38b739b2d"
#			fond<-get_map(location=rowMeans(bb),zoom=zoom,source = "cloudmade", maptype = 58916,api_key=api_key)
#			save(fond,file=str_c(datawd,"/dataEDAccm/graphiques/fondd",secteur,".Rdata"))
#			
			cat(str_c("background written in datawd,/dataEDAccm/graphiques/fond",secteur,".Rdata\n"))
			g<<-ggmap(fond)		
			cat(str_c("an object g (ggplot2) has been written in main environment you can start graphs by using ggplot (print(g))\n")
			) 
			return(object)
		})




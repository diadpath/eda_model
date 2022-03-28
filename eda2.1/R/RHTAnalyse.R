# RHTAnalyse.r  class for EDA
# to load data directly per sectors
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#' @title RHTAnalyse class
#' @author Céline Jouanin \email(celine.jouanin@@cemagref.fr) and Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot secteur="character" all the rht selected (France) or the uga of the rht selected for the analysis
#' @slot datarht="data.frame"
#' @slot nomdata="character"
#' @example object=new("RHTAnalyse")
#'object<-rht@data
setClass(Class="RHTAnalyse",
		representation=representation(secteur="character",datarht="data.frame",nomdata="character"),
		prototype=prototype())


#setValidity("BaseEdaRHTAnalyse",function(object)
#		{			
#			rep1=is.null(object)
#			return(ifelse(rep1 , TRUE ,"the data must be rht.Rdata"))	
#		})   

#' load method for RHTAnalyse
#' @note this method will load the data in dataEDArht/
#' @returnType object of class RHTAnalyse
#' @return RHTAnalyse
#' @author Céline Jouanin \email{celine.jouanin@@cemagref.fr}
#' for debug object<-rht
setMethod("loadrdata",signature=signature("RHTAnalyse"),definition=function(object) {
			file<-str_c(object@nomdata,".RData")
			path<-str_c(datawd,"/dataEDArht/",file)
			load(path)
			#stopifnot(exists(object@nomdata))
			object@datarht<-rht@data
			if(object@secteur!="France"){
				object@datarht<-object@datarht[object@datarht$uga%in%secteur,]
			}

			object@datarht<-chnamesrht(object@datarht)
			object@datarht<-analyse_distance_km(object@datarht)
			object@datarht<-analyse_uga(object@datarht)
			object@datarht<-analyse_regroupement_uga(object@datarht)
			object@datarht<-analyse_prop_clc_surfaceCLC(object@datarht)
			object@datarht<-exutoire(object@datarht)
			return(object)
		})


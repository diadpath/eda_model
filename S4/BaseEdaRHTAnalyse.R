# BaseEdaRHTAnalyse.r  class for EDA
# to load data directly per sectors
# 
# Author: Celine.Jouanin
###############################################################################

#' @title BaseEdaRHTAnalyse class 
#' @note daughter class of BaseEdaRHT
#' @author Céline Jouanin \email(celine.jouanin@@cemagref.fr) and Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot secteur="character" all the rht selected (France) or the uga of the rht selected for the analysis
#' @slot datarht="data.frame"
#' @example object=new("BaseEdaRHTAnalyse")
#'object<-rht@data
setClass(Class="BaseEdaRHTAnalyse",
		representation=representation(secteur="character",datarht="data.frame",nomdata="character"),
		prototype=prototype())


#setValidity("BaseEdaRHTAnalyse",function(object)
#		{			
#			rep1=is.null(object)
#			return(ifelse(rep1 , TRUE ,"the data must be rht.Rdata"))	
#		})   

#' load method for BaseEdaRHTAnalyse
#' @note this method will load the data in dataEDArht/
#' @returnType object of class BaseEdaRHTAnalyse
#' @return BaseEdaRHTAnalyse
#' @author Céline Jouanin \email{celine.jouanin@@cemagref.fr}
#' for debug object<-rht
setMethod("loadrdata",signature=signature("BaseEdaRHTAnalyse"),definition=function(object) {
			file<-str_c(object@nomdata,".Rdata")
			path<-str_c(datawd,"/dataEDArht/",file)
			load(path)
			stopifnot(exists(object@nomdata))
			object@datarht<-get(object@nomdata)@data
			if(object@secteur!="France"){
				object@datarht<-object@datarht[object@datarht$uga%in%secteur,]
			}
			source("EDARHT/analyse_22_data_functions.R")
			object@datarht<-chnamesrht(object@datarht)
			object@datarht<-analyse_distance_km(object@datarht)
			object@datarht<-analyse_2_fUGA(object@datarht)
			object@datarht<-analyse_2_uga(object@datarht)
			object@datarht<-analyse_prop_clc_surfaceCLC(object@datarht)
			return(object)
		})


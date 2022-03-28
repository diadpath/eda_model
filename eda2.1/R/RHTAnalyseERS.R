# RHTAnalyseERS.r  class for EDARHT  
# to load ERS data directly per sectors 
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################


#' @title RHTAnalyseERS class 
#' @note daughter class of BaseEdaRHT
#' @author Céline Jouanin \email(celine.jouanin@@cemagref.fr) and Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot secteur="character" all the rht selected (France) or the uga of the rht selected for the analysis
#' @slot dataers="data.frame"
#' @slot nomdata="character"
#' @example object=new("RHTAnalyseERS")
#'object<-ers_full
setClass(Class="RHTAnalyseERS",
		representation=representation(secteur="character",dataers="data.frame",nomdata="character"),
		prototype=prototype(),contains="RHTAnalyse")


#setValidity("BaseEdaRHTAnalyse",function(object)
#		{			
#			rep1=is.null(object)
#			return(ifelse(rep1 , TRUE ,"the data must be rht.Rdata"))	
#		})   

#' load method for RHTAnalyseERS
#' @note this method will load the data in dataEDArht/
#' @returnType object of class RHTAnalyseERS
#' @return RHTAnalyseERS
#' @author Céline Jouanin \email{celine.jouanin@@cemagref.fr}
#' for debug object<-ers_full
setMethod("loadrdata",signature=signature("RHTAnalyseERS"),definition=function(object) {
			file<-str_c(object@nomdata,".Rdata")
			path<-str_c(datawd,"/dataEDArht/",file)
			load(path)
			object@dataers<-ers_full
			if(object@secteur!="France"){
				object@dataers<-object@dataers[object@dataers$uga%in%secteur,]
			}
			return(object)
		})
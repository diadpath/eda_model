# BaseEdaRHTpatedebit.R class for EDARHT
# To integrate flow data
#
# EDA2.1 
# Created 21 mars 2012
# ONEMA, IAV, IRSTEA
# Author: Celine.Jouanin
###############################################################################

#' @title BaseEdaRHTpatedebit class 
#' @note daughter class of BaseEdaRHT
#' @author Céline Jouanin \email{celine.jouanin@@irstea.fr}
#' @slot data="data.frame" inherited from BaseEda these data will contain the river flow data
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema="character" the schema name of the table inherited from BaseEda
#' @slot zonegeo="character" the area of the rht selected for the analysis (should contain all sea outlets (wso_id corresponding to the area)
#' @slot datapatedebit="data.frame" the data the source of the pate data
#' @prkey the primary key of the table to load inherited from BaseEda
#' @example object=new("BaseEdaRHTpatedebit")
setClass(Class="BaseEdaRHTpatedebit",
		representation=representation(zonegeo="character",
				datapatedebit="data.frame") ,
		prototype=prototype(),
		contains="BaseEdaRHT")

setValidity("BaseEdaRHTpatedebit",function(object)
		{
			# todo develop if necessary	
		})   

#' load method for BaseEdaRHTpatedebit
#' loads the data to the datapatedebit slot
#' @note the table 
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Celine Jouanin \email{celine.jouanin@@irstea.fr}
#' for debug object<-baseEdaRHTpatedebit (from main_rht_result.R)
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb",signature=signature("BaseEdaRHTpatedebit"),definition=function(object) {
			# loading the data for the roe
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-baseODBCrht
			requete@select= "select * from rht.pate_debit_classe"
			requete@select<-gsub("\\n"," ",requete@select)
			requete@select<-gsub("\\t","",requete@select)
			requete@where="where a_conserver=TRUE"
			requete<-connect(requete) 
			object@datapatedebit<-requete@query
			#cat(paste("data from the pate file loaded:",nrow(object@datapatedebit),"lines\n"))
			return(object)
		})

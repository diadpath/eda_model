# BaseEdaCCMriversegmentsgeol.r  class for EDA
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################

#' @title BaseEdaCCMriversegmentsgeol class 
#' @note daughter class of BaseEdaCCMRiversegments
#' the joinschema should be processed ahead the class to contain all usefull informations
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot data="data.frame" inherited from BaseEda
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema="character" the schema name of the table inherited from BaseEda
#' @slot jointable="character" the table to join with the ccm inherited from BaseEdaCCM
#' @slot joinschema="character" the schema to join with the ccm inherited from BaseEdaCCM
#' @slot traveled_segments the vector of all segments traveled when getting upstream in the rivers inherited from BaseEdaCCM
#' @slot zonegeo="character" the area of the ccm selected for the analysis (should contain all sea outlets (wso_id corresponding to the area)
#' @slot datageol="data.frame" the data corresponding to geology

#' @prkey the primary key of the table to load inherited from BaseEda
#' @example object=new("BaseEdaCCMriversegmentsclc")
setClass(Class="BaseEdaCCMriversegmentsgeol",
		representation=representation(zonegeo="character",
				traveled_segments="vector",
				datageol="data.frame") ,
		prototype=prototype(),
		contains="BaseEdaCCMriversegments")


#' load method for BaseEdaCCMriversegmentsgeol , this method will load 
#' a table of joined data
#' @returnType Object of class BaseEdaCCMriversegmentsgeol
#' @return baseEdaCCMriversegmentsgeol
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-geol
#' 
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb",signature=signature("BaseEdaCCMriversegmentsgeol"),definition=function(object) {
			# loading the data for the clc schema
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-get(object@baseODBC)
			requete@select=  str_c(	" SELECT ", 
					"*",
					" FROM ",
					object@joinschema,".",object@jointable," r"			
			)
			requete@order_by=paste(" ORDER BY r.",object@prkey,sep="")
			requete<-connect(requete) 
			object@datageol<-requete@query
			cat(paste("data from the geol database loaded:",nrow(object@datageol),"lines\n"))
# loading the data from the riversegments
			return(object)
		})





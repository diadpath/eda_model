# BaseEdaCCMriversegmentstemp.R  class for EDA
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################

#' @title BaseEdaCCMriversegmentstemp class 
#' this class has slots similar to BaseEdaCCMriversegments but contains data for temperature also
#' @note daughter class of BaseEdaCCMRiversegments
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
#' @slot datatemp="data.frame" the data from the temperature schema
#' @prkey the primary key of the table to load inherited from BaseEda
#' @example object=new("BaseEdaCCMriversegmentsROE")
setClass(Class="BaseEdaCCMriversegmentstemp",
		representation=representation(
				datatemp="data.frame") ,
		prototype=prototype(),
		contains="BaseEdaCCMriversegments")

setValidity("BaseEdaCCMriversegmentstemp",function(object)
		{
			rep1=object@joinschema=="temperature"
			tx1="the joinschema should only be temperature"
			rep2=object@jointable=="tmp_ccm"|object@jointable=="tmx_ccm"|object@jointable=="tmn_ccm"
			tx2="the jointable should only one of tmp_ccm, tmx_ccm, tmn_ccm"
			return(ifelse(rep1 & rep2 , TRUE ,c(tx1,tx2)[!c(rep1,rep2)]))	
		})   

#' load method for BaseEdaCCMriversegmentstemp , this method will load the usefull layer from the database into data slot
#' but only for the geographical area selected (france) as the ccm is too big
#' will also load table of joined data
#' @note the table 
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-tmp
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb",signature=signature("BaseEdaCCMriversegmentstemp"),definition=function(object,silent,riversegments=TRUE) {
			# loading the data for the temperature schema
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-get(object@baseODBC)
			requete@silent<-silent
			requete@select=  paste(	" SELECT r.gid,j.*, r.the_geom FROM ",
					object@joinschema,".",object@jointable," j",				
					" RIGHT JOIN ",object@schema,".",object@table," r",
					" ON r.",object@prkey,"=j.",object@prkey, sep="")
			requete@where =paste("where wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"')",sep="")
			requete@order_by=paste(" ORDER BY r.",object@prkey,sep="")
			requete<-connect(requete) 
			object@datatemp<-requete@query
			cat(paste("data from the temperature database loaded:",nrow(object@datatemp),"lines\n"))
# loading the data from the riversegments
			if (riversegments){
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-get(object@baseODBC)
			requete@silent<-silent
			requete@order_by=paste("ORDER BY",object@prkey)
			requete@select=  paste("SELECT * FROM ", object@schema,".",object@table,sep="")
			requete@where =paste("where wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"')",sep="")
			requete<-connect(requete) 
			object@data<-requete@query
			cat(paste("data from the riversegments loaded:",nrow(object@data),"lines\n"))
			} else
				cat(paste("data from the riversegments not loaded : option riversegmentstemp=FALSE"))
			return(object)
		})
#

#' Method to calculate variables related to temperatures with the temperature database
#' this method just passes the column from the dataframe containing the joinded table
#' '
##' @returnType Object of class BaseEdaCCM#' 
#' @return BaseEdaCCM
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#'  pour la debug object<-tmp
setMethod("pass_joined_column",signature=signature("BaseEdaCCMriversegmentstemp"),definition=function(object,newcolnames) {
				# the two datasets must have exactly the same gid data
			if(!all(object@data$gid==object@datatemp$gid))	{
				stop("the keys of the two tables must match extacly")
			}		
			object@data[,newcolnames]<-object@datatemp[,newcolnames]
			return(object)
		})


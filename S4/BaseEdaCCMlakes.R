# BaseEdaCCMlakes.r  class for EDACCM
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################

#' @title BaseEdaCCMlakes class 
#' @note daughter class for working with the CCM database but only lakes
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot data="data.frame" inherited from BaseEda
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema="character" the schema name of the table inherited from BaseEda
#' @slot zonegeo="character" the area of the ccm selected for the analysis (should contain all sea outlets (wso_id corresponding to the area) inherited from BaseEdaCCM
#' @slot jointable="character" the table to join with the ccm inherited from BaseEdaCCM
#' @slot joinschema="character" the schema to join with the ccm inherited from BaseEdaCCM
#' @slot traveled_segments the vector of all segments traveled when getting upstream in the rivers inherited from BaseEdaCCM
#' @prkey the primary key of the table to load inherited from BaseEda
#' @example object=new("BaseEdaCCM")
setClass(Class="BaseEdaCCMlakes",representation=representation() ,
		prototype=prototype(traveled_segments=vector()),contains="BaseEdaCCM")

setValidity("BaseEdaCCMlakes",function(object)
		{
			rep1=object@table=="lakes"
			return(ifelse(rep1, TRUE ,"the table should only be lakes"))
		}   
)


setMethod("loaddb",signature=signature("BaseEdaCCMlakes"),definition=function(object) {
			# loading the data for the roe
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-get(object@baseODBC)
			requete@select=  paste("SELECT * FROM",
					object@joinschema,".",object@jointable," j",
					" RIGHT JOIN ",object@schema,".",object@table," r",
					" ON r.",object@prkey,"=j.",object@prkey, sep="")
			requete@where =paste("where wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"')",sep="")
			requete@order_by=paste(" GROUP BY r.", object@prkey," ORDER BY r.",object@prkey,sep="")
			requete<-connect(requete) 
			object@dataroe<-requete@query
			cat(paste("data from the roe loaded:",nrow(object@dataroe),"lines\n"))
			# loading the data from the riversegments
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-get(object@baseODBC)
			requete@order_by=paste("ORDER BY",object@prkey)
			requete@select=  paste("SELECT * FROM ", object@schema,".",object@table,sep="")
			requete@where =paste("where wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"')",sep="")
			requete<-connect(requete) 
			object@data<-requete@query
			cat(paste("data from the riversegments loaded:",nrow(object@data),"lines\n"))
			return(object)
		})


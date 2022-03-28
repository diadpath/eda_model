# BaseEdaCCMriversegmentsclc.r  class for EDA
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################

#' @title BaseEdaCCMriversegmentsclc class 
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
#' @slot dataclc="data.frame" the data from the clc

#' @prkey the primary key of the table to load inherited from BaseEda
#' @example object=new("BaseEdaCCMriversegmentsclc")
setClass(Class="BaseEdaCCMriversegmentsclc",
		representation=representation(zonegeo="character",
				traveled_segments="vector",
				dataclc="data.frame") ,
		prototype=prototype(),
		contains="BaseEdaCCMriversegments")

setValidity("BaseEdaCCMriversegmentsclc",function(object)
		{
			rep1=object@joinschema=="clc"
			tx1="the joinschema should only be clc"
			rep2=object@jointable=="surf_area_final"|object@jointable=="surf_area_final_spain"|object@jointable=="surf_area_ireland_final"|object@jointable=="surf_area_anglian_final"|object@jointable=="surf_area_meuse_final"
			tx2="the jointable should only be surf_area_final or surf_area_final_spain or surf_area_anglian_final or surf_area_ireland_final or surf_meuse_final"
			return(ifelse(rep1 & rep2 , TRUE ,c(tx1,tx2)[!c(rep1,rep2)]))	
		})   

#' load method for BaseEdaCCMriversegmentsclc , this method will load the usefull layer from the database into data slot
#' but only for the geographical area selected (france) as the ccm is too big
#' will also load table of joined data
#' @note the table 
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-clc
#' silent<-FALSE
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb",signature=signature("BaseEdaCCMriversegmentsclc"),definition=function(object,silent) {
			# loading the data for the clc schema
			requete<-new("RequeteODBCwhere")
			requete@silent<-silent
			requete@baseODBC<-get(object@baseODBC)
			requete@select=  paste(	" SELECT ", 
					"j.catchment_area ,",
					"j.artificial_surfaces_11_13 ,",
					"j.artificial_vegetated_14 ,",
					"j.arable_land_21 ,",
					"j.permanent_crops_22 ,",
					"j.pastures_23 ,",
					"j.heterogeneous_agricultural_24 ,",
					"j.forest_31 ,",
					"j.natural_32_33 ,",
					"j.wetlands_4 ,",
					"j.inland_waterbodies_51 ,",
					"j.marine_water_52 ,",
					"j.wso1_id  ",
					"FROM ",
					object@joinschema,".",object@jointable," j",				
					" RIGHT JOIN ",object@schema,".",object@table," r",
					" ON r.",object@prkey,"=j.",object@prkey, sep="")
			requete@where =paste("where wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"')",sep="")
			requete@order_by=paste(" ORDER BY r.",object@prkey,sep="")
			requete<-connect(requete) 
			object@dataclc<-requete@query
			cat(paste("data from the clc database loaded:",nrow(object@dataclc),"lines\n"))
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
		##' @returnType Object of class BaseEdaCCM#' 
#' @return BaseEdaCCMriversegmentsclc 
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#'  pour la debug object<-clc
setMethod("pass_joined_column",signature=signature("BaseEdaCCMriversegmentsclc"),definition=function(object,newcolnames) {
		# there are na's I don't know why ....
		#if(!all(object@data$gid==object@dataclc$gid))	{
		#	stop("the keys of the two tables must match extacly")
		#}		
			object@data[,newcolnames]<-object@dataclc[,newcolnames]
			return(object)
		})
		

#' upstream_area method for BaseEdaCCMriversegmentsclc 
#' this method will calculate the upstream area surface for the clc layer.
#' @note 
#' @param from=0 the first riversegment  where the program is run
#' @param to=nrow(object@dataclc) the last riversegment where the program is run
#' @param vect a vector of gid to be passed instead of from ... to
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-clc
#' silent<-FALSE
#' i=1
#' vect=NULL
setMethod("upstream_area",signature=signature("BaseEdaCCMriversegmentsclc"),definition=function(object,silent,from=1,to=nrow(object@dataclc),vect=NULL) {
			requete<-new("RequeteODBCwhere")
			requete@silent<-silent
			requete@open=TRUE
			requete@baseODBC<-get(object@baseODBC)
			progres<-winProgressBar(title = "progression noeuds",
					label = paste("progression",
							min = 0,
							max = 1), 
					initial = 0,
					width = 400)
# below idea not working the sources but not always provided (?? error ??)
# so I'm using a request where I search riversegments with a segment upstream
			requete@select=paste("select distinct on (rs.wso1_id) rs.wso1_id  from ccm21.riversegments rs ",
					"inner join ccm21.riversegments rup on rup.tonode=rs.fromnode ",
					"where rs.wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"') ",
					"order by wso1_id;",sep="")
			requete<-connect(requete)
			# I need the same order in the tables
			stopifnot(all(object@dataclc$wso1_id==object@data$wso1_id))
			# segments with a segment uptream
			segwup=requete@query$wso1_id # a vector
			the_wso1_ids=object@dataclc$wso1_id
			the_gids=object@data$gid
			mtch=the_wso1_ids%in%segwup # segments with an upstream segment
			# case when a vector is passed :
			if (!is.null(vect)) {
				the_wso1_ids=vect
				from=1
				to=length(segwup)
				mtch=vect%in%segwup
			}
			for (i in from:to){
				setWinProgressBar(progres,
						i/to,
						label = paste("lev=",i,"/",to))			
				wso1_id=the_wso1_ids[i] # identifier of the riversegment	
				gid=the_gids[i]
				# for some unknown reason, there seems to be some NA 
				if (!is.na(gid)&!is.na(wso1_id)&mtch[i]){
					#stopifnot(object@dataclc$wso1_id[i]==object@data$wso1_id[i])
					requete@select<-paste(
							"select sum(catchment_area) as up_catchment_area,",
							"sum(artificial_surfaces_11_13) as up_art_11_13,",
							"sum(artificial_vegetated_14) as up_art_14,",
							"sum(arable_land_21) as up_arable_21,",
							"sum(permanent_crops_22) as up_permcrop_22,",
							"sum(pastures_23) as up_pastures_23,",
							"sum(heterogeneous_agricultural_24) as up_hetagr_24,",
							"sum(forest_31) as up_forest_31,",
							"sum(natural_32_33) as up_natural_32_33,",
							"sum(wetlands_4) as up_wetlands_4,",
							"sum(inland_waterbodies_51) as up_inwat_51,",
							"sum(marine_water_52) as up_marwat_52 ",
							"from ",object@joinschema,".",object@jointable,sep="")
					requete@where=paste("where  wso1_id IN (select ccm21.upstream_segments2(",wso1_id,"));",sep="")
					requete<-connect(requete)
					requete@query[is.na(requete@query)]<-0
					dat<-paste("(",paste(requete@query,collapse=","),")",sep="")
					cat(paste(dat,"\n"))
					requete@select<-paste(
							"UPDATE ccm21.riversegments SET (",
							"up_catchment_area,",
							"up_art_11_13,",
							"up_art_14,",
							"up_arable_21,",
							"up_permcrop_22,",
							"up_pasture_23,",
							"up_hetagr_24,",
							"up_forest_31,",
							"up_natural_32_33,",
							"up_wetlands_4,",
							"up_inwat_51,",
							"up_marwat_52) = ",
							dat) 
					requete@where=paste("WHERE wso1_id =",wso1_id,sep="")	
					requete<-connect(requete)                                                                 
				} else {
					cat("up\n")
				}
			}
			odbcCloseAll()
			close(progres)
		})
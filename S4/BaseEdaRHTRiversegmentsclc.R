# BaseEdaRHTriversegmentsclc.r  class for EDA
#  Author: celine
###############################################################################

#' @title BaseEdaRHTriversegmentsclc class 
#' @note daughter class of BaseEdaRHTRiversegments
#' the joinschema should be processed ahead the class to contain all usefull informations
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot data="data.frame" inherited from BaseEda
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema="character" the schema name of the table inherited from BaseEda
#' @slot jointable="character" the table to join with the rht inherited from BaseEdaRHT
#' @slot joinschema="character" the schema to join with the rht inherited from BaseEdaRHT
#' @slot traveled_segments the vector of all segments traveled when getting upstream in the rivers inherited from BaseEdaRHT
#' @slot zonegeo="character" the area of the rht selected for the analysis (should contain all sea outlets (wso_id corresponding to the area)
#' @slot dataclc="data.frame" the data from the clc

#' @prkey the primary key of the table to load inherited from BaseEda
#' @example object=new("BaseEdaRHTriversegmentsclc")
setClass(Class="BaseEdaRHTriversegmentsclc",
		representation=representation(zonegeo="character",
				traveled_segments="vector",
				dataclc="data.frame") ,
		prototype=prototype(),
		contains="BaseEdaRHTriversegments")

setValidity("BaseEdaRHTriversegmentsclc",function(object)
		{
			rep1=object@joinschema=="clc"
			tx1="the joinschema should only be clc"
			rep2=object@jointable=="area_clc"|object@jointable=="uparea_clc"
			tx2="the jointable should only be area_clc or uparea_clc"
			return(ifelse(rep1 & rep2 , TRUE ,c(tx1,tx2)[!c(rep1,rep2)]))	
		})   

#' load method for BaseEdaRHTriversegmentsclc , this method will load the usefull layer from the database into data slot
#' but only for the geographical area selected (france) as the rht is too big
#' will also load table of joined data
#' @note the table 
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-clc
#' silent<-FALSE
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb",signature=signature("BaseEdaRHTriversegmentsclc"),definition=function(object,silent) {
			# loading the data for the clc schema
			requete<-new("RequeteODBCwhere")
			requete@silent<-silent
			requete@baseODBC<-get(object@baseODBC)
			requete@select=  paste(	" SELECT ", 
					"j.reach_number ,",
					"j.catchment_area ,",
					"j.art_111+j.art_112+j.art_121+j.art_122+j.art_123+j.art_124+j.art_131+j.art_132+j.art_133 as artificial_surfaces_11_13 ,",
					"j.art_141+j.art_142 as artificial_vegetated_14 ,",
					"j.arable211+j.arable_212 as arable_land_21 ,",
					"j.permcrop_221+j.permcrop_222+j.permcrop_223 as permanent_crops_22 ,",
					"j.pasture_231 as pastures_23 ,",
					"j.hetagr_241+j.hetagr_242+j.hetagr_243+j.hetagr_244 as heterogeneous_agricultural_24 ,",
					"j.forest_311+j.forest_312+j.forest_313 as forest_31 ,",
					"j.natural_321+j.natural_322+j.natural_323+j.natural_324+j.natural_331+j.natural_332+j.natural_333+j.natural_334+j.natural_335 as natural_32_33 ,",
					"j.wetlands_411+j.wetlands_412+j.wetlands_421+j.wetlands_422+j.wetlands_423 as wetlands_4 ,",
					"j.inwat_511+j.inwat_512 as inland_waterbodies_51 ,",
					"j.marwat_521+j.marwat_522+j.marwat_523 as marine_water_52 ,",
					"j.wso1_id  ",
					"FROM ",
					object@joinschema,".",object@jointable," j",				
					" RIGHT JOIN ",object@schema,".",object@table," r",
					" ON r.",object@prkey,"=j.",object@prkey, sep="")
			requete@where =paste("where id_drain in (select id_drain from europe.wso where area='",object@zonegeo,"')",sep="")
			requete@order_by=paste(" ORDER BY r.",object@prkey,sep="")
			requete<-connect(requete) 
			object@dataclc<-requete@query
			cat(paste("data from the clc database loaded:",nrow(object@dataclc),"lines\n"))
# loading the data from the riversegments
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-get(object@baseODBC)
			requete@order_by=paste("ORDER BY",object@prkey)
			requete@select=  paste("SELECT * FROM ", object@schema,".",object@table,sep="")
			requete@where =paste("where id_drain in (select id_drain from europe.wso where area='",object@zonegeo,"')",sep="")
			requete<-connect(requete) 
			object@data<-requete@query
			cat(paste("data from the riversegments loaded:",nrow(object@data),"lines\n"))
			return(object)
		})
		##' @returnType Object of class BaseEdaRHT#' 
#' @return BaseEdaRHTriversegmentsclc 
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#'  pour la debug object<-clc
		setMethod("pass_joined_column",signature=signature("BaseEdaRHTriversegmentsclc"),definition=function(object,newcolnames) {
					# there are na's I don't know why ....
					#if(!all(object@data$gid==object@dataclc$gid))	{
					#	stop("the keys of the two tables must match extacly")
					#}		
					object@data[,newcolnames]<-object@dataclc[,newcolnames]
					return(object)
				})
		
#Ci-dessous les données sont déjà calculées dans clc2000.uparea_clc
##' upstream_area method for BaseEdaRHTriversegmentsclc 
##' this method will calculate the upstream area surface for the clc layer.
##' @note 
##' @param from=0 the first riversegment  where the program is run
##' @param to=nrow(object@dataclc) the last riversegment where the program is run
##' @param vect a vector of gid to be passed instead of from ... to
##' @returnType Object of class BaseEda
##' @return BaseEda
##' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
##' for debug object<-clc
##' silent<-FALSE
##' i=1
##' vect=NULL
#setMethod("upstream_area",signature=signature("BaseEdaRHTriversegmentsclc"),definition=function(object,silent,from=1,to=nrow(object@dataclc),vect=NULL) {
#			requete<-new("RequeteODBCwhere")
#			requete@silent<-silent
#			requete@open=TRUE
#			requete@baseODBC<-get(object@baseODBC)
#			progres<-winProgressBar(title = "progression noeuds",
#					label = paste("progression",
#							min = 0,
#							max = 1), 
#					initial = 0,
#					width = 400)
## below idea not working the sources but not always provided (?? error ??)
## so I'm using a request where I search riversegments with a segment upstream
#			requete@select=paste("select distinct on (rs.id_drain) rs.id_drain  from rht.rht rs ",
#					"inner join rht.rht rup on rup.tnode=rs.fnode ",
#					"where rs.id_drain in (select id_drain from europe.id_drain where area='",object@zonegeo,"') ",
#					"order by gid;",sep="")
#			requete<-connect(requete)
#			# segments with a segment uptream
#			segwup=requete@query$gid # a vector
#			the_gids=object@dataclc$gid
#			mtch=the_gids%in%segwup
#			# case when a vector is passed :
#			if (!is.null(vect)) {
#				the_gids=vect
#				from=1
#				to=length(segwup)
#				mtch=vect%in%segwup
#			}
#			for (i in from:to){
#				setWinProgressBar(progres,
#						i/to,
#						label = paste("lev=",i,"/",to))			
#					gid=the_gids[i] # identifier of the riversegment	
#				# for some unknown reason, there seems to be some NA 
#				if (!is.na(gid)&mtch[i]){
#					#stopifnot(object@dataclc$gid[i]==object@data$gid[i])
#					requete@select<-paste(
#							"select sum(catchment_area) as up_catchment_area,",
#							"sum(artificial_surfaces_11_13) as up_art_11_13,",
#							"sum(artificial_vegetated_14) as up_art_14,",
#							"sum(arable_land_21) as up_arable_21,",
#							"sum(permanent_crops_22) as up_permcrop_22,",
#							"sum(pastures_23) as up_pastures_23,",
#							"sum(heterogeneous_agricultural_24) as up_hetagr_24,",
#							"sum(forest_31) as up_forest_31,",
#							"sum(natural_32_33) as up_natural_32_33,",
#							"sum(wetlands_4) as up_wetlands_4,",
#							"sum(inland_waterbodies_51) as up_inwat_51,",
#							"sum(marine_water_52) as up_marwat_52 ",
#							"from ",object@joinschema,".",object@jointable,sep="")
#					requete@where=paste("where  gid IN (select rht.upstream_segments(",gid,"));",sep="")
#					requete<-connect(requete)
#					requete@query[is.na(requete@query)]<-0
#					dat<-paste("(",paste(requete@query,collapse=","),")",sep="")
#					cat(paste(dat,"\n"))
#					requete@select<-paste(
#							"UPDATE rht.riversegments SET (",
#							"up_catchment_area,",
#							"up_art_11_13,",
#							"up_art_14,",
#							"up_arable_21,",
#							"up_permcrop_22,",
#							"up_pasture_23,",
#							"up_hetagr_24,",
#							"up_forest_31,",
#							"up_natural_32_33,",
#							"up_wetlands_4,",
#							"up_inwat_51,",
#							"up_marwat_52) = ",
#							dat) 
#					requete@where=paste("WHERE gid =",gid,sep="")	
#					requete<-connect(requete)                                                                 
#				} else {
#					cat("up\n")
#				}
#			}
#			odbcCloseAll()
#			close(progres)
#		})
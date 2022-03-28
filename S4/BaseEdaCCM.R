# BaseEdaCCM.r  class for EDACCM
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: cedric
###############################################################################

#' @title BaseEdaCCM class 
#' @note daughter class for working with the CCM database
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot data="data.frame" inherited from BaseEda
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema="character" the schema name of the table inherited from BaseEda
#' @slot zonegeo="character" the area of the ccm selected for the analysis (should contain all sea outlets (wso_id corresponding to the area) 
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot jointable="character" the table to join with the ccm
#' @slot joinschema="character" the schema to join with the ccm
#' @slot traveled_segments the vector of all segments traveled when getting upstream in the rivers

#' @example object=new("BaseEdaCCM")
setClass(Class="BaseEdaCCM",representation=representation(zonegeo="character",traveled_segments="vector",joinschema="character", jointable="character") ,
	prototype=prototype(traveled_segments=vector(),
		joinschema=character(length=1),
		jointable=character(length=1)),contains="BaseEda")

#setValidity("BaseEdaCCM",function(object)
#	{
#	  
#	  rep1=object@schema=="ccm21"
#	  tx1="You should be using the ccm21 schema"
#	  rep2=length(object@zonegeo)==1
#	  tx2="length of zonegeo should be 1"
#	  rep3=length(object@joinschema)==1
#	  tx3="length of joinschema should be 1"
#	  rep4=length(object@jointable)==1
#	  tx4="length of jointable should be 1"			
#	  return(ifelse(rep1&rep2&rep3&rep4 , TRUE ,c(tx1,tx2,tx3,tx4)[!c(rep1,rep2,rep3,rep4)]))
#	}   
#)

#' load method for EDACCM , this method will load the usefull layer from the database into data slot
#' but only for the geographical area selected (france) as the ccm is too big
#' @note this methods overrules the method of BaseEda.R
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-ccm
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb",signature=signature("BaseEdaCCM"),definition=function(object) {
	  requete<-new("RequeteODBCwhere")
	  requete@baseODBC<-get(object@baseODBC)
	  requete@order_by=paste("ORDER BY",object@prkey)
	  requete@select=  paste("SELECT * FROM ", object@schema,".",object@table,sep="")
	  requete@where =paste("where wso1_id in (select wso1_id from europe.wso1 where area='",object@zonegeo,"')",sep="")
	  requete<-connect(requete) 
	  object@data<-requete@query
	  return(object)
	})

#' load method for EDACCM , this method will load additional data from the catchment table
#' and replace the dataset with it, as it is much longer, it is not necessary when trying to integrate data from
#' other sets
#' @parm table the table to load the data from
#' @parm column_names the names of the column to get from the table
#' @parm pivot the key for the query
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-ccm
# 

#TODO Cédric, maybe we can change this method, because here we integrate also data from Anglian and WRBD and 
#we don't need these data to use Basque country for example
#we must select it only if we use secteur= Anglian or secteur=Western
# OK waiting for this changes for elvira are marqued with -- cedric 10/05/2012
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb_all",signature=signature("BaseEdaCCM"),definition=function(object) {
	  requete<-new("RequeteODBCwhere")
	  requete@baseODBC<-get(object@baseODBC)
	  requete@order_by=paste("ORDER BY",object@prkey)
	  requete@select=  "select r.gid,
		  r.wso1_id,
		  r.wso_id,
		  r.rvr_id,
		  r.fromnode,
		  r.tonode,
		  r.strahler,
		  r.shree,
		  r.scheid,
		  r.pfafstette,
		  r.nextdownid,
		  r.length,
		  r.cum_len,
		  r.drain_km2,
		  r.alt_gradie,
		  r.shape_leng,
		  cum_len_sea,
		  distance_source,
		  distance_relative,
		  c_height,
		  c_score,
		  nbdams,
		  cs_height,
		  cs_nbdams,
		  cs_score,
		  winter,
		  summer,
		  c.strahler as strahlermax,
		  c.area_km2,
		  c.elev_mean,
		  c.slope_mean,
		  c.rain_mean,
		  c.temp_mean,
		  name,
		  area_cd,
		  r.catchment_area,
		  artificial_surfaces_11_13 as art_11_13,
		  artificial_vegetated_14 as art_14,
		  arable_land_21 as arable_21,
		  permanent_crops_22 as permcrop_22,
		  pastures_23 as pasture_23,
		  heterogeneous_agricultural_24 as hetagr_24,
		  forest_31 as forest_31,
		  natural_32_33 as natural_32_33,
		  wetlands_4,
		  inland_waterbodies_51 as inwat_51,
		  marine_water_52 as marwat_52,
		  up_catchment_area,
		  up_art_11_13,
		  up_art_14,
		  up_arable_21,
		  up_permcrop_22,
		  up_pasture_23,
		  up_hetagr_24,
		  up_forest_31,
		  up_natural_32_33,
		  up_wetlands_4,
		  up_inwat_51,
		  up_marwat_52,
		  up_area,
		  w1.area as uga,
		  c.area,
		  r.c_area,
		  e.ecoregion,
		  --mean_width as anglian_width,
		  measered_wetted_width as western_width,	
		  non_calc_surf ,
 		  very_calc_surf,
 		  mod_calc_surf		
		  from ccm21.riversegments r
		  left join ccm21.catchments c on r.wso1_id=c.wso1_id
		  left join ccm21.seaoutlets s on s.wso_id=r.wso_id
		  left join ecoregion2003.wso1 e on r.wso1_id=e.wso1_id
	      left join europe.wso1 w1 on r.wso1_id=w1.wso1_id
		  --left join anglian.ccm_width a on r.wso1_id=a.wso1_id
		  --left join wrbd.width w on r.wso1_id=w.wso1_id
		  left join wrbd.ccm_width_final w on r.wso1_id=w.wso1_id
          "
	  requete@where =paste("where r.wso1_id in (select wso1_id from europe.wso1 where area='",object@zonegeo,"')",sep="")
	  requete<-connect(requete) 
	  object@data<-requete@query
	  return(object)
	})



#' exportshape for BaseEdaccm
#' @note create a txt script for shp2pgsql and returns the shape corresponding to the whole area
#' the ara must be entered in europe.wso1
#' @returnType Object of class BaseEdapate
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}, Celine Jouanin \email{celine.jouanin@@irstea.fr}
#' for debug object<-ccm 
#'  area<-"Ireland"
setMethod("exportshape",signature=signature("BaseEdaCCM"),definition=function(object,host="localhost",area=NULL){
	  #calcul du drain mer
	  if (is.null(area)) area<-object@zonegeo
	  bvnom<-substr(area,1,3)
	  path<-str_c(shpwd,bvnom)
	  sql<-str_c("select wso1_id,ST_transform(ST_SimplifyPreserveTopology(the_geom,50),4326) as the_geom from ccm21.riversegments where wso1_id in (select wso1_id from europe.wso1 where area='",area,"');")
	  cmd<-str_c("pgsql2shp -f $",path,"$ -h ",host," -p 5432 -u postgres -g the_geom -r -k eda2 $", sql,"$")
	  cat( "commande to lauch in a dos console : remplace $ by doublequote and remove quotes at the beginning and in the end :\n")
	  cat(cmd)
	  return(invisible(NULL))
	})		
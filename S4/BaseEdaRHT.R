# BaseEdaRHT.r  class for EDARHT
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin, Cédric Briand
###############################################################################

#' @title BaseEdaRHT class 
#' @note daughter class for working with the RHT database
#' @author Celine Jouanin, Cédric Briand
#' @slot data="data.frame" inherited from BaseEda
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema="character" the schema name of the table inherited from BaseEda
#' @slot zonegeo="character" the area of the ccm selected for the analysis (should contain all sea outlets (wso_id corresponding to the area) 
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot jointable="character" the table to join with the rht
#' @slot joinschema="character" the schema to join with the rht
#' @slot traveled_segments the vector of all segments traveled when getting upstream in the rivers

#' @example object=new("BaseEdaRHT")
setClass(Class="BaseEdaRHT",representation=representation(zonegeo="character",traveled_segments="vector",joinschema="character", jointable="character") ,
		prototype=prototype(traveled_segments=vector(),
				joinschema=character(length=1),
				jointable=character(length=1)),contains="BaseEda")

setValidity("BaseEdaRHT",function(object)
		{
			
			rep1=object@schema=="rht"
			tx1="You should be using the rht schema"
			rep2=length(object@zonegeo)==1
			tx2="length of zonegeo should be 1"
			rep3=length(object@joinschema)==1
			tx3="length of joinschema should be 1"
			rep4=length(object@jointable)==1
			tx4="length of jointable should be 1"			
			return(ifelse(rep1&rep2&rep3&rep4 , TRUE ,c(tx1,tx2,tx3,tx4)[!c(rep1,rep2,rep3,rep4)]))
		}   
)

#' load method for EDARHT , this method will load the usefull layer from the database into data slot
#' @note this methods overrules the method of BaseEda.R
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-rht
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb",signature=signature("BaseEdaRHT"),definition=function(object) {
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-get(object@baseODBC)
			requete@order_by=paste("ORDER BY",object@prkey)
			requete@select=  paste("SELECT * FROM ", object@schema,".",object@table,sep="")
			if (object@zonegeo!="France"){
			requete@where =paste("where id_drain in (select id_drain from uga2010.id_drain where uga='",object@zonegeo,"')",sep="")
			} else {
			requete@where=""	
			}
			t1<-Sys.time()
			requete<-connect(requete) 
			cat(paste("time for query (mins)",round(difftime(Sys.time(),t1,units="mins"),1)))
			object@data<-requete@query
			return(object)
		})

#' load method for EDARHT , this method will load additional data from the catchment table
#' and replace the dataset with it, as it is much longer, it is not necessary when trying to integrate data from
#' other sets
#' @parm table the table to load the data from
#' @parm column_names the names of the column to get from the table
#' @parm pivot the key for the query
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @note En fin de fonction les lignes commentées correspondent au cas ou le lien RODBC ne renvoyait rien au delà de 100000 lignes
#' for debug object<-rht
# 

#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb_all",signature=signature("BaseEdaRHT"),definition=function(object) {
			
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-get(object@baseODBC)
			requete@order_by=paste("ORDER BY",object@prkey) 
			#--rhtvs2.gid,
			#--attributs_rht_fev_2011_vs2.noncalc, 
			#--attributs_rht_fev_2011_vs2.region_csp, 
			#--attributs_rht_fev_2011_vs2.surf_bvicinf, 
			#--attributs_rht_fev_2011_vs2.surf_bvicsup, 
#					--attributs_rht_fev_2011_vs2.penteicinf, 
#					--attributs_rht_fev_2011_vs2.penteicsup, 
			#--attributs_rht_fev_2011_vs2.minqmxicinf, 
#					--attributs_rht_fev_2011_vs2.minqmx, 
#					--attributs_rht_fev_2011_vs2.minqmxicsup, 
#					--attributs_rht_fev_2011_vs2.module_icinf, 
			#--attributs_rht_fev_2011_vs2.module_icsup, 
			#		--attributs_rht_fev_2011_vs2.licinf, 
			#--attributs_rht_fev_2011_vs2.licsup, 
			#		--attributs_rht_fev_2011_vs2.hicinf, 
			#--attributs_rht_fev_2011_vs2.hicsup, 
			#		--attributs_rht_fev_2011_vs2.pesp_ang,
			requete@select=  			
					"SELECT 
					rhtvs2.id_drain, 
					rhtvs2.length, 
					rhtvs2.fnode, 
					rhtvs2.tnode,
					rhtvs2.nextdownid, 
					rhtvs2.noeudmer,
					rhtvs2.noeudsource,
					rhtvs2.cumnbbar,
					rhtvs2.dmer,
					rhtvs2.dsource,
					rhtvs2.id_drainmer,
					rhtvs2.chemin,
					attributs_rht_fev_2011_vs2.tjan_moy, 
					attributs_rht_fev_2011_vs2.tjuil_moy, 					
					attributs_rht_fev_2011_vs2.d_source, 
					attributs_rht_fev_2011_vs2.altitude, 
					attributs_rht_fev_2011_vs2.sfbvu, 
					attributs_rht_fev_2011_vs2.strahler, 
					attributs_rht_fev_2011_vs2.surf_bv, 
					attributs_rht_fev_2011_vs2.pente, 
					attributs_rht_fev_2011_vs2.module, 					
					attributs_rht_fev_2011_vs2.l, 					
					attributs_rht_fev_2011_vs2.h, 					
					area_clc.catchment_area, 
					uparea_clc.up_area,
					area_clc.art_111+area_clc.art_112+area_clc.art_121+area_clc.art_122+area_clc.art_123+area_clc.art_124+area_clc.art_131+area_clc.art_132+area_clc.art_133 as artificial_surfaces_11_13,
					area_clc.art_141+area_clc.art_142 as artificial_vegetated_14,
					area_clc.arable_211+area_clc.arable_212 as arable_land_21,
					area_clc.permcrop_221+area_clc.permcrop_222+area_clc.permcrop_223 as permanent_crops_22,
					area_clc.pasture_231 as pastures_23,
					area_clc.hetagr_241+area_clc.hetagr_242+area_clc.hetagr_243+area_clc.hetagr_244 as heterogeneous_agricultural_24,
					area_clc.forest_311+area_clc.forest_312+area_clc.forest_313 as forest_31,
					area_clc.natural_321+area_clc.natural_322+area_clc.natural_323+area_clc.natural_324+area_clc.natural_331+area_clc.natural_332+area_clc.natural_333+area_clc.natural_334+area_clc.natural_335 as natural_32_33,
					area_clc.wetlands_411+area_clc.wetlands_412+area_clc.wetlands_421+area_clc.wetlands_422+area_clc.wetlands_423 as wetlands_4,
					area_clc.inwat_511+area_clc.inwat_512 as inland_waterbodies_51,
					area_clc.marwat_521+area_clc.marwat_522+area_clc.marwat_523 as marine_water_52,
					uparea_clc.art_111+uparea_clc.art_112+uparea_clc.art_121+uparea_clc.art_122+uparea_clc.art_123+uparea_clc.art_124+uparea_clc.art_131+uparea_clc.art_132+uparea_clc.art_133 as up_artificial_surfaces_11_13,
					uparea_clc.art_141+uparea_clc.art_142 as up_artificial_vegetated_14,
					uparea_clc.arable_211+uparea_clc.arable_212 as up_arable_land_21,
					uparea_clc.permcrop_221+uparea_clc.permcrop_222+uparea_clc.permcrop_223 as up_permanent_crops_22,
					uparea_clc.pasture_231 as up_pastures_23,
					uparea_clc.hetagr_241+uparea_clc.hetagr_242+uparea_clc.hetagr_243+uparea_clc.hetagr_244 as up_heterogeneous_agricultural_24,
					uparea_clc.forest_311+uparea_clc.forest_312+uparea_clc.forest_313 as up_forest_31,
					uparea_clc.natural_321+uparea_clc.natural_322+uparea_clc.natural_323+uparea_clc.natural_324+uparea_clc.natural_331+uparea_clc.natural_332+uparea_clc.natural_333+uparea_clc.natural_334+uparea_clc.natural_335 as up_natural_32_33,
					uparea_clc.wetlands_411+uparea_clc.wetlands_412+uparea_clc.wetlands_421+uparea_clc.wetlands_422+uparea_clc.wetlands_423 as up_wetlands_4,
					uparea_clc.inwat_511+uparea_clc.inwat_512 as up_inland_waterbodies_51,
					uparea_clc.marwat_521+uparea_clc.marwat_522+uparea_clc.marwat_523 as up_marine_water_52,
					crosstab_rhtvs2.cs_nbdams,
					crosstab_rhtvs2.cs_height,
					crosstab_rhtvs2.cs_heightp,
					crosstab_rhtvs2.cs_heightp08,
					crosstab_rhtvs2.cs_heightp12,
					crosstab_rhtvs2.cs_heightp15,
					crosstab_rhtvs2.cs_heightp2,
					id_drain_uga.uga,
					noeudmer.zonegeo					
					FROM rht.rhtvs2 
					LEFT JOIN rht.attributs_rht_fev_2011_vs2 on rhtvs2.id_drain = attributs_rht_fev_2011_vs2.id_drain
					LEFT JOIN rht.noeudmervs2 as noeudmer on rhtvs2.id_drain = noeudmer.id_drain
					LEFT JOIN clc2000.area_clc on rhtvs2.id_drain = area_clc.reach_number 
					LEFT JOIN clc2000.uparea_clc on rhtvs2.id_drain = uparea_clc.reach_number
					LEFT JOIN rht.crosstab_rhtvs2 on crosstab_rhtvs2.id_drain = rhtvs2.id_drain
					LEFT JOIN uga2010.id_drain_uga on rhtvs2.id_drain = id_drain_uga.id_drain"
			requete@select<-gsub("\\n"," ",requete@select)
			requete@select<-gsub("\\t","",requete@select)
			# pour éviter une requète en plus, on teste si le chargement concerne toute la France ou seulement un secteur
			if (object@zonegeo!="France"){
			requete@where =paste("where r.id_drain in (select id_drain from uga2010.id_drain_uga where uga='",object@zonegeo,"')",sep="")
			t1<-Sys.time()
			requete<-connect(requete) 
			object@data<-requete@query
			} else {
			requete@open<-TRUE
			t1<-Sys.time()
			requete<-connect(requete)
			object@data<-requete@query
			odbcCloseAll()
			# si replante chez cedric
#			requete@open<-TRUE
#			requete@where ="where rhtvs2.gid <100000"
#			t1<-Sys.time()
#			requete<-connect(requete)
#			object@data<-requete@query
#			requete@where ="where rhtvs2.gid >=100000"
#			requete<-connect(requete)
#			odbcCloseAll() 
#			object@data<-rbind(object@data,requete@query)
			}
			
			cat(paste("time for query (mins)",round(difftime(Sys.time(),t1,units="mins"),1)))
			return(object)
		})
		
#rhtvs2_hydrographie_surfacique.surface as surface_hydro,
#rhtvs2_hydrographie_surfacique.a_conserver as a_conserver_surf,
#LEFT JOIN rht.rhtvs2_hydrographie_surfacique on rhtvs2.id_drain = rhtvs2_hydrographie_surfacique.id_drain

		
#		area_clc.art_111, 
#		area_clc.art_112, 
#		area_clc.art_121, 
#		area_clc.art_122, 
#		area_clc.art_124, 
#		area_clc.art_123, 
#		area_clc.art_131, 
#		area_clc.art_132, 
#		area_clc.art_133, 
#		area_clc.art_141, 
#		area_clc.art_142, 
#		area_clc.arable_211, 
#		area_clc.arable_212, 
#		area_clc.arable_213, 
#		area_clc.permcrop_221, 
#		area_clc.permcrop_222, 
#		area_clc.permcrop_223, 
#		area_clc.pasture_231, 
#		area_clc.hetagr_241, 
#		area_clc.hetagr_242, 
#		area_clc.hetagr_243, 
#		area_clc.hetagr_244, 
#		area_clc.forest_311, 
#		area_clc.forest_312, 
#		area_clc.forest_313, 
#		area_clc.natural_321, 
#		area_clc.natural_322, 
#		area_clc.natural_323, 
#		area_clc.natural_324, 
#		area_clc.natural_331, 
#		area_clc.natural_332, 
#		area_clc.natural_333, 
#		area_clc.natural_334, 
#		area_clc.natural_335, 
#		area_clc.wetlands_411, 
#		area_clc.wetlands_412, 
#		area_clc.wetlands_421, 
#		area_clc.wetlands_422, 
#		area_clc.wetlands_423, 
#		area_clc.inwat_512, 
#		area_clc.inwat_511, 
#		area_clc.marwat_521, 
#		area_clc.marwat_522, 
#		area_clc.marwat_523, 
#		uparea_clc.marwat_523 as upmarwat_523, 
#		uparea_clc.marwat_522 as upmarwat_522, 
#		uparea_clc.marwat_521 as upmarwat_521, 
#		uparea_clc.inwat_512 as upinwat_512, 
#		uparea_clc.inwat_511 as upinwat_511, 
#		uparea_clc.wetlands_423 as upwetlands_423, 
#		uparea_clc.wetlands_422 as upwetlands_422, 
#		uparea_clc.wetlands_421 as upwetlands_421, 
#		uparea_clc.wetlands_412 as upwetlands_412, 
#		uparea_clc.wetlands_411 as upwetlands_411, 
#		uparea_clc.natural_335 as upnatural_335, 
#		uparea_clc.natural_334 as upnatural_334, 
#		uparea_clc.natural_333 as upnatural_333, 
#		uparea_clc.natural_332 as upnatural_332, 
#		uparea_clc.natural_331 as upnatural_331, 
#		uparea_clc.natural_324 as upnatural_324, 
#		uparea_clc.natural_322 as upnatural_322, 
#		uparea_clc.natural_323 as upnatural_323, 
#		uparea_clc.natural_321 as upnatural_321, 
#		uparea_clc.forest_313 as upforest_313, 
#		uparea_clc.forest_312 as upforest_312, 
#		uparea_clc.forest_311 as upforest_311, 
#		uparea_clc.hetagr_244 as uphetagr_244, 
#		uparea_clc.hetagr_243 as uphetagr_243, 
#		uparea_clc.hetagr_242 as uphetagr_242, 
#		uparea_clc.hetagr_241 as uphetagr_241, 
#		uparea_clc.pasture_231 as uppasture_231, 
#		uparea_clc.permcrop_223 as uppermcrop_223, 
#		uparea_clc.permcrop_222 as uppermcrop_222, 
#		uparea_clc.permcrop_221 as uppermcrop_221, 
#		uparea_clc.arable_213 as uparable_213, 
#		uparea_clc.arable_212 as uparable_212, 
#		uparea_clc.arable_211 as uparable_211, 
#		uparea_clc.art_142 as upart_142, 
#		uparea_clc.art_141 as upart_141, 
#		uparea_clc.art_133 as upart_133, 
#		uparea_clc.art_132 as upart_132, 
#		uparea_clc.art_131 as upart_131, 
#		uparea_clc.art_124 as upart_124, 
#		uparea_clc.art_123 as upart_123, 
#		uparea_clc.art_122 as upart_122, 
#		uparea_clc.art_121 as upart_121, 
#		uparea_clc.art_112 as upart_112, 
#		uparea_clc.art_111 as upart_111, 
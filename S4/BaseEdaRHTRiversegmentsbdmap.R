# BaseEdaRHTriversegmentsbdmap.r  class for EDARHT
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand, Céline Jouanin
###############################################################################

#' @title BaseEdaRHTriversegmentsbdmap class 
#' this class has slots similar to BaseEdaRHTriversegmentsbdmap but contains 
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
#' @slot databdmap="data.frame" the data from the bdmap

#' @prkey the primary key of the table to load inherited from BaseEda
#' @example object=new("BaseEdaRHTriversegmentsbdmap")
setClass(Class="BaseEdaRHTriversegmentsbdmap",
		representation=representation(zonegeo="character",
				traveled_segments="vector",
				databdmap="data.frame") ,
		prototype=prototype(),
		contains="BaseEdaRHTriversegments")


#' load method for BaseEdaRHTriversegmentsbd_map , this method will load the usefull layer from the database into data slot
#' but only for the geographical area selected (france) as the rht is too big
#' will also load table of joined data
#' @note the table 
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-bd_map
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb",signature=signature("BaseEdaRHTriversegmentsbdmap"),definition=function(object) {
			# loading the data for the bd_map schema
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-get(object@baseODBC)
			requete@select=  paste(	" SELECT  r.id_drain, j.st_codecsp FROM ",
					object@joinschema,".",object@jointable," j",				
					" INNER JOIN ",object@schema,".",object@table," r",
					" ON r.",object@prkey,"=j.",object@prkey
					,sep="")
			requete@where=" WHERE a_conserver=TRUE"
			requete@order_by=paste(" ORDER BY r.",object@prkey,sep="")
			if (object@zonegeo!="France"){
			requete@where =paste("where r.id_drain in (select id_drain from uga2010.id_drain_uga where uga='",object@zonegeo,"')",sep="")
			t1<-Sys.time()
			requete<-connect(requete) 
			object@databdmap<-requete@query
			cat(paste("data from the bd_map database loaded:",nrow(object@databdmap),"lines\n"))
# loading the data from the riversegments
#			requete<-new("RequeteODBCwhere")
#			requete@baseODBC<-get(object@baseODBC)
#			requete@order_by=paste("ORDER BY",object@prkey)
#			requete@select=  paste("SELECT * FROM ", object@schema,".",object@table,sep="")
#			requete@where =paste("where wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"')",sep="")
#			requete<-connect(requete) 
#			object@data<-requete@query
			} else {
				requete@open<-TRUE
				t1<-Sys.time()
				requete<-connect(requete)
				object@databdmap<-requete@query
				cat(paste("data from the bd_map database loaded:",nrow(object@databdmap),"lines\n"))
				odbcCloseAll() 
			}
			cat(paste("no loading of the riversegment for this class, insert them manually \n"))
			cat(paste("time for query (mins)",round(difftime(Sys.time(),t1,units="mins"),1)))
			return(object)
		})


#' This method will calculate upstream distance of other electrofishing stations and plot them
#' @returnType Object of class BaseEdaRHTriversegmentsbdmap
#' @return BaseEdaRHTriversegmentsdbeel
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-bd_map
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
#' see analyse_8_correlationsspatiales for application of the class
#' todo change method if necessary for application to the dbeel
setMethod("distance_upstream_between_stations",signature=signature("BaseEdaRHTriversegmentsbdmap"),definition=function(object,silent) {
				# distances à la mer de la station, elles ont été calculée spécialement pour reprojetter les stations
			requete=new("RequeteODBC")
			requete@baseODBC<-get(object@baseODBC)
			requete@sql<-'select * from bd_map.bd_map_bd_carthage;'
			bmbc<-connect(requete)@query # bd_map_bd_carthage
			bmbc<-bmbc[,c("st_codecsp","dist_source","dist_sea")]
			object@databdmap<-merge(object@databdmap,bmbc,by="st_codecsp") # now we have the distances to the sea according to our computations
			# we have to reduce the number of data, we only need the stations, not the operations
			indiceuk<-induk(object@databdmap$st_id) # indice of the first appearance of station in the table
			object@databdmap<-object@databdmap[indiceuk,] # length 8164/19379 les opérations redondantes ont été retirées
			#dist_seas<-object@databdmap$dist_sea[indiceuk] # vecteur des distances mer des stations existantes recalculées sur la bd_carthage
			#segwup=object@data$gid[object@data$distance_source!=0] # a vector length 84282/170833
			# among ers gid, those that have an upstream segment
			#segwup<-segwup[segwup%in%the_gids]
			gidlocrht=function(gid){
				return(match(gid,object@data$gid)[!is.na(match(gid,object@data$gid))])
			}
			gidlocbdmap=function(gid){
				return(match(gid,object@databdmap$gid)[!is.na(match(gid,object@databdmap$gid))])
			}
			#names(segwup)<-1:length(segwup)
			# the results must be returned as a list of integers
			
			listdist=list() # list of distances upstream and other things
			cat(str_c("number of lines :" ,length(object@databdmap$gid),"\n"))
			cat("result given as paste(i|st_id|gid \n")
			for (i in 1:length(object@databdmap$gid)){		
				st_id<-object@databdmap$st_id[i]
				gid=object@databdmap$gid[i] # identifier of the riversegment of the station i
				distance_sea<-object@databdmap$dist_sea[i]
				#requete=new("RequeteODBC")
				#requete@baseODBC<-get(object@baseODBC) steps done already
				requete@open<-TRUE
				requete@sql<-paste("select rht.upstream_segments(",gid,");",sep="")			
				requete<-connect(requete)
				upst_gids<-requete@query$upstream_segments
				# on veut aussi l'identifiant du riversegment lui même qui renvoyé par la fonction
				#upst_gids=upst_gids[upst_gids!=gid]

				upst_ers=object@databdmap[gidlocbdmap(upst_gids)[gidlocbdmap(upst_gids)!=i],"gid"] # vector of upstream electrofished riversegments but without the current station
				if (length(upst_ers)>0){
					# vecteur des distances à la mer des segments qui sont en amont
					
					dist_sea_upstream=object@databdmap[gidlocbdmap(upst_ers),"dist_sea"]
					distances_upstream=dist_sea_upstream-distance_sea
					listdist[[as.character(st_id)]][["upstream_segments_wso1_id"]]<-object@data[gidlocrht(upst_gids),"wso1_id"]
					listdist[[as.character(st_id)]][["upstream_stations_st_id"]]<-object@databdmap[gidlocbdmap(upst_ers),"st_id"]
					listdist[[as.character(st_id)]][["distance_upstream"]]<-distances_upstream
					cat(paste(i,"|",st_id,"|",gid,"/",paste(distances_upstream,collapse=" "),"\n"))
				} else {
					listdist[[as.character(st_id)]]<-"no station upstream"
					cat(paste(i,"|",st_id,"|",gid,"no station upstream\n"))		
				}
			}
			fununlist1<-function(X){
				if (!is.character(X)){
					X[["distance_upstream"]][!is.na(X[["distance_upstream"]])]
				}
			}
			fununlist2<-function(X){
				if (is.character(X)){
					X
				}
			}
			odbcCloseAll()
			str(listdist)
			listdist1<-lapply(listdist,function(X) fununlist1(X) ) # for those having dist uptsream
			vecteurdist<-round(unlist(listdist1),2)
			listdist2<-lapply(listdist,function(X) fununlist2(X) ) # for those not having dist upstream
			
			return(list("listdist"=listdist,"no station upstream"=length(unlist(listdist2)),"distances upstream"=vecteurdist))
		})

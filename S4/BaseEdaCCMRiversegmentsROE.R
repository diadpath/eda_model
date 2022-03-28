# BaseEdaCCMriversegmentsROE.r  class for EDA
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################

#' @title BaseEdaCCMriversegmentsROE class 
#' this class has slots similar to BaseEdaCCMriversegmentsROE but contains 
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
#' @slot dataroe="data.frame" the data from the roe

#' @prkey the primary key of the table to load inherited from BaseEda
#' @example object=new("BaseEdaCCMriversegmentsROE")
setClass(Class="BaseEdaCCMriversegmentsROE",
		representation=representation(zonegeo="character",
				traveled_segments="vector",
				dataroe="data.frame") ,
		prototype=prototype(),
		contains="BaseEdaCCMriversegments")

setValidity("BaseEdaCCMriversegmentsROE",function(object)
		{
			rep1=object@joinschema=="geobs2010"|object@joinschema=="oria"|object@joinschema=="ireland"|object@joinschema=="dbeel"
			tx1="the joinschema should only be geobs2010 or oria or ireland or dbeel"
			rep2=object@jointable=="roe_ccm_500_final"|object@jointable=="obstacles_ccm_500"|object@jointable=="roe_ccm_500_final_gid"|object@jointable=="salmonbarriers_ccm_300"
			tx2="the jointable should only be roe_ccm_500 or obstacles_ccm_500 or roe_ccm_500_final_gid or salmonbarriers_ccm_300"
			return(ifelse(rep1 & rep2 , TRUE ,c(tx1,tx2)[!c(rep1,rep2)]))	
		})   

#' load method for BaseEdaCCMriversegmentsROE , this method will load the usefull layer from the database into data slot
#' but only for the geographical area selected (france) as the ccm is too big
#' @note the table 
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-roeccm
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb",signature=signature("BaseEdaCCMriversegmentsROE"),definition=function(object) {
			# loading the data for the roe
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-get(object@baseODBC)
			requete@select=  paste("SELECT sum(j.height) AS c_height,",
							"sum(j.score) AS c_score,",
							"sum(j.nbdams) AS nbdams,",
							"r.wso1_id AS wso1_id FROM ",
							object@joinschema,".",object@jointable," j",
							" RIGHT JOIN ",object@schema,".",object@table," r",
							" ON r.",object@prkey,"=j.",object@prkey, sep="")
			requete@where =paste("where wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"')",sep="")
			requete@order_by=paste(" GROUP BY r.", object@prkey," ORDER BY r.",object@prkey,sep="")
			requete<-connect(requete) 
			object@dataroe<-requete@query
			cat(paste("dam data loaded:",nrow(object@dataroe),"lines\n"))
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
#

#' Method to calculate variables related to dams with the roe database
#' this method should write into the database the following columns
#' nbdams : the number of dam of the riversegment
#' cs_nbdams : the number of dams cumulated from the sea included those within the riversegment
#' c_height  : the cumulated heigth of dams within the riversegment
#' cs_height  : the cumulated heigth of dams from the sea including those within the riversegment
#' c_score : the cumulated score of dams within the riversegment
#' cs_score the cumulated score of dams from the sea including those within the riversegment
#' @returnType Object of class BaseEdaCCM#' 
#' @return BaseEdaCCM
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#'  pour la debug object<-roeccm
#' Vilaine 234706
setMethod("cumulated_dam_impact",signature=signature("BaseEdaCCMriversegmentsROE"),definition=function(object) {
			# index is a function that returns the line number of a given gid
			index=function(vec){
				return(match(vec,ccm$gid))
				}
			ccm<-object@data
			roe<-object@dataroe 
			roe[is.na(roe)]<-0
			# the two datasets must have exactly the same gid data
			stopifnot(all(ccm$gid==roe$gid))
			#index_noeuds_mer<-ccm$gid==234706
			index_noeuds_mer<-ccm$nextdownid==-9999
			noeuds_mer=ccm[index_noeuds_mer,] # 647 noeuds mer pour "France"
			
			# on ajoute les impacts des barrages à l'aval des segments
			roe[index_noeuds_mer,"cs_height"]<-roe[index_noeuds_mer,"c_height"]
			roe[index_noeuds_mer,"cs_nbdams"]<-roe[index_noeuds_mer,"nbdams"]
			roe[index_noeuds_mer,"cs_score"]<-roe[index_noeuds_mer,"c_score"]
			# Creation d'un barre de progression
			progres<-winProgressBar(title = "progression noeuds",
					label = paste("progression",
							min = 0,
							max = 1), 
					initial = 0,
					width = 400)
			# le nexdownid pointe vers wso1, je crée une colonne qui donne le gid de la couche au lieu du wso1
			ccm[,"nextdownid_gid"]<-ccm[match(ccm[,"nextdownid"],ccm[,"wso1_id"]),"gid"]
			traveled_segments<-noeuds_mer[,"gid"]
			# viewvector(roeccm,vecteurid=traveled_segments,viewname="v1")
			cur_seg<-noeuds_mer[,"gid"]
			etape=0
			while (length(cur_seg)!=0){
				etape=etape+1
				#print(cur_seg)
				# set la barre de progression secondaire 
				setWinProgressBar(progres,
						length(traveled_segments)/nrow(ccm),
						label = paste("lev=",etape,"seg",length(traveled_segments),"/",nrow(ccm)))
				# Segments à l'amont immédiat du segment en cours.
				# seuls les segments de cursegments ayant une correspondance dans tonode sont poursuivis
				seg_poursuivis<-cur_seg[ccm[index(cur_seg),"fromnode"]%in%ccm$tonode] # integer vector
				# the gid no longer corresponds to the line number
				# but the index will apply the same to roe and ccm as they have the same gid columns
				upst_seg<-merge(ccm[index(seg_poursuivis),],ccm,by.x="fromnode",by.y="tonode")$gid.y
				# calcul des longueurs des segments amonts
	            # il faut aller rechercher les segments qui sont à l'aval des segment_poursuivis
	            nextdownsegments=ccm[index(upst_seg),"nextdownid_gid"] # integer vector
				# les impacts font la somme de l'impact cumulé du segment aval et du segment actuel
	            roe[index(upst_seg),"cs_height"]<-
						roe[index(upst_seg),"c_height"]+
						roe[index(nextdownsegments),"cs_height"]
				roe[index(upst_seg),"cs_nbdams"]<-
						roe[index(upst_seg),"nbdams"]+
						roe[index(nextdownsegments),"cs_nbdams"]
				roe[index(upst_seg),"cs_score"]<-
						roe[index(upst_seg),"c_score"]+
						roe[index(nextdownsegments),"cs_score"]	
				# enregistrement des id des segments parcours
				traveled_segments=unique(c(traveled_segments,upst_seg))
				# bouclage
				cur_seg<-upst_seg		
			}# end while
			# roe[index(traveled_segments),] sur la Vilaine pour voir
			close(progres)
			stopifnot(length(unique(traveled_segments))==nrow(ccm))
			object@dataroe<-roe
			object@traveled_segments<-traveled_segments
			return(object)
		})


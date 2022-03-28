# BaseEdaRHTriversegmentsROE.r  class for EDARHT
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin, Cédric Briand
###############################################################################

#' @title BaseEdaRHTriversegmentsROE class 
#' this class has slots similar to BaseEdaRHTriversegmentsROE but contains 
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
#' @slot dataroe="data.frame" the data from the roe

#' @prkey the primary key of the table to load inherited from BaseEda
#' @example object=new("BaseEdaRHTriversegmentsROE")
setClass(Class="BaseEdaRHTriversegmentsROE",
		representation=representation(zonegeo="character",
				traveled_segments="vector",
				dataroe="data.frame") ,
		prototype=prototype(),
		contains="BaseEdaRHTriversegments")

setValidity("BaseEdaRHTriversegmentsROE",function(object)
		{
			rep1=object@joinschema=="rht"|object@joinschema=="roe_v3"
			tx1="the joinschema should only be rht or roe_v3"
			rep2=object@jointable=="rht_bdcarthage_roev2_nbdams"|object@jointable=="rhtvs2_roev3_nbdams"|object@jointable=="roe_v3"|object@jointable=="pre_ice_v2"|object@jointable=="roe_geo_v2"|object@jointable=="rhtvs2_roev2"|object@jointable=="rhtvs2_roev2_nbdams"
			tx2="the jointable should only be rht_bdcarthage_roev2_nbdams or roe_v2 or pre_ice_v2 or roe_geo_v2 or rhtvs2_roev2"
			return(ifelse(rep1 & rep2 , TRUE ,c(tx1,tx2)[!c(rep1,rep2)]))	
		})   

#' load method for BaseEdaRHTriversegmentsROE , this method will load the usefull layer from the database into data slot
#' but only for the geographical area selected (france) as the rht is too big
#' @note the table 
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}, Celine Jouanin \email{celine.jouanin@@cemagref.fr}
#' for debug object<-roerht
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb",signature=signature("BaseEdaRHTriversegmentsROE"),definition=function(object) {
			# loading the data for the roe
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-get(object@baseODBC)
			requete@select=  paste("SELECT r.id_drain,j.nbdams, j.c_height, j.c_heightp,j.c_heightp08,j.c_heightp12,j.c_heightp15,j.c_heightp2,j.c_score, r.nextdownid, r.cumnbbar, r.noeudmer FROM ",
					object@joinschema,".",object@jointable," j",  # rhtvs2_roev3_nbdams
					" RIGHT JOIN ",object@schema,".",object@table," r",
					" ON r.",object@prkey,"=j.",object@prkey, sep="")
			requete@order_by=paste("ORDER BY",object@prkey)
			if (object@zonegeo!="France"){
				requete@where =paste("where r.id_drain in (select id_drain from uga2010.id_drain_uga where uga='",object@zonegeo,"')",sep="")
				t1<-Sys.time()
				requete<-connect(requete) 
				object@dataroe<-requete@query
				cat(paste("data from the roe loaded:",nrow(object@dataroe),"lines\n"))
				# loading the data from the riversegments
			} else {
				requete@open<-TRUE
				t1<-Sys.time()
				requete<-connect(requete)
				object@dataroe<-requete@query
				odbcCloseAll() 
			}
			cat(paste("data from the riversegmentsroe loaded:",nrow(object@dataroe),"lines\n"))
			cat(paste("time for query (mins)",round(difftime(Sys.time(),t1,units="mins"),1)))
			return(object)
		})
#


#' Method to calculate variables related to dams with the roe database
#' this method should write into the database the following columns
#' nbdams : the number of dam of the riversegment
#' cs_nbdams : the number of dams cumulated from the sea included those within the riversegment
#' c_height  : the cumulated heigth of dams within the riversegment
#' cs_height  : the cumulated heigth of dams from the sea including those within the riversegment
#' c_heightp  : the cumulated heigth of dams within the riversegment missing heights in the roe have been modelled
#' cs_heightp  : the cumulated heigth of dams from the sea including those within the riversegment
#' c_score : the cumulated score of dams within the riversegment
#' cs_score the cumulated score of dams from the sea including those within the riversegment
#' @returnType Object of class BaseEdaRHT#' 
#' @return BaseEdaRHT
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#'  pour la debug object<-roerht
#' Vilaine 234706
setMethod("cumulated_dam_impact",signature=signature("BaseEdaRHTriversegmentsROE"),definition=function(object) {
			roedata<-object@dataroe # plus facile pour la débug d'avoir le nom utilisé dans le prg de test
			troncons_bordure=roedata[as.logical(roedata$noeudmer),"id_drain"] # nrow(noeuds_bordure)1083 noeuds initiaux (mer et bordure)
			# fonction qui renvoit l'index pour extraire de la table roedata les données correspondant aux tronçons tr pour une colonne donnée
			# tr peut être répété mais chaque instance n'a qu'une ligne (clé primaire) dans la table
			mtch<-function(tr,col){
				return(match(tr,roedata[,col])[!is.na(match(tr,roedata[,col]))])
			}
			# fonction qui renvoit logique pour extraire de la table roedata les données correspondant aux tronçons tr pour une colonne donnée
			# tr ne peut pas avoir de répétitions mais peut correspondre à plusieurs lignes dans roedata
			drain_in_tr<-function(tr,col){
				return(roedata[,col]%in%tr)
			}
									
			roedata[,"cs_height"]<-0 # création de la variable
			# Variables de tronçon pour éviter de cumuler les NA
			var_c<-c("c_height","c_heightp","c_heightp08","c_heightp12","c_heightp15","c_heightp2","nbdams")
			for (i in 1:length(var_c) ){
				roedata[is.na(roedata[,var_c[i]]),var_c[i]]<-0
			}
			# variables cumulées mises à zéro
			var_cs<-c(str_c("cs_",gsub("c_","",var_c)))
			
			for (i in 1:length(var_c) ){
				roedata[,var_cs[i]]<-0
			}
			#############################################################################################
#			update rht.rhtvs2_roev3_nbdams set (nbdams,c_height,c_heightp,
#					c_heightp08,
#					c_heightp1,
#					c_heightp12,
#					c_heightp15,
#					c_heightp2
#			)=(sub.cumnbbar,sub.c_height,sub.c_height,2*sub.c_height,
#			2*sub.c_height,
#			2*sub.c_height,
#			2*sub.c_height,
#			2*sub.c_height
#		)
#		from (select id_drain,dmer,cumnbbar,c_height from rht.noeudmervs2 where dmer is not null) sub
#		where sub.id_drain=rhtvs2_roev3_nbdams.id_drain;  ---32 lines
			#############################################################################################
			# on ajoute les impacts des barrages à l'aval des segments
			for (i in 1:length(var_c) ){
				roedata[mtch(troncons_bordure,"id_drain"),var_cs[i]]<-roedata[mtch(troncons_bordure,"id_drain"),var_c[i]]
			}
			# on est déjà allé chercher les cumuls pour les tronçons frontière
			#roedata[mtch(troncons_bordure,"id_drain"),"cumnbbar"]
			# Creation d'un barre de progression
			progres<-winProgressBar(title = "progression noeuds",
					label = paste("progression",
							min = 0,
							max = 1), 
					initial = 0,
					width = 400)
			traveled_segments<-troncons_bordure
			cur_seg<-troncons_bordure
			etape=0
			while (length(cur_seg)!=0){
				etape=etape+1
				#print(cur_seg)
				# set la barre de progression secondaire 
				setWinProgressBar(progres,
						length(traveled_segments)/nrow(roedata),
						label = paste("lev=",etape,"sgcur",length(cur_seg),"segcum",length(traveled_segments),"/",nrow(roedata)))
				# Segments à l'amont immédiat du segment en cours.
				upst_seg<-roedata[drain_in_tr(cur_seg,"nextdownid"),"id_drain"]
				# segments à l'aval immédiat des segments amont (ce n'est pas la même chose que les segments de l'étape précédente 
				# car certains ne se poursuivent pas...
				# downst_seg peut avoir des répétitions....
				downst_seg<-roedata[mtch(upst_seg,"id_drain"),"nextdownid"]
				stopifnot(length(downst_seg)==length(upst_seg))
				# calcul du nombre de barrages cumulés
				# les impacts correspondent à la somme des cumuls à l'aval du segment aval + les ouvrages
				#  du segment aval
	for (i in 1:length(var_c) ){
		roedata[mtch(upst_seg,"id_drain"),var_cs[i]]<-
				roedata[mtch(downst_seg,"id_drain"),var_cs[i]]+
				roedata[mtch(downst_seg,"id_drain"),var_c[i]]
			}							
				# pour éviter de passer deux fois au même endroit		
				cur_seg<-cur_seg[!cur_seg%in%traveled_segments]
				# enregistrement des id des segments parcours
				traveled_segments=unique(c(traveled_segments,upst_seg))
				# bouclage
				cur_seg<-upst_seg					
				
			}# end while
			# roe[index(traveled_segments),] sur la Vilaine pour voir
			close(progres)
			#colnames(roedata)[colnames(roedata)=="cs_nbdams"]<-"cumnbbar"
			object@dataroe<-roedata
			object@traveled_segments<-traveled_segments
			return(object)
		})


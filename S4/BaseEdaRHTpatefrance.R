# BaseEdaRHTpate.r  class for EDARHT
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin, Cédric Briand
###############################################################################

#' @title BaseEdaRHTpatefrance class adaptation of the methods for a much wider dataset
#' @note daughter class of BaseEdaRHT
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot data="data.frame" inherited from BaseEda these data will contain the cumulated mortalities
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema="character" the schema name of the table inherited from BaseEda
#' @slot jointable="character" the table to join with the rht inherited from BaseEdaRHT
#' @slot joinschema="character" the schema to join with the rht inherited from BaseEdaRHT
#' @slot traveled_segments the vector of all segments located upstream from dams (inherited from BaseEdaRHT but here slightly different)
#' @slot zonegeo="character" the area of the rht selected for the analysis (should contain all sea outlets (wso_id corresponding to the area)
#' @slot datadam="matrix" the upstream segments for each dam
#' @slot rhtmortalities=matrix a matrix with segments in line and dam mortalities in column
#' @slot datapate="data.frame" the data the source of the pate data

#' @prkey the primary key of the table to load inherited from BaseEda
#' @example object=new("BaseEdaRHTriversegmentsROE")
setClass(Class="BaseEdaRHTpatefrance",
		prototype=prototype(),
		contains="BaseEdaRHTpate")





#' map method for BaseEdaRHTpatefrance
#' @note first load the shp corresponding to bv, should have  been created by shp2pgsql expotrshape method
#' @returnType Object of class BaseEdapate
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}, Celine Jouanin \email{celine.jouanin@@irstea.fr}
#' for debug object<-baseEdaRHTpate (from main_rht_result.R)
#' bv<-"Adour"
#' object@datapate$id_roe[object@datapate$bv==bv]
#' id_roe<-"ROE44851"
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
#setMethod("map",signature=signature("BaseEdaRHTpatefrance"),definition=function(object,bv,id_roe){
#			
#			#charger shape barrage, reduire aux barrages du bv
#			necessary = c('sp', 'maptools','rgdal')
#			if(!all(necessary %in% installed.packages()[, 'Package']))
#				install.packages(c('sp', 'maptools','rgdal'), dep = T)
#			library(sp)
#			library(maptools)
#			library(rgdal)
#			source("EDACCM/fonctions_graphiques.r")
#			library(lattice)
#			bvnom<-substr(bv,1,3) #select the first three characters of each name
#			cat(str_c("1- loading data corresponding to the shapefile : ",bv," named ",bvnom,".shp" ))
#			bv_layer<-readOGR(dsn=str_c(shpwd,bvnom,".shp"),layer=bvnom)
#			# il y a un problème avec les noms du SpatialLines
#			# les id du shape sont utilisés comme identifiants
#			#bv_layer<-spChFIDs(bv_layer, as.character(bv_layer@data$id_drain))
#			
#			#assign(x=bvnom,value=bv_layer, envir=.GlobalEnv		
#			# todo CHARGER SHAPE EXPORTE CI DESSUS
#			# jointure des donnes avec les donnes dans baseEDARHTpate@data récupéré depuis main rht result, premier truc lancé
#			# on commence par ne garder que les données qui sont dans le shape
#			bv_rht<-object@data[object@data$id_drain%in%bv_layer@data$id_drain,]
#			# toutes les données du shape ne sont pas dans le rht, on supprime les quelques lignes
#			bv_layer<-bv_layer[bv_layer@data$id_drain%in%bv_rht$id_drain,]
#			stopifnot(nrow(bv_layer)==nrow(bv_rht))
#			plot(bv_layer)
#			
#			# utilise mod_SpatialDataFrame pour faire la jointure
#			bv_layer<-mod_SpatialDataFrame(SpPDF=bv_layer,
#					data=bv_rht,  #  un dataframe
#					by.spdf="id_drain",  # nom de la colonne contenant l'identifiant
#					by.data="id_drain")   # nom de la colone contenant l'indentifiant de data
#			################################
#			# Graphique pour un barrage
#			#################################
#			if (!is.null(id_roe)){
#				# affiche les segments  à l'amont du barrage par appel de upstream_segments	(trait gros)
#				if (object@datapate$bv[object@datapate$id_roe==id_roe]!=bv) stop ("espèce de tarte à la crème choisissez au moins un barrage sur le bon bv")
#				barrage_id_drain<-object@datapate$id_drain[object@datapate$id_roe==id_roe]
#				requete<-new("RequeteODBC")
#				requete@baseODBC<-baseODBCrht
#				requete@sql<-str_c('SELECT rht.upstream_segments(',barrage_id_drain,');')
#				requete<-connect(requete) 
#				id_drain_amont<-requete@query$upstream_segments
#				amont_layer<-bv_layer[bv_layer@data$id_drain%in%id_drain_amont,]
#				plot(amont_layer,col="black",lwd=3,add=TRUE)
#				# affiche les densités sur le bassin 
#				mypalette= colorRampPalette(c("red","yellow","green"))
#				quant=quantile(x=bv_layer[["pred"]],na.rm=TRUE)
#				niveaux= cut(bv_layer[["pred"]],quant,right = FALSE)
#				niveaux<-as.factor(niveaux)# gsub("\\(","\\]",
#				couleur=mypalette(length(quant))[match(niveaux,levels(as.factor(niveaux)))]               
#				plot(bv_layer,	col=couleur,add=TRUE)
#				sumamont<-round(sum(amont_layer@data$pred))
#				sumtotal<-round(sum(bv_layer@data$pred))
#				pourc<-round(sumamont/sumtotal,2)
#				# affiche un nombre sur le plot au dessus du barrage et en aval du bassin
#				pate_layer<-readOGR(dsn=str_c(shpwd,"pate.shp"),layer="pate")
#				#plot(pate_layer,add=TRUE,pch=16,cex=0.8)
#				#plot(pate_layer,add=TRUE,pch=16,cex=0.5,col="yellow")
#				#2 plots remplacés par :	
#				plot(pate_layer,add=TRUE,pch=21,cex=0.8,bg = "yellow",col="black")
#				thedam_layer<-pate_layer[pate_layer@data$id_roe%in%id_roe,]
#				plot(thedam_layer,col="deepskyblue",pch="*",cex=3, add=TRUE)
#				text(x=coordinates(thedam_layer)[1,1],y=coordinates(thedam_layer)[1,2],labels=str_c(sumamont,"(",pourc,")"),col="deepskyblue3",pos=4)
#				title(paste(bv,id_roe,object@datapate$nom[object@datapate$id_roe==id_roe]))
#				tronconaval<-bv_layer[which(bv_layer@data$distance_sea==min(bv_layer@data$distance_sea)),]
#				bbox(tronconaval)
#				text(x=mean(bbox(tronconaval)[1,]),y=mean(bbox(tronconaval)[2,]),label=sumtotal)
#				# la légende     
#				legend(    x= "bottomleft",
#						title="Quantiles nb ang",
#						legend=  gsub("\\)","\\[",levels(niveaux)),
#						col=c(mypalette(length(quant))),
#						lty=1,
#						horiz=FALSE,
#						bty="n" )
#				rm(bv_rht,bv_layer,tronconaval,thedam_layer,pate_layer,sumamont,sumtotal,pourc,mypalette, quant,niveaux,couleur)
#			} else {
#				mypalette= colorRampPalette(c("red","yellow","green","blue"))
#				quant=seq(from=0,to=1,by=0.2 )
#				niveaux= cut(bv_layer[["survie_finale_par_segment"]],quant,right = FALSE)
#				couleur=mypalette(length(quant))[match(niveaux,levels(as.factor(niveaux)))]               
#				plot(bv_layer,	col=couleur,add=TRUE)
#				#title(iconv(paste("Mortalités cumulées au niveau du bassin (en %) ",bv),"UTF8"))
#				title(bv)
#				mtext(str_c("Mortalite bassin =",100*round(sum(bv_layer[["survie_finale_par_segment"]])/sum(bv_layer[["pred"]]),3),"%"))
#				legend(    x= "bottomleft",
#						title="Taux de survie",
#						legend=  c("0=aval",gsub("\\)","\\[",levels(niveaux))),
#						col=c("black",mypalette(length(quant))),
#						lty=1,
#						horiz=FALSE,
#						bty="n" )
#				x11()
#				mort<-bv_layer[["mortalite_totale"]]
#				quant=quantile(mort[mort>0],na.rm=TRUE)
#				niveaux= cut(mort[mort>0],quant,right = TRUE)
#				bv_layer[["class_mort"]][mort>0]<-niveaux
#				bv_layer[["class_mort"]][mort==0]<-0
#				couleur=rev(mypalette(length(quant)+1))[bv_layer[["class_mort"]]+1]   
#				#plot(bv_layer)
#				
#				plot(bv_layer,	col=couleur)
#				#title(iconv(paste("Mortalités cumulées au niveau du bassin (en %) ",bv),"UTF8"))
#				title(bv)
#				mtext(iconv(str_c("Mortalité bassin = ",round(sum(object@data$mortalite_totale[object@datapate$bv%in%bv]))," ang. argentées"),"UTF8"))
#				legend(    x= "bottomleft",
#						title=iconv("Mortalité par segments","UTF8"),
#						legend=  c("0=aval",gsub("\\)","\\[",levels(niveaux))),
#						col=rev(mypalette(length(quant)+1)),
#						lty=1,
#						horiz=FALSE,
#						bty="n" )
#				
#			}
#			return(NULL)
#		})


#' this function applies mortality for each segment
#' the data.frame rhtmortalities is filled with segments upstream from dam, each column corresponds to a dam
#' adapted to calculate per UGA otherwise the table is too big
#' object<-baseEdaRHTpatefrance
#' 
setMethod("segment_mortality",signature=signature("BaseEdaRHTpatefrance"),definition=function(object,mortalite=0.06){
			# create matrix
			# reduction aux id_drains presents en amont des barrages
			object@traveled_segments<-integer()
			for (i in 1:nrow(object@datadam)){#
				svMisc::progress(value=i,max.value=nrow(object@datadam), progress.bar=TRUE)
				vect<-unlist(object@datadam[i,1])
				if (length(vect)>0) object@traveled_segments<-unique(c(object@traveled_segments,vect))
			}
			# calculation takes a while, temporarily saving it...
			# 
			#save(segments_amonts,file=str_c(datawd,"temp_segments_amonts.Rdata"))
			#load(str_c(datawd,"temp_segments_amonts.Rdata"))
			#object@traveled_segments<-segments_amonts
			object@rhtmortalities<-data.frame(rep(0,length(object@traveled_segments)))
			rownames(object@rhtmortalities)<-object@traveled_segments
			for (i in 1:nrow(object@datadam)){ # i=1
				svMisc::progress(value=i,max.value=nrow(object@datadam), progress.bar=TRUE)
				vect<-unlist(object@datadam[i,1]) # données correspondant au premier ouvrage et à la première ligne des segments amont
				# ci dessous on compte les ouvrages hydroéléctriques en aval d'un segment
				object@rhtmortalities[object@traveled_segments%in%vect,1]<-object@rhtmortalities[object@traveled_segments%in%vect,1]+1						
			}
			cat(str_c("Nombre max de turbines =",max(object@rhtmortalities[,1]),"\n"))
			cat(str_c("Nombre median de turbines =",median(object@rhtmortalities[,1]),"\n"))
			# mortalite de 0% si pas de turbine
			# calcul du produit cumule
			result<-cbind(as.numeric(rownames(object@rhtmortalities)),
					(1-mortalite)^object@rhtmortalities)
			colnames(result)<-c("id_drain","survie_finale_par_segment")
			# ci dessous pour ne pas avoir de survie_finale_par_segment.x...
			if ("survie_finale_par_segment" %in% colnames(object@data)){
				object@data<-object@data[-match("survie_finale_par_segment",colnames(object@data))]
			}
			object@data<-merge(object@data,result,by="id_drain",all.x=TRUE,all.y=FALSE)
			mort<-1-object@data$survie_finale_par_segment
			mort[is.na(mort)]<-0
			object@data$mortalite_totale<-mort*object@data$pred
			return(object)
		})
# 

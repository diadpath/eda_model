# BaseEdaRHTRiversegments.r  class for EDARHT
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand, Céline Jouanin
###############################################################################


#' @title BaseEdaRHTRiversegments class 
#' @note daughter class for working with the RHT database but only riversegments
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot data="data.frame" inherited from BaseEda
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema="character" the schema name of the table inherited from BaseEda
#' @slot zonegeo="character" the area of the rht selected for the analysis (should contain all sea outlets (wso_id corresponding to the area) inherited from BaseEdaRHT
#' @slot jointable="character" the table to join with the rht inherited from BaseEdaRHT
#' @slot joinschema="character" the schema to join with the rht inherited from BaseEdaRHT
#' @slot traveled_segments the vector of all segments traveled when getting upstream in the rivers inherited from BaseEdaRHT
#' @prkey the primary key of the table to load inherited from BaseEda
#' @example object=new("BaseEdaRHT")
setClass(Class="BaseEdaRHTriversegments",representation=representation() ,
		prototype=prototype(traveled_segments=vector()),contains="BaseEdaRHT")

setValidity("BaseEdaRHTriversegments",function(object)
		{
			rep1=object@table=="rht_bretagne"|object@table=="rht_topology"|object@table=="rhtvs2"
			return(ifelse(rep1, TRUE ,"the table should only be rht_topology or rhtvs2"))
		}   
)
#' Method to calculate the distances from the sea
#' @returnType Object of class BaseEdaRHTriversegments
#' @return BaseEdaRHTriversegments
#'  pour debug object<-rht
#' troncons_bordure<-212340
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}

setMethod("distance_sea",signature=signature("BaseEdaRHTriversegments"),definition=function(object) {
			# colonnes utiles
			# id_drain
			# nextdowid l'id_drain du tronçon aval
			# length(m)
			rhtdata<-object@data # plus facile pour la débug d'avoir le nom utilisé dans le prg de test
			troncons_bordure=rhtdata[as.logical(rhtdata$noeudmer),"id_drain"] # nrow(noeuds_bordure)1083 noeuds initiaux (mer et bordure)
			# fonction qui renvoit l'index pour extraire de la table rhtdata les données correspondant aux tronçons tr pour une colonne donnée
			# tr peut être répété mais chaque instance n'a qu'une ligne (clé primaire) dans la table
			mtch<-function(tr,col){
				return(match(tr,rhtdata[,col])[!is.na(match(tr,rhtdata[,col]))])
			}
			# fonction qui renvoit logique pour extraire de la table rhtdata les données correspondant aux tronçons tr pour une colonne donnée
			# tr ne peut pas avoir de répétitions mais peut correspondre à plusieurs lignes dans rhtdata
			drain_in_tr<-function(tr,col){
				return(rhtdata[,col]%in%tr)
			}
# Creation d'un barre de progression
			progres<-winProgressBar(title = "progression parcours RHT",
					label = paste("progression",
							min = 0,
							max = 1), 
					initial = 0,
					width = 400)
			
			traveled_segments<-troncons_bordure
			cur_seg<-troncons_bordure
			# le premier étage du parcours est unique et comprend l'id du drain lui même
			rhtdata[mtch(troncons_bordure,"id_drain"),"ltree_from_sea"]<-rhtdata[mtch(troncons_bordure,"id_drain"),"id_drain"]
			etape=0
			while (length(cur_seg)!=0){
				etape=etape+1
				#print(cur_seg)
				# set la barre de progression secondaire 
				setWinProgressBar(progres,
						length(traveled_segments)/nrow(rhtdata),
						label = paste("lev=",etape,"sgcur",length(cur_seg),"segcum",length(traveled_segments),"/",nrow(rhtdata)))
				# Segments à l'amont immédiat du segment en cours.
				upst_seg<-rhtdata[drain_in_tr(cur_seg,"nextdownid"),"id_drain"]
				# segments à l'aval immédiat des segments amont (ce n'est pas la même chose que les segments de l'étape précédente 
				# car certains ne se poursuivent pas...
				# downst_seg peut avoir des répétitions....
				downst_seg<-rhtdata[mtch(upst_seg,"id_drain"),"nextdownid"]
				stopifnot(length(downst_seg)==length(upst_seg))
				# creation des ltree
				rhtdata[mtch(upst_seg,"id_drain"),"ltree_from_sea"]<-
						str_c(rhtdata[mtch(downst_seg,"id_drain"),"ltree_from_sea"],
								".",
								rhtdata[mtch(upst_seg,"id_drain"),"id_drain"])
				# remplissage des distances
				rhtdata[mtch(upst_seg,"id_drain"),"dmer"]<-
						rhtdata[mtch(downst_seg,"id_drain"),"dmer"]+
						rhtdata[mtch(upst_seg,"id_drain"),"length"]
				# pour éviter de passer deux fois au même endroit		
				cur_seg<-cur_seg[!cur_seg%in%traveled_segments]
				# enregistrement des id des segments parcours
				traveled_segments=unique(c(traveled_segments,upst_seg))
				# bouclage
				cur_seg<-upst_seg	
				
			}# end while
			close(progres)
			#stopifnot(length(unique(traveled_segments))==nrow(rhtdata))
			object@data<-rhtdata
			object@traveled_segments<-traveled_segments
			return(object)
		})

#' map method for BaseEdaccmpate
#' @note first load the shp corresponding to bv, should have  been created by shp2pgsql expotrshape method
#' argument typesortie is there as there can only be one graph per code schunk for sweave
#' zoom=coefficient google to get maps
#' midpoint= milieu de pred
#' loct coefficients de positionnement de la légende des percentiles
#' décallage en % par rapport au bas et à la gauche
#' loc localisation de la légende
#' locsumnb localisation de la somme pour les
#' # guidetx = "horizontal" si on veut la légende horizontale
#' @returnType Object of class BaseEdapate
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}, Celine Jouanin \email{celine.jouanin@@irstea.fr}
#' for debug object<-objrht (from eda.rnw)
#' 
#' bv<-"France"
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("map",signature=signature("BaseEdaRHTriversegments"),
		definition=function(object,
				bv,
				id_roe,
				var="distance_relative",
				zoom=8,
				loct=c(0.4,0.5),
				loc=c(0.9,0.6),
				mycut=NULL,
				palette="YlOrRd"){
			graphics.off()
			#charger shape barrage, reduire aux barrages du bv
			bvnom<-substr(bv,1,3) #select the first three characters of each name
			#cat(str_c("1- loading data corresponding to the shapefile : ",bv," named ",bvnom,".shp \n" ))
			bv_layer<-readOGR(dsn=str_c(shpwd,bvnom,".shp"),layer=bvnom,verbose =FALSE)
			# il y a un problème avec les noms du SpatialLines
			# les id du shape sont utilisés comme identifiants
			#bv_layer<-spChFIDs(bv_layer, as.character(bv_layer@data$id_drain))
			bv_layer@data$id=0:(nrow(bv_layer@data)-1)
			#assign(x=bvnom,value=bv_layer, envir=.GlobalEnv		
			# todo CHARGER SHAPE EXPORTE CI DESSUS
			# jointure des donnes avec les donnes dans baseEDARHTpate@data récupéré depuis main rht result, premier truc lancé
			# on commence par ne garder que les données qui sont dans le shape
			bv_rht<-object@data[object@data$id_drain%in%bv_layer@data$id_drain,]
			# toutes les données du shape ne sont pas dans le rht, on supprime les quelques lignes
			bv_layer<-bv_layer[bv_layer@data$id_drain%in%bv_rht$id_drain,]
			
			# ci dessous j'ai essayé de renommer l'object avec les id_drain, c'est trop long !
#			for (i in 1:length(bv_layer@lines)){
#				cat(str_c(i,"\n"))
#				bv_layer@lines[[i]]@ID<-as.character(bv_layer@data$id_drain[i])
#			}		
			stopifnot(sum(duplicated(object@data$id_drain))==0)
			stopifnot(nrow(bv_layer)==nrow(bv_rht))						
			# utilise mod_SpatialDataFrame pour faire la jointure
			bv_layer<-mod_SpatialDataFrame(SpPDF=bv_layer,
					data=bv_rht,  #  un dataframe
					by.spdf="id_drain",  # nom de la colonne contenant l'identifiant
					by.data="id_drain")   # nom de la colone contenant l'indentifiant de data	
			####################"
			# Graphique ggplot des nb
			#################
			bb<<-bbox(bv_layer)
			location<-c(bb[1,1],bb[2,1],bb[1,2],bb[2,2])
			xscal<- scale_x_continuous("", breaks=NULL,limits=bb[1,])
			yscal<-scale_y_continuous("", breaks=NULL,limits=bb[2,])
			rangex<-bb[1,2]-bb[1,1]
			rangey<-bb[2,2]-bb[2,1]
			xlegend<-bb[1,1]+loct[1]*rangex
			ylegend<-bb[2,1]+loct[2]*rangey
			ylegendlow<-bb[2,1]+(loct[2]-0.25)*rangey
			scal<-list(xscal, yscal)
			stopifnot(all(bv_layer@data$order==1:nrow(bv_layer@data)))
			bv_layer_fort <- fortify(bv_layer)
			bv_layer_fort<-merge(bv_layer_fort,bv_layer@data[,c("id",var)])
			bv_layer_fortssna<-bv_layer_fort[!is.na(bv_layer_fort[,var]),]
			bv_layer_fort<-bv_layer_fort[order(bv_layer_fort$id),]
			# il faut transformer le jeu de données en jeu interprétable par ggplot2
			# pour point je récupère juste les latitudes et longitudes avec coordinates 
			#png(file=str_c(datawd,"/dataEDAccm/graphiques/map_",bv,"_",var".png"),width=1000,height=1000,res=100) # il faut width/res=8 à 10
			
			# récupération des informations concernant la bounding box
			if(is.null(mycut)){
				mycut<-quantile(bv_layer_fortssna[,var],c(0,0.2,0.4,0.6,0.8,1))
				bv_layer_fortssna$quant<-cut(bv_layer_fortssna[,var],mycut)
				levels(bv_layer_fortssna$quant)<-c("0-20","20-40","40-60","60-80","80-100")
				lev<-format(mycut,scientific=TRUE,digits=2)
				nameslev<-c("percentiles",str_c(names(lev),"=",lev)) 
			} else {
				bv_layer_fortssna$quant<-cut(bv_layer_fortssna[,var],mycut)
				levels(bv_layer_fortssna$quant)<-str_c(mycut[1:(length(mycut)-1)],"-",
						mycut[2:length(mycut)])
				nameslev<-""
			}
			
			# recuperation de la carte
			if (!file.exists(str_c(datawd,"/dataEDAccm/graphiques/fond",bv,".Rdata"))){
				fond<-get_map(location=rowMeans(bb),zoom=zoom,source = "google", maptype = 'satellite')
				save(fond,file=str_c(datawd,"/dataEDAccm/graphiques/fond",bv,".Rdata"))
			} else load(file=str_c(datawd,"/dataEDAccm/graphiques/fond",bv,".Rdata"))
			
			g<-ggmap(fond)
			rect<-geom_rect(aes(xmin=bb[1,1],xmax=bb[1,2],ymin=bb[2,1],ymax=bb[2,2]),fill="black",alpha=0.2) #darken=c(0.5,"b")
			
#			g1<-ggplot(data=pate_layer_fort,aes(x=num2,y=nb_mort_potentiel))+ geom_bar(stat="identity")+
#					scale_color_brewer()+ theme_bw()+xlab("")+ylab("")
			g<-g+	scal+rect+
					geom_path( aes(long,lat,group=group),col="grey60",data=bv_layer_fort,lwd=0.1,alpha=1)+
					geom_path( aes(long,lat,group=group,col=quant),data=bv_layer_fortssna,lwd=0.2)+						
					#scale_colour_gradientn(colours = rainbow(7))+
					scale_colour_brewer(name=var,palette=palette)+					
					annotate("text",x=rep(xlegend,length(nameslev)),y=seq(from=ylegend,to=ylegendlow,length.out=length(nameslev)),label=nameslev,
							col="white",hjust=0,size=3)+
					theme(legend.key = element_rect(colour = NA, fill = 'grey20'),
							legend.position=loc,
							legend.text = element_text(size = 10, colour = 'white'), 
							legend.title = element_text(size = 10, face = "bold", hjust = 0, colour = 'white'),
							legend.box='horizontal',
							legend.background = element_rect(colour = NA, fill = NA))			
			pdf(file=str_c(imgwd,"/dataEDAccm/graphiques/map_",bv,"_",var,".pdf"),width=7,height=7)
			print(g)
			dev.off()
			
		})


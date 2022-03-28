# BaseEdaCCMRiversegments.r  class for EDACCM
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################






#' @title BaseEdaCCMRiversegments class 
#' @note daughter class for working with the CCM database but onlyriversegments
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
setClass(Class="BaseEdaCCMriversegments",representation=representation() ,
		prototype=prototype(traveled_segments=vector()),contains="BaseEdaCCM")

#setValidity("BaseEdaCCMriversegments",function(object)
#		{
#			rep1=object@table=="riversegments"|object@table=="riversegments_bretagne"
#			return(ifelse(rep1, TRUE ,"the table should only be riversegments"))
#		}   
#)
#' Method to calculate the distances from the sea
#' @returnType Object of class BaseEdaCCMriversegments
#' @return BaseEdaCCMriversegments
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @ deprecated => les distances à la mer étaient dans la table rivernodes
#' @ ben non finalement il en manque.... sur les windows 2005, 2007, 2008, 2013, 2018
setMethod("distance_sea",signature=signature("BaseEdaCCMriversegments"),definition=function(object) {
			ccm<-object@data # plus facile pour la débug d'avoir le nom utilisé dans le prg de test
			index_noeuds_mer<-ccm$nextdownid==-9999
			noeuds_mer=ccm[index_noeuds_mer,] # 695 noeuds mer
# les distances à la mer (creation var cum_len_sea) des noeuds mer sont nulles
			ccm[index_noeuds_mer,"cum_len_sea"]<-0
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
				seg_poursuivis<-cur_seg[ccm[cur_seg,"fromnode"]%in%ccm$tonode]
				upst_seg<-merge(ccm[seg_poursuivis,],ccm,by.x="fromnode",by.y="tonode")$gid.y
				# le gid correspond aussi au numéro de ligne
				# calcul des longueurs des segments amonts
				ccm[upst_seg,"cum_len_sea"]<-ccm[ccm[upst_seg,"nextdownid_gid"],"length"]+ccm[ccm[upst_seg,"nextdownid_gid"],"cum_len_sea"]
				# enregistrement des id des segments parcours
				traveled_segments=unique(c(traveled_segments,upst_seg))
				# bouclage
				cur_seg<-upst_seg		
			}# end while
			close(progres)
			stopifnot(length(unique(traveled_segments))==nrow(ccm))
			object@data<-ccm
			object@traveled_segments<-traveled_segments
			return(object)
		})


#' Method to load distances from the sea from the rivernodes table
#' @returnType Object of class BaseEdaCCM
#' @return BaseEdaCCM
#' pour debug object<-ccm
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
setMethod("distance_sea_fromnodes",signature=signature("BaseEdaCCMriversegments"),definition=function(object) {
			requete<-new("RequeteODBCwhere")
			requete@baseODBC<-get(object@baseODBC)
			requete@order_by=paste("ORDER BY gid")
			requete@select=  paste("select rs.gid,len_tom from ",object@schema,".rivernodes rn inner join ",object@schema,".riversegments rs on rs.tonode=rn.id ",sep="")
			requete@where =paste("where rs.wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"')",sep="")
			requete<-connect(requete) 
			len_tom_df<-requete@query
			stopifnot(all(len_tom_df$gid==object@data$gid))
			object@data$"cum_len_sea"<-len_tom_df$len_tom
			return(object)
		})

#' Method to calculate the distance to the source
#' @note this necessitates that the cum_len_sea column is filled, the function ignore upstream segments
#' @note the first time the distance_source column will have to be included manually in the riversegment table
#' @param silent= if not the query appears
#' @param from the first line
#' @param to the last line
#' @param vect a vector of gids (default to null)*
#' @returnType Object of class BaseEdaCCMriversegments
#' @return BaseEdaCCMriversegments
#' pour debug object<-ccm
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
setMethod("distance_source",signature=signature("BaseEdaCCMriversegments"),definition=function(object,silent,from=1,to=nrow(object@data),vect=NULL) {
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
			requete@select=paste("select distinct on (rs.gid) rs.gid  from ccm21.riversegments rs",
					" inner join ccm21.riversegments rup on rup.tonode=rs.fromnode",
					" where rs.wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"')",
					" order by gid;",sep="")
#			requete@select=paste("select distinct on (rs.gid) rs.gid  from ccm21.riversegments rs",
#					" inner join ccm21.riversegments rup on rup.tonode=rs.fromnode",
#					" where rs.wso_id in (292843,292848,298657)",
#					" order by gid;",sep="")
			requete<-connect(requete)
			# segments with a segment uptream
			segwup=requete@query$gid # a vector
			the_gids=object@data$gid
			mtch=the_gids%in%segwup
			if (!is.null(vect)) {
				the_gids=vect
				from=1
				to=length(segwup)
				mtch=vect%in%segwup
			}
			#mtch=mtch[from:to]
			for (i in from:to){
				setWinProgressBar(progres,
						i/to,
						label = paste("lev=",i,"/",to))			
				gid=the_gids[i] # identifier of the riversegment	
				# for some unknown reason, there seems to be some NA 
				if (!is.na(gid)&mtch[i]){
					#stopifnot(object@data$gid[i]==object@data$gid[i])
					requete@select<-paste("select round(max(cum_len_sea+shape_leng)",
							"-(select cum_len_sea from ccm21.riversegments where gid =",
							gid,
							")) as dist_source from ccm21.riversegments" )
					requete@where=paste("where gid in (select ccm21.upstream_segments(",gid,"));",sep="")
					requete<-connect(requete)
					requete@query[is.na(requete@query)]<-0
					dat<-requete@query
					cat(paste(dat,"\n"))
					requete@select<-paste(
							"UPDATE ccm21.riversegments SET ",
							"distance_source= ",							
							dat) 
					requete@where=paste("WHERE gid =",gid,sep="")	
					requete<-connect(requete)
				} else {
					cat("up\n")
				}
			}
			odbcCloseAll()
			close(progres)
		})


#' Method to calculate the Shreve order
#' @note the function will select upstream segments and process from the source to the sea
#' @note the first time the shree column will have to be included manually in the riversegment table
#' alter table ccm21.riversegments add column shree integer;
#' @param silent= if not the query appears
#' @param from the first line
#' @param to the last line
#' @param vect a vector of gids (default to null)
#' @param stream_order default to "scheideger" but could be shreve
#' @returnType Object of class BaseEdaCCMriversegments
#' @return BaseEdaCCMriversegments
#' pour debug object<-ccm
#' silent<-FALSE
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
setMethod("stream_order",signature=signature("BaseEdaCCMriversegments"),definition=function(object,silent,from=1,to=nrow(object@data)) {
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
			requete@select=paste("select distinct on (rs.gid) rs.gid  from ",object@schema,".",object@table," rs",
					" inner join ",object@schema,".",object@table," rup on rup.tonode=rs.fromnode",
					" where rs.wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"')",
					" order by gid;",sep="")
			requete<-connect(requete)
			# segments with a segment uptream
			# we need to order the data for wso1_id first
			object@data<-object@data[order(object@data$wso1_id),]
			the_wso1_id=object@data$wso1_id # vector of wso1_id
			traveled_segments<-vector()
			not_upstream_segments=requete@query$gid # a vector of gid of the not upstream segments			
			mtchup=!object@data$gid%in%not_upstream_segments  #gid sans upstream segments
			# mtchvilaine=object@data$wso_id==291146
			# mtchup=mtchup&mtchvilaine
			#c(216062,238681,317340,239244)%in%object@data$gid[mtchup] # are all there
			#mtchup=object@data$gid%in%c(216062,238681,317340,239244)
			current_segments<-the_wso1_id[mtchup]
			object@data$shree<-0 # rank of shreve
			object@data$shree[mtchup]<-1
			object@data$flowingshree<-0 # rank of shreve without cumulated sums
			object@data$flowingshree[mtchup]<-1	
			# current_segments<-347421 # pour test Vilaine 
			# mtchup<-object@data$wso1_id%in%current_segments # pour test Vilaine
			traveled_segments<-current_segments
			i=0
			level=0
			#paste("(",paste(current_segments,collapse=","),")",sep="")
			while (length(current_segments)>0){
				level=level+1
				i=length(traveled_segments)
				setWinProgressBar(progres,
						i/length(the_wso1_id),
						label = paste("seg=",i,"level=",level))	
				downstream_segments<-object@data$nextdownid[mtchup]	# this is now downstream 1 rank from the first segments
				sum_ranks<-tapply(object@data$flowingshree[mtchup],downstream_segments,sum) # sum of rank from upstream segments
				sum_ranks<-sum_ranks[names(sum_ranks)!=-9999] # we don't take those at sea
				# this is the variable we want to pass downriver, there may be several passage on one segments, 
				# so we sum up counts issued from this variable but not pass the sum downriver
				downstream_segments<-unique(downstream_segments[downstream_segments!=-9999]) # Here we're in the sea, no need of ranks
				# I'm keeping repeated segments as the vector must keep the same length as sum_ranks
				mtchdown=the_wso1_id%in%downstream_segments	# within the entire vector, which are in 'downstream_segments'
				#reorder<-match(as.numeric(names(sum_ranks)),the_wso1_id[mtchdown]) # not necessary now
				object@data$shree[mtchdown]<-object@data$shree[mtchdown]+sum_ranks# here we may have already passed through here
				object@data$flowingshree[mtchdown]<-sum_ranks# here we may have already passed through here
				traveled_segments<-unique(c(traveled_segments,downstream_segments)) # to change the progress bar in the next loop
				current_segments<-downstream_segments
				mtchup<-mtchdown # changing the vector of match to the new level	
				print(length(current_segments))
			}
			odbcCloseAll()
			close(progres)
			return(object)
		})





#' Method to calculate the Bassin Area
#' @note the function will select upstream segments and process from the source to the sea
#' @note the first time the up_area column will have to be included manually in the riversegment table
#' alter table ccm21.riversegments add column up_area integer;
#' @param silent= if not the query appears
#' @param from the first line
#' @param to the last line
#' @param vect a vector of gids (default to null)
#' @returnType Object of class BaseEdaCCMriversegments
#' @return BaseEdaCCMriversegments
#' pour debug object<-ccm
#' silent<-FALSE
#' @author Celine Jouanin \email{celine.jouanin@@cemagref.fr}
setMethod("bassin_area",signature=signature("BaseEdaCCMriversegments"),definition=function(object,silent,from=1,to=nrow(object@data)) {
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
			requete@select=paste("select distinct on (rs.gid) rs.gid  from ",object@schema,".",object@table," rs",
					" inner join ",object@schema,".",object@table," rup on rup.tonode=rs.fromnode",
					" where rs.wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"')",
					" order by gid;",sep="")
			requete<-connect(requete)
			# segments with a segment uptream
			# we need to order the data for wso1_id first
			object@data<-object@data[order(object@data$wso1_id),]
			the_wso1_id=object@data$wso1_id # vector of wso1_id
			traveled_segments<-vector()
			not_upstream_segments=requete@query$gid # a vector of gid of the not upstream segments			
			mtchup=!object@data$gid%in%not_upstream_segments #gid sans upstream segments
			# mtchvilaine=object@data$wso_id==291146
			# mtchup=mtchup&mtchvilaine
			#c(216062,238681,317340,239244)%in%object@data$gid[mtchup] # are all there
			#mtchup=object@data$gid%in%c(216062,238681,317340,239244)
			current_segments<-the_wso1_id[mtchup]
			object@data$up_area<-0
			object@data$up_area<-object@data$c_area
			object@data$flowingup_area<-0
			object@data$flowingup_area<-object@data$c_area
			# current_segments<-347421 # pour test Vilaine 
			# mtchup<-object@data$wso1_id%in%current_segments # pour test Vilaine
			traveled_segments<-current_segments
			i=0
			level=0
			#paste("(",paste(current_segments,collapse=","),")",sep="")
			while (length(current_segments)>0){
				level=level+1
				i=length(traveled_segments)
				setWinProgressBar(progres,
						i/length(the_wso1_id),
						label = paste("seg=",i,"level=",level))	
				downstream_segments<-object@data$nextdownid[mtchup]	# this is now downstream 1 rank from the first segments
				sum_area<-tapply(object@data$flowingup_area[mtchup],downstream_segments,sum) # sum of area from upstream segments
				sum_area<-sum_area[names(sum_area)!=-9999] # we don't take those at sea
				# this is the variable we want to pass downriver, there may be several passage on one segments, 
				# so we sum up counts issued from this variable but not pass the sum downriver
				downstream_segments<-unique(downstream_segments[downstream_segments!=-9999]) # Here we're in the sea, no need of ranks
				# I'm keeping repeated segments as the vector must keep the same length as sum_area
				mtchdown=the_wso1_id%in%downstream_segments	# within the entire vector, which are in 'downstream_segments'
				#reorder<-match(as.numeric(names(sum_ranks)),the_wso1_id[mtchdown]) # not necessary now
				object@data$up_area[mtchdown]<-object@data$up_area[mtchdown]+sum_area# here we may have already passed through here
				object@data$flowingup_area[mtchdown]<-sum_area# here we may have already passed through here
				traveled_segments<-unique(c(traveled_segments,downstream_segments)) # to change the progress bar in the next loop
				current_segments<-downstream_segments
				mtchup<-mtchdown # changing the vector of match to the new level	
				print(length(current_segments))
			}
			odbcCloseAll()
			close(progres)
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
#' for debug object<-ccm (from main_CCM_Meuse.R)
#' 
#' bv<-"Meuse"
#' shpwd<-"C:/Users/cedric.briand/Documents/workspace/EDAdata/dataEDAccm/shape/"
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("map",signature=signature("BaseEdaCCMriversegments"),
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
			#bv_layer<-spChFIDs(bv_layer, as.character(bv_layer@data$wso1_id))
			bv_layer@data$id=0:(nrow(bv_layer@data)-1)
			#assign(x=bvnom,value=bv_layer, envir=.GlobalEnv		
			# todo CHARGER SHAPE EXPORTE CI DESSUS
			# jointure des donnes avec les donnes dans baseEDARHTpate@data récupéré depuis main rht result, premier truc lancé
			# on commence par ne garder que les données qui sont dans le shape
			bv_ccm<-object@data[object@data$wso1_id%in%bv_layer@data$wso1_id,]
			# toutes les données du shape ne sont pas dans le rht, on supprime les quelques lignes
			bv_layer<-bv_layer[bv_layer@data$wso1_id%in%bv_ccm$wso1_id,]
			
			# ci dessous j'ai essayé de renommer l'object avec les wso1_id, c'est trop long !
#			for (i in 1:length(bv_layer@lines)){
#				cat(str_c(i,"\n"))
#				bv_layer@lines[[i]]@ID<-as.character(bv_layer@data$wso1_id[i])
#			}		
			stopifnot(sum(duplicated(object@data$wso1_id))==0)
			stopifnot(nrow(bv_layer)==nrow(bv_ccm))						
			# utilise mod_SpatialDataFrame pour faire la jointure
			bv_layer<-mod_SpatialDataFrame(SpPDF=bv_layer,
					data=bv_ccm,  #  un dataframe
					by.spdf="wso1_id",  # nom de la colonne contenant l'identifiant
					by.data="wso1_id")   # nom de la colone contenant l'indentifiant de data	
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
			pdf(file=str_c(imgwd,"map_",bv,"_",var,".pdf"),width=7,height=7)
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
			print(g)
			dev.off()
			
		})


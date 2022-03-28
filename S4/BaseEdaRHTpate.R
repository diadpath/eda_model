# BaseEdaRHTpate.r  class for EDARHT
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin, Cédric Briand
###############################################################################

#' @title BaseEdaRHTpate class 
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
setClass(Class="BaseEdaRHTpate",
	representation=representation(zonegeo="character",
		traveled_segments="vector",
		datapate="data.frame",
		datadam="matrix",
		rhtmortalities="data.frame") ,
	prototype=prototype(),
	contains="BaseEdaRHT")

setValidity("BaseEdaRHTpate",function(object)
	{
	  # todo develop if necessary	
	})   

#' load method for BaseEdaRHTpate
#' loads the data to the datapate slot
#' @note the table 
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}, Celine Jouanin \email{celine.jouanin@@irstea.fr}
#' for debug object<-baseEdaRHTpate (from main_rht_result.R)
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb",signature=signature("BaseEdaRHTpate"),definition=function(object) {
	  # loading the data for the roe
	  requete<-new("RequeteODBCwhere")
	  requete@baseODBC<-baseODBC # should be the one for dams
	  requete@select= 		"select o.ouv_id,
		  ouv_libelle,
		  libelle as libelle_sous_secteur_hydro,
		  lib_sect as libelle_secteur_hydro,
		  rht_roe.id_drain,
		  vs.module,
		  eno_presenceexutoire,
		  eno_debittotalexutoire,
		  eno_presencegrille25mm,
		  eno_commentaireturbine,
		  eno_debitequipement,
		  eno_puissancemax,
		  typt_libelle,
		  typt_id,
		  turb_enservice,
		  turb_espaceinterbar,	
		  turb_puissance,	
		  turb_debitarmement,
		  turb_hauteurchute,
		  turb_diametre,
		  turb_vitesserotation,
		  turb_nbpales,
		  turb_debitmaxturbine,
		  turb_description,
		  a_conserver
		  from lb.t_ouvrage_ouv o 
		  join lb.sous_secteurlb ss on ouv_csssect=c_ss_sect 
		  join lb.t_turbine_turb on turb_ouv_id=ouv_id
		  join lb.t_ensembleouvrage_eno on eno_ouv_id=ouv_id
		  join lb.tr_typeturbine_typt on turb_typt_id=typt_id
		  left join rht.rht_roe on rht_roe.ouv_id=o.ouv_id
		  left join rht.a_conserver on a_conserver.ouv_id=o.ouv_id
		  left join rht.attributs_rht_fev_2011_vs2 vs on rht_roe.id_drain=vs.id_drain"
	  requete@select<-gsub("\\n"," ",requete@select)
	  requete@select<-gsub("\\t","",requete@select)
	  requete@where=" where a_conserver=TRUE"
	  requete@order_by=" order by libelle_secteur_hydro,ouv_id"
	  requete<-connect(requete) 
	  object@datapate<-requete@query
	  #cat(paste("data from the pate file loaded:",nrow(object@datapatedebit),"lines\n")	
	  return(object)
      # OLD METHOD
#      # loading the data for the roe
#	  requete<-new("RequeteODBCwhere")
#	  requete@baseODBC<-baseODBCrht
#	  requete@select= str_c("select * from ",object@schema,".",object@table)
#	  requete@where="where a_conserver=TRUE"
#	  requete<-connect(requete) 
#	  object@datapate<-requete@query
#	  #cat(paste("data from the pate file loaded:",nrow(object@datapate),"lines\n"))
#	  return(object)
	})
#, 
#			module_p, q75_n, q90_n, q95_n, q975_n, q99_n, 
#			Q75_rht, Q90_rht, Q95_rht, Q975_rht, Q99_rht, 
#			q75_rht_oct_avril, q90_rht_oct_avril, q95_rht_oct_avril, q975_rht_oct_avril, q99_rht_oct_avril
# left join rht.pate_debit_classe on pate_mortalite.id_drain=pate_debit_classe.id_drain

#' This method will get upstream id_drain from EDA for a given drain
#' @returnType object of class BaseEdaRHTmodel
#' @return BaseEdaRHTmodel
#' @author Celine Jouanin \email{celine.jouanin@irstea.fr}
#' for debug object<-baseEdaRHTpate #object<-ba
#' id_drain_=119020 #BAIGTS
setMethod("upstream_segments",signature=signature("BaseEdaRHTpate"),definition=function(object){
	  
      vecteur_id_drain<-object@datapate$id_drain
	  #vecteur_id_drain<-vecteur_id_drain[!is.na(vecteur_id_drain)]
	  requete<-new("RequeteODBC")
	  requete@open<-TRUE
	  requete@baseODBC<-baseODBCdevalpomi # baseODBCrht change 2013 call on lb only
	  nligne<-length(vecteur_id_drain)
	  # I load the data in a matrix of vector with one column
	  patemat<-matrix(list(),nrow=nligne,ncol=1)
	  progres<-winProgressBar(title = "progression upstream_segments",
		  label = paste("progression",
			  min = 0,
			  max = 1), 
		  initial = 0,
		  width = 400)
	  for (i in 1:nligne){
		id_drain<-vecteur_id_drain[i]
		requete@sql<-str_c('select rht.upstream_segments(',id_drain,');')
		requete<-connect(requete) 
		patemat[i,1][[1]]<-requete@query[,1]
		len<-length(requete@query[,1])
		setWinProgressBar(progres,
			i/nligne,
			label = str_c("sgcur :",id_drain,"(",len,")  n=",i,"/",nligne))
	  }
	  odbcCloseAll()	
	  close(progres)
	  object@datadam<-patemat
	  rm(patemat)
	  return(object)
	})



#' exportshape for BaseEdaRHTpate
#' @note create a txt script for shp2pgsql and returns the shape corresponding to the whole bv
#' @returnType Object of class BaseEdapate
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}, Celine Jouanin \email{celine.jouanin@@irstea.fr}
#' for debug object<-baseEdaRHTpate (from main_rht_result.R)
#' bv<-"Gave de Pau-Oloron"
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("exportshape",signature=signature("BaseEdaRHTpate"),definition=function(object,bv,id_drain_aval=NULL){
	  if (is.null(id_drain_aval)) {
		#calcul du drain mer
		vecteur_id_drain<-object@data$id_drain[object@data$bv==bv&!is.na(object@data$bv)]
		my_id_drain<-vecteur_id_drain[1]
		requete<-new("RequeteODBC")
		requete@baseODBC<-baseODBC # change 2013 lien vers rht dans base barrage baseODBCrht baseODBC pointe vers baseODBCbar
		# on a besoin que de la première (toutes sont dans le bassin			
		requete@sql<-str_c('SELECT rht.sea_riversegment(',my_id_drain,');')
		requete<-connect(requete) 
		id_drain_entree<-requete@query[1,1]
		# Remplacement des id_drain mer par les id_drains intermédiaires pour les bv amont
		if(bv %in% "AdourSaufPau")id_drain_entree<-118514
		if(bv %in% "Dronne")id_drain_entree<-105792
		if(bv %in% "Gave de Pau-Oloron")id_drain_entree<-118612
		if(bv %in% "Mayenne")id_drain_entree<-213048
		
	  } else {
		id_drain_entree<-id_drain_aval		
	  }
	  bvnom<-substr(bv,1,3)
	  path<-str_c(shpwd,bvnom)
	  sql<-str_c("select id_drain,ST_transform(ST_SimplifyPreserveTopology(the_geom,50),4326) as the_geom from rht.rhtvs2_loirebretagne where id_drain in (select rht.upstream_segments(",id_drain_entree,")) or id_drain=",id_drain_entree," ;")
	  cmd<-str_c("pgsql2shp -f $",path,"$ -h w3.eptb-vilaine.fr -p 5432 -u postgres -g the_geom -r -k ouvragelb $", sql,"$")
	  cat( "commande à lancer dans une console dos : remplacer $ par doublequote et virer les quote début et fin :\n")
	  cat(cmd)
	  return(object)
	})

#' map method for BaseEdaRHTpate
#' @note first load the shp corresponding to bv, should have  been created by shp2pgsql expotrshape method
#' argument typesortie is there as there can only be one graph per code schunk for sweave
#' zoom=coefficient google to get maps
#' sortie1=>4 graphes TRUE / FALSE
#' midpoint= milieu de pred
#' loct coefficients de positionnement de la légende des percentiles, pour sortie3 (effectifs)
#' décallage en % par rapport au bas et à la gauche
#' locnb localisation de la légende pour les nb
#' loctx localisation de la légende pour les tx
#' locsumnb localisation de la somme pour les
#' # guidetx = "horizontal" si on veut la légende horizontale
#' @returnType Object of class BaseEdapate
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}, Celine Jouanin \email{celine.jouanin@@irstea.fr}
#' for debug object<-baseEdaRHTpate (from main_rht_result.R)
#' object<-ba
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("map",signature=signature("BaseEdaRHTpate"),
    definition=function(object,
        bv,
        id_roe,
        legendlocation="topright",
        titlelegend="Nb ang. (quantiles)",
        espece="anguilles argentées",
		zoom=8,
        sortie1=TRUE,
        sortie2=TRUE,
        sortie3=TRUE,
        sortie4=TRUE,
        loct=c(0.4,0.5),
        locnb=c(0.9,0.6),
        loctx=c(0.1,0.25),
        coltx="white",
		locsumnb=c(0.6,0.95),
        locsumtx=c(0.8,0.95),
        guidetx="vertical",
        mycut=NULL,
        width=7,
        height=7){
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
	  stopifnot(nrow(bv_layer)==nrow(bv_rht))
	  
	  
	  # utilise mod_SpatialDataFrame pour faire la jointure
	  bv_layer<-mod_SpatialDataFrame(SpPDF=bv_layer,
		  data=bv_rht,  #  un dataframe
		  by.spdf="id_drain",  # nom de la colonne contenant l'identifiant
		  by.data="id_drain")   # nom de la colone contenant l'indentifiant de data
	  
	  
	  # str(bv_layer@data)
	  bv_layer[["taux_mortalite"]]<-1-bv_layer[["survie_finale_par_segment"]]
	  #mortalitetable<-as.data.frame(cbind(bv_layer[["id_drain"]],bv_layer[["pred"]],bv_layer[["nb_mort"]],bv_layer[["survie_finale_par_segment"]],bv_layer[["taux_mortalite"]]))
	  #names(mortalitetable)<-c("id_drain","pred","nb_mort","survie","taux_mortalite")
	  #write.table(mortalitetable, file = str_c(datawd,"/dataEDArht/mortalitetable_",bv,".csv"),sep=";",row.names=FALSE)
	  nb_bassin<-sum(bv_layer[["pred"]],na.rm=TRUE)
	  nb_aval_bassin<-sum(bv_layer[["pred"]][!bv_layer[["id_drain"]]%in%object@traveled_segments],na.rm=TRUE)
	  bv_pate<-object@datapate[object@datapate$id_drain%in%bv_layer@data$id_drain,]
	  pate_layer<-readOGR(dsn=str_c(shpwd,"pate.shp"),layer="pate",verbose =FALSE)
	  pate_layer@data$order<-1:nrow(pate_layer@data)
	  #change 2013 pate_layer@data$bv[pate_layer@data$bv=='Gave de Pau-Oloron']<-"Adour"
	  #change 2013 pate_layer@data$bv[pate_layer@data$bv=='AdourSaufPau']<-"Adour"
	  pate_layer<-pate_layer[pate_layer@data$id_drain%in%bv_layer@data$id_drain,] 
	  # certaines colonnes ne sont pas dans le pate layer
	  # on va les chercher dans l'object
	  sub<-object@datapate[c("id_roe","mortalite","mortalitefavorable","mortalitedefavorable",
			  "production_potentielle","production_reelle","nb_mort_potentiel","nb_mort_reel" )]
	  colnames(sub)[1]<-"ouv_id"
	  
	  pate_layer@data<-merge(pate_layer@data,sub,by="ouv_id",all.x=TRUE,all.y=FALSE)
	  pate_layer@data <- pate_layer@data[order(pate_layer@data$order),]
	  nbmort <- bv_layer[["nb_mort"]]
	  ################################
	  # Graphique pour un barrage
	  #################################
	  if (!is.null(id_roe)){
		windows()
		plot(bv_layer,col="grey40")
		# affiche les segments  à l'amont du barrage par appel de upstream_segments	(trait gros)
		if (!id_roe%in%pate_layer@data$ouv_id) stop ("espèce de tarte à la crème choisissez au moins un barrage sur le bon bv")
		barrage_id_drain<-object@datapate$id_drain[object@datapate$id_roe==id_roe]
		requete<-new("RequeteODBC")# CHANGE 2013
		requete@baseODBC<-baseODBC
		requete@sql<-str_c('SELECT rht.upstream_segments(',barrage_id_drain,');')
		requete<-connect(requete) 
		id_drain_amont<-requete@query$upstream_segments
		amont_layer<-bv_layer[bv_layer@data$id_drain%in%id_drain_amont,]
		nb_ar_amont<-sum(amont_layer@data$pred,na.rm=TRUE)
		plot(amont_layer,col="black",lwd=1.5,add=TRUE)
		# affiche les densités sur le bassin 
		mypalette= colorRampPalette(c("red","yellow","green"))
		quant=quantile(x=bv_layer[["pred"]],na.rm=TRUE)
		niveaux= cut(bv_layer[["pred"]],quant,right = FALSE,dig.lab=1)
		niveaux<-as.factor(niveaux)# gsub("\\(","\\]",
		couleur=rev(mypalette(length(quant)))[match(niveaux,levels(as.factor(niveaux)))+1]    #pour avoir les couleurs vert, jaune, orange, rouge (2,3,4,5)         
		plot(bv_layer[bv_layer[["pred"]]>0,],	col="black",lwd=2.5,add=TRUE)
		plot(bv_layer,	col=couleur,add=TRUE,lwd=1.5)
		pourc<-round(nb_ar_amont/nb_bassin,2)
		# affiche un nombre sur le plot au dessus du barrage et en aval du bassin
		#plot(pate_layer,add=TRUE,pch=16,cex=0.8)
		#plot(pate_layer,add=TRUE,pch=16,cex=0.5,col="yellow")
		#2 plots remplacés par :	
		plot(pate_layer,add=TRUE,pch=21,cex=0.8,bg = "grey",col="black")
		thedam_layer<-pate_layer[pate_layer@data$ouv_id%in%id_roe,]
		plot(thedam_layer,col="deepskyblue",pch="*",cex=3, add=TRUE)
		text(x=coordinates(thedam_layer)[1,1],y=coordinates(thedam_layer)[1,2],labels=str_c(round(nb_ar_amont),"(",pourc*100,"%)"),col="deepskyblue3",pos=4,font=2)
		title(paste(bv,id_roe,object@datapate$nom[object@datapate$id_roe==id_roe]))
		tronconaval<-bv_layer[which(bv_layer@data$distance_sea==min(bv_layer@data$distance_sea)),]
		#bbox(tronconaval)
		text(x=mean(bbox(tronconaval)[1,]),y=mean(bbox(tronconaval)[2,]),label=round(nb_bassin))  #nb ang. arrondi
		# la légende
		legend(    x= legendlocation,
			title=titlelegend,
			legend=  gsub(",","-",gsub("\\)","\\[",levels(niveaux))),
			col=c(rev(mypalette(length(quant)))[2:5]),
			lty=1,
			horiz=FALSE,
			bty="n" )
		a<-dev.print(png, file=str_c(imgwd,"map_dam_",id_roe,espece,bv,".png"),width=400, height=400)
		cat("-----------------------------------------------------------\n")
		cat(str_c("Carte pour l'identifiant ",thedam_layer@data$id_roe,
				"=",
				iconv(thedam_layer@data$nom,"UTF8"),
				"\n à ",
				round(as.numeric(thedam_layer@data$dmer)),
				" km de la mer \n"))
		cat(str_c("stock en aval du bassin versant (",bv,")=",round(nb_bassin)," ",espece,"\n"))
		cat(str_c("stock en amont de l'ouvrage =",round(nb_ar_amont)," ",espece,"\n"))
		cat(str_c("soit ",100*pourc, "% de la production totale estimée \n"))
		cat("-----------------------------------------------------------\n")
	  }
	  ######################"
	  # graphique des taux de mortalité
	  ######################
	  
	  if (sortie1){
		windows()
		plot(bv_layer)
		mypalette= colorRampPalette(c("blue","green","yellow","red"))
		quant=seq(from=0,to=1,by=0.2)
		niveaux= cut(bv_layer[["taux_mortalite"]],quant,right = FALSE)
		couleur=mypalette(length(quant)-1)[match(niveaux,levels(as.factor(niveaux)))]   
		plot(bv_layer,col=couleur,add=TRUE)
		#pour n'afficher que les dams du bv correspondant
		plot(pate_layer,add=TRUE,pch=21,cex=1.2,bg = "grey",col="black")
		#title(iconv(paste("Mortalités cumulées au niveau du bassin (en %) ",bv),"UTF8"))
		title(bv)
		mtext(str_c("Mortalite bassin =",100*round(sum(bv_layer[["nb_mort"]],na.rm=TRUE)/sum(bv_layer[["pred"]],na.rm=TRUE),3),"%"))
		legend(    x= legendlocation,
			title=iconv("Taux de mortalité","UTF8"),
			legend=  c("0=aval",gsub(",","-",gsub("\\)","\\[",levels(niveaux)))),
			col=c("black",mypalette(length(quant)-1)),
			lty=1,
			horiz=FALSE,
			bty="n" )
		a<-dev.print(png, file=str_c(imgwd,"map_tx_mort_",espece,bv,".png"),width=400, height=400)
	  }
	  ######################
	  # graphique des nombre tués
	  ######################				
	  if (sortie2){
		windows()
		plot(bv_layer)
		mypalette= colorRampPalette(c("red","yellow","green","blue"))
		nbmort<-bv_layer[["nb_mort"]]
		quant=quantile(nbmort[nbmort>0],na.rm=TRUE)
		niveaux= cut(nbmort,quant,right = TRUE)
		oldlevel<-levels(niveaux)
		niveaux<-as.character(niveaux)
		niveaux[is.na(niveaux)]<-"NA"
		niveaux[nbmort==0]<-0
		
		
		bv_layer@data$class_mort<-niveaux
		couleur=c("grey","midnightblue",rev(mypalette(length(quant)-1)))
		if (0 %in% (levels(as.factor(niveaux)))) {
		  datacouleur<-data.frame(couleur=couleur,class_mort=c("NA","0",oldlevel))
		} else {
		  datacouleur<-data.frame(couleur=couleur[-2],class_mort=c("NA",oldlevel))
		}
		bv_layer@data$num<-1:nrow(bv_layer@data)
		bv_layer@data<-merge(bv_layer@data,datacouleur,by="class_mort")
		bv_layer@data<-bv_layer@data[order(bv_layer@data$num),]# reordering after merge
		#plot(bv_layer)				
		plot(bv_layer,col=bv_layer@data$couleur,add=TRUE,lwd=1)
		plot(bv_layer[nbmort>0,],col=bv_layer@data$couleur[nbmort>0],add=TRUE,lwd=2.5)
		plot(pate_layer,add=TRUE,pch=21,cex=1,bg = "grey",col="black")
		#title(iconv(paste("Mortalités cumulées au niveau du bassin (en %) ",bv),"UTF8"))
		title(bv)
		mtext(str_c("Mortalite bassin = ",round(sum(bv_layer[["nb_mort"]],na.rm=TRUE))," ",espece))
		
		legend( x= legendlocation,
			title=iconv("Mortalité par segments","UTF8"),
			legend=datacouleur$class_mort,
			col=datacouleur$couleur,
			lty=1,
			horiz=FALSE,
			bty="n" )
		a<-dev.print(png, file=str_c(imgwd,"map_nb_mort_",espece,bv,".png"),width=400, height=400)			
	  }
	  
	  ####################"
	  # Sorties impression écran
	  #################		
	  
	  
	  cat(str_c("Moyennes des mortalités par les turbines en aval par segments \n sur le bassin en amont du premier ouvrage = ", round(mean(bv_layer[["taux_mortalite"]],na.rm=TRUE),2),"\n"))
	  bv_layer[["taux_mortalite_all"]]<-bv_layer[["taux_mortalite"]]
	  # on met zéro aux NA on réduite donc la mortalité moyenne
	  bv_layer[["taux_mortalite_all"]][is.na(bv_layer[["taux_mortalite_all"]])]<-0
	  cat(str_c("Moyennes des mortalités de l'ensemble des tronçons \n sur l'ensemble du bassin = ", round(mean(bv_layer[["taux_mortalite_all"]],na.rm=TRUE),2),"\n"))
	  cat(str_c("nombre mort dans les turbines au niveau du bassin = ",round(sum(nbmort,na.rm=TRUE))," ",espece,"\n"))
	  cat(str_c("Taux de mortalité moyen au passage des ouvrages hydroélectriques =",round(mean(bv_pate$mortalite,na.rm=TRUE),2),"\n"))
	  cat(str_c("Production totale du bassin = ",round(sum(bv_layer[["pred"]],na.rm=TRUE))," ",espece,"\n"))
	  cat(str_c("Pourcentage de mortalité par turbines du bassin = ",100*round(sum(nbmort,na.rm=TRUE)/sum(bv_layer[["pred"]],na.rm=TRUE),3),"%","\n"))
	  cat(str_c("Effectif produit en aval des premières turbines = ",round(nb_aval_bassin)," ",espece,"\n"))
	  cat(str_c("soit ",round(100*nb_aval_bassin/sum(bv_layer[["pred"]],na.rm=TRUE),0),"%","\n"))
	  
	  cat("-----------------------------------------------------------\n")
	  
	  ####################"
	  # Graphique ggplot des nb
	  #################
	  if (sortie3|sortie4){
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
		bv_layer_fort<-merge(bv_layer_fort,bv_layer@data[,c("id","pred","taux_mortalite")])
		bv_layer_fortssna<-bv_layer_fort[!is.na(bv_layer_fort$pred),]
		bv_layer_fort<-bv_layer_fort[order(bv_layer_fort$id),]
		pate_layer_fort<-cbind(coordinates(pate_layer),pate_layer@data)
		colnames(pate_layer_fort)[1:2]<-c("long","lat")
		pate_layer_fort$nb_mort_potentiel[is.na(pate_layer_fort$nb_mort_potentiel)]<-0
		pate_layer_fort$nb_mort_reel[is.na(pate_layer_fort$nb_mort_reel)]<-0
		pate_layer_fort<-pate_layer_fort[rev(order(pate_layer_fort$nb_mort_reel,pate_layer_fort$nb_mort_potentiel)),]
		pate_layer_fort$num<-NA
		if (sum(pate_layer_fort$nb_mort_potentiel>0)>10){ 
		  pate_layer_fort$num[1:10]<-1:10
		  pate_layer_fort$num[pate_layer_fort$nb_mort_potentiel==0]<-NA
		} else       					# dans ce cas le nb à écrire est aussi inférieur à 10
		{
		  pate_layer_fort$num<-1:length(pate_layer_fort$num)
		  # puis on met NA au non >0
		  pate_layer_fort$num[pate_layer_fort$nb_mort_potentiel==0]<-NA
		}
		bv_layer_fort$taux_mortalite=100*bv_layer_fort$taux_mortalite
		pate_layer_fort$num2<-1:nrow(pate_layer_fort)
		pate_layer_fort$num2[!is.na(pate_layer_fort$nb_mort_potentiel)&pate_layer_fort$nb_mort_potentiel==0]<-NA
		pate_layer_fort$mortalite<-100*pate_layer_fort$mortalite
		kill<-round(sum(bv_layer[["nb_mort"]],na.rm=TRUE))
		kill<-str_c("Nb mort=",format(kill,big.mark=" "),"=",100*round(sum(nbmort,na.rm=TRUE)/sum(bv_layer[["pred"]],na.rm=TRUE),3),"%")
		pate_layer_fort<<-pate_layer_fort	
		bv_layer_fort<<-bv_layer_fort
		#xspan=location[3]-location[1]
		#yspan=location[4]-location[2]
	  }
	  if (sortie3){	# graphique des nb	
		# il faut transformer le jeu de données en jeu interprétable par ggplot2
		# pour point je récupère juste les latitudes et longitudes avec coordinates 
		pdf(file=str_c(imgwd,"map_nb_mort_2_",espece,bv,".pdf"),width=width,height=height)
		#png(file=str_c(imgwd,"map_nb_mort_2_",espece,bv,".png"),width=1000,height=1000,res=100) # il faut width/res=8 à 10
		
		# découpage
		if(is.null(mycut)){
		  mycut<-quantile(bv_layer_fortssna$pred,c(0,0.2,0.4,0.6,0.8,1))
		  bv_layer_fortssna$quant<-cut(bv_layer_fortssna$pred,mycut)
		  levels(bv_layer_fortssna$quant)<-c("0-20","20-40","40-60","60-80","80-100")
		  lev<-format(mycut,scientific=TRUE,digits=2)
		  nameslev<-c("percentiles",str_c(names(lev),"=",lev)) 
		} else {
		  bv_layer_fortssna$quant<-cut(bv_layer_fortssna$pred,mycut)
		  levels(bv_layer_fortssna$quant)<-str_c(mycut[1:(length(mycut)-1)],"-",
			  mycut[2:length(mycut)])
		  nameslev<-""
		}
		
		# recuperation de la carte
		if (!file.exists(str_c(ddatawd,"/fond",bv,".Rdata"))){
		  fond<-get_map(location=rowMeans(bb),zoom=zoom,source = "google", maptype = 'satellite')
		  save(fond,file=str_c(ddatawd,"/fond",bv,".Rdata"))
		} else load(file=str_c(ddatawd,"/fond",bv,".Rdata"))
		g<-ggmap(fond)
		rect<-geom_rect(aes(xmin=bb[1,1],xmax=bb[1,2],ymin=bb[2,1],ymax=bb[2,2]),fill="black",alpha=0.2) #darken=c(0.5,"b")
		
#			g1<-ggplot(data=pate_layer_fort,aes(x=num2,y=nb_mort_potentiel))+ geom_bar(stat="identity")+
#					scale_color_brewer()+ theme_bw()+xlab("")+ylab("")
	    if (nrow(pate_layer_fort[pate_layer_fort$nb_mort_potentiel==0,])>0){
		  g<-g+	scal+rect+
			  geom_path( aes(long,lat,group=group),col="grey60",data=bv_layer_fort,lwd=0.1,alpha=1)+
			  geom_path( aes(long,lat,group=group,col=quant),data=bv_layer_fortssna,lwd=0.2)+						
			  #scale_colour_gradientn(colours = rainbow(7))+
			  scale_colour_brewer(name=expression(n[i]),palette="YlOrRd")+
			  geom_point(aes(long,lat,size=nb_mort_potentiel),data=pate_layer_fort[pate_layer_fort$nb_mort_potentiel==0,],col="chartreuse",alpha=0.7)+ # ,show.guide=FALSE does not work
			  geom_point(aes(long,lat,size=nb_mort_potentiel),data=pate_layer_fort[pate_layer_fort$nb_mort_potentiel!=0,],col="skyblue",alpha=0.7)+
			  geom_point(aes(long,lat,size=nb_mort_reel),data=pate_layer_fort[pate_layer_fort$nb_mort_potentiel!=0,],col="navy",alpha=0.7)+
			  scale_size_continuous(name=expression(N["\u2021"]&N["\u2020"]),range=c(3,10))+
			  geom_text(aes(long,lat,label=num),col="white",data=pate_layer_fort,size=3,fontface=2)+						
			  annotate("text",x=rep(xlegend,length(nameslev)),y=seq(from=ylegend,to=ylegendlow,length.out=length(nameslev)),label=nameslev,
				  col="white",hjust=0,size=3)+
			  annotate("text",x=bb[1,1]+locsumnb[1]*rangex,y=bb[2,1]+locsumnb[2]*rangey,label=kill,size=3,col="white")+
			  theme(legend.key = element_rect(colour = NA, fill = 'grey20'),
				  legend.position=locnb,
				  legend.text = element_text(size = 10, colour = 'white'), 
				  legend.title = element_text(size = 10, face = "bold", hjust = 0, colour = 'white'),
				  legend.box='horizontal',
				  legend.background = element_rect(colour = NA, fill = NA))			
		  print(g)
		  dev.off()
		  
		}else {
		  g<-g+	scal+rect+
			  geom_path( aes(long,lat,group=group),col="grey60",data=bv_layer_fort,lwd=0.1,alpha=1)+
			  geom_path( aes(long,lat,group=group,col=quant),data=bv_layer_fortssna,lwd=0.2)+						
			  #scale_colour_gradientn(colours = rainbow(7))+
			  scale_colour_brewer(name=expression(n[i]),palette="YlOrRd")+
			  #geom_point(aes(long,lat,size=nb_mort_potentiel),data=pate_layer_fort[pate_layer_fort$nb_mort_potentiel==0,],col="chartreuse",alpha=0.7)+ # ,show.guide=FALSE does not work
			  geom_point(aes(long,lat,size=nb_mort_potentiel),data=pate_layer_fort[pate_layer_fort$nb_mort_potentiel!=0,],col="skyblue",alpha=0.7)+
			  geom_point(aes(long,lat,size=nb_mort_reel),data=pate_layer_fort[pate_layer_fort$nb_mort_potentiel!=0,],col="navy",alpha=0.7)+
			  scale_size_continuous(name=expression(N["\u2021"]&N["\u2020"]),range=c(3,10))+
			  geom_text(aes(long,lat,label=num),col="white",data=pate_layer_fort,size=3,fontface=2)+						
			  annotate("text",x=rep(xlegend,length(nameslev)),y=seq(from=ylegend,to=ylegendlow,length.out=length(nameslev)),label=nameslev,
				  col="white",hjust=0,size=3)+
			  annotate("text",x=bb[1,1]+locsumnb[1]*rangex,y=bb[2,1]+locsumnb[2]*rangey,label=kill,size=3,col="white")+
			  theme(legend.key = element_rect(colour = NA, fill = 'grey20'),
				  legend.position=locnb,
				  legend.text = element_text(size = 10, colour = 'white'), 
				  legend.title = element_text(size = 10, face = "bold", hjust = 0, colour = 'white'),
				  legend.box='horizontal',
				  legend.background = element_rect(colour = NA, fill = NA))			
		  print(g)
		  dev.off()
		}
	  }
	  
	  ####################"
	  # Graphique ggplot des taux
	  #################
	  if (sortie4){
		pdf(file=str_c(imgwd,"map_tx_mort_2_",espece,bv,".pdf"),width=width,height=height)
		#ce<-readOGR(dsn=str_c(shpwd,"ce.shp"),layer="ce",verbose =FALSE)
		#ce_fort<-fortify(ce)
		#api_key<-"c7542bbfd6d64a05977489c38b739b2d"
		#fond2<-get_map(location=location,source = "osm", maptype = 'satellite',) #999 #1181 # 17016
		#g<-ggmap(fond2,darken=c(0.4,"darkblue"))
		if (!file.exists(str_c(ddatawd,"/fond2",bv,".Rdata"))){
		  fond2<-get_map(location=rowMeans(bb),zoom=zoom,source = "stamen", maptype = "toner")
		  save(fond2,file=str_c(ddatawd,"/fond2",bv,".Rdata"))
		} else load(file=str_c(ddatawd,"/fond2",bv,".Rdata"))				
		theme_black <- function (base_size = 12,base_family="",position=c(0.85,0.6)){
		  theme_grey(base_size=base_size,base_family=base_family) %+replace%
			  theme(
				  axis.line = element_blank(), 
				  axis.text.x = element_text(size = base_size * 0.8, colour = 'white', lineheight = 0.9, vjust = 1), 
				  axis.text.y = element_text(size = base_size * 0.8, colour = 'white', lineheight = 0.9, hjust = 1), 
				  axis.ticks = element_line(colour = "white", size = 0.2), 
				  axis.title.x = element_text(size = base_size, colour = 'white', vjust = 1), 
				  axis.title.y = element_text(size = base_size, colour = 'white', angle = 90, vjust = 0.5), 
				  axis.ticks.length = unit(0.3, "lines"), 
		                    
				  legend.background = element_rect(colour = NA, fill = 'black'), 
				  legend.key = element_rect(colour = NA, fill = 'black'), 
				  legend.key.size = unit(1.2, "lines"), 
				  legend.key.height = NULL, 
				  legend.key.width = NULL,     
				  legend.text = element_text(size = base_size * 0.8, colour = 'white'), 
				  legend.title = element_text(size = base_size * 0.8, face = "bold", hjust = 0, colour = 'white'), 
				  legend.position = position, 
				  legend.text.align = NULL, 
				  legend.title.align = NULL, 
				  legend.direction = "vertical", 
				  legend.box = NULL,    
				  
				  panel.background = element_rect(fill = "black", colour = NA), 
				  panel.border = element_rect(fill = NA, colour = "white"), 
				  panel.grid.major = element_blank(), 
				  panel.grid.minor = element_blank(), 
				  panel.spacing = unit(0.25, "lines"), 
				  
				  strip.background = element_rect(fill = "grey30", colour = "grey10"), 
				  strip.text.x = element_text(size = base_size * 0.8, colour = 'white'), 
				  strip.text.y = element_text(size = base_size * 0.8, colour = 'white', angle = -90), 
				  
				  plot.background = element_rect(colour = 'black', fill = 'black'), 
				  plot.title = element_text(size = base_size * 1.2, colour = "white"), 
				  plot.margin = unit(c(1, 1, 0.5, 0.5), "lines")
			  )
		}
		rect<-geom_rect(aes(xmin=bb[1,1],xmax=bb[1,2],ymin=bb[2,1],ymax=bb[2,2]),fill="black",alpha=0.2) #darken=c(0.5,"b")
		if (guidetx=="horizontal") {
		  monguide<-guides(size=guide_legend(direction = "horizontal", title.position = "top",
				  label.position="bottom", label.hjust = 0.5, label.vjust = 0.5),
			  colour=guide_colorbar(direction = "horizontal", barwidth = 10,title.position = "top",
				  label.position="bottom", label.hjust = 0.5, label.vjust = 0.5)
		  )
		} else monguide<-guides(size=guide_legend(direction = "vertical"),barheight=10)
		g<-ggmap(fond2,extent='panel', maprange = TRUE)				
		g<-g+	scal+rect+
			geom_path( aes(long,lat,group=group,col=taux_mortalite),data=bv_layer_fort)+
			scale_colour_gradientn(name=expression(tau[zeta]),colours=rich.colors(32)[5:32])+
			#scale_colour_gradient2(name=iconv("Taux mortalité cumulé \n à la dévalaison","UTF8"),low=muted("blue"),mid = "orange",high="red",midpoint = 50)+
			geom_point(aes(long,lat,size=mortalite),data=pate_layer_fort,col="white",alpha=0.8)+
			scale_size_continuous(name=expression(bar(tau)),range=c(1.5,6))+
			scal+theme_black(position=loctx)+
			annotate("text",col=coltx,x=bb[1,1]+locsumtx[1]*rangex,y=bb[2,1]+(locsumtx[2]+0.03)*rangey,label=str_c("bar(tau[zeta])==",
					100*round(mean(bv_layer[["taux_mortalite_all"]],na.rm=TRUE),3)),size=4,hjust=0,parse=TRUE)+
			annotate("text",col=coltx,x=bb[1,1]+locsumtx[1]*rangex,y=bb[2,1]+(locsumtx[2]-0.03)*rangey,label=str_c("bar(bar(tau))==",
					100*round(mean(bv_pate$mortalite,na.rm=TRUE),3)),size=4,hjust=0,parse=TRUE)+
			monguide+theme(legend.box='horizontal')
		
		print(g)
		dev.off()				
		
		
		
	  }
	  list_sauv<-list("mean_tau_zetta_up"=round(mean(bv_layer[["taux_mortalite"]],na.rm=TRUE),3),
		  "mean_tau_zetta"=round(mean(bv_layer[["taux_mortalite_all"]],na.rm=TRUE),3),
		  "Ndagger(sumnbmort)"=round(sum(nbmort,na.rm=TRUE)),
		  "Ndagger"=round(sum(pate_layer@data$nb_mort_reel,na.rm=TRUE)),
		  "Nddagger"=round(sum(pate_layer@data$nb_mort_potentiel,na.rm=TRUE)),
		  "mean_tau"=round(mean(bv_pate$mortalite,na.rm=TRUE),3),
		  "N"=round(sum(bv_layer[["pred"]],na.rm=TRUE)),
		  "T_dagger"=100*round(sum(nbmort,na.rm=TRUE)/sum(bv_layer[["pred"]],na.rm=TRUE),3),
		  "Ndown"=round(nb_aval_bassin))
	  
	  save(list_sauv,file=str_c(ddatawd,"/list_sauv",espece,bv,".Rdata"))
	  bv_layer<<-bv_layer
#			x11()
#			df<-data.frame(x=1:10,y=1:10)
#			g1<-ggplot(data=pate_layer_fort,aes(x=num2,y=nb_mort_potentiel))+ geom_bar(stat="identity")+
#					scale_color_brewer()+ theme_bw()+xlab("")+ylab("")+theme_bw()	
#			g2<-ggplot(data=pate_layer_fort[1:10,],aes(x=num2,y=nb_mort_potentiel))+ geom_bar(stat="identity")+
#					scale_color_brewer()+ theme_bw()+xlab("")+ylab("")+theme_bw()	
#			xscal<- scale_x_continuous("", breaks=NULL,limits=c(0,10))
#			yscal<-scale_y_continuous("", breaks=NULL,limits=c(0,10))
#			scal<-list(xscal, yscal)
#			gg1<-ggplotGrob(g1)
#			gg2<-ggplotGrob(g2)
#			ggplot(df, aes(x = x, y = y)) +
#					annotation_raster(test, xmin = 0, xmax = 8,
#							ymin = 0, ymax = 10)+theme_bw()+scal+
#					annotation_custom(gg1,xmin = 6, xmax = 10,
#							ymin = 7, ymax = 10)+
#					annotation_custom(gg2,xmin = 6, xmax = 10,
#							ymin = 0, ymax = 5)	
	  
	})


#' this function applies mortality for each segment
#' the data.frame rhtmortalities is filled with segments upstream from dam, each column corresponds to a dam
#' object<-ba
#' 
setMethod("segment_mortality",signature=signature("BaseEdaRHTpate"),definition=function(object){
	  # create matrix
	  # reduction aux id_drains presents en amont des barrages
	  object@traveled_segments<-integer()
	  for (i in 1:nrow(object@datadam)){#
		svMisc::progress(value=i,max.value=nrow(object@datadam), progress.bar=TRUE)
		vect<-unlist(object@datadam[i,1])
		if (length(vect)>0) object@traveled_segments<-unique(c(object@traveled_segments,vect))
	  }
	  object@rhtmortalities <-as.data.frame(matrix(nrow=length(object@traveled_segments),ncol=nrow(object@datadam)))
	  colnames(object@rhtmortalities)<-object@datapate$id_roe
	  rownames(object@rhtmortalities)<-as.character(object@traveled_segments)
	  for (i in 1:nrow(object@datadam)){
		vect<-unlist(object@datadam[i,1]) # données correspondant au premier ouvrage et à la première ligne de datapate
		object@rhtmortalities[object@traveled_segments%in%vect,i]<-
			object@datapate$mortalite[i]
	  }
	  object@rhtmortalities[is.na(object@rhtmortalities)]<-0 # mortalite de 0% si pas de turbine
	  #write.table(object@rhtmortalities, file = str_c(datawd,"/dataEDArht/rhtmortalite.csv"),sep=";",row.names=FALSE)
	  # calcul du produit cumule
	  result<-cbind(as.numeric(rownames(object@rhtmortalities)),
		  apply(object@rhtmortalities,1,function(X)prod(1-X)))
	  colnames(result)<-c("id_drain","survie_finale_par_segment")
	  #write.table(result, file = str_c(datawd,"/dataEDArht/survie_finale_par_segment.csv"),sep=";",row.names=FALSE)
	  # ci dessous pour ne pas avoir de survie_finale_par_segment.x...
	  if ("survie_finale_par_segment" %in% colnames(object@data)){
		object@data<-object@data[-match("survie_finale_par_segment",colnames(object@data))]
	  }
#			# si il reste à trainer des scories
#			if ("mortalite_cumulee" %in% colnames(object@data)){
#				object@data<-object@data[-match("mortalite_cumulee",colnames(object@data))]
#			}
	  object@data<-merge(object@data,result,by="id_drain",all.x=TRUE,all.y=FALSE)
	  mort<-1-object@data$survie_finale_par_segment
	  mort[is.na(mort)]<-0
	  object@data$nb_mort<-mort*object@data$pred
	  
	  # From this calculation of the the mortality of each dam (in number)
	  # On veut savoir le nombre de saumons produit en amont de chaque barrage
	  # les données sur les id_drains amont sont stockés dans object@datadam
	  progres<-winProgressBar(title = "Productions amont",
		  label = paste("progression",
			  min = 0,
			  max = 1), 
		  initial = 0,
		  width = 400)
	  requete<-new("RequeteODBC")
	  requete@open<-TRUE
	  requete@baseODBC<-baseODBCdevalpomi 
	  #pour chaque ouvrage
      # id_drain = 231771
      z=0
      zmax= length(object@datapate$id_drain)
      
      
	  for (id_drain in unique(object@datapate$id_drain)){
		#========================================
        
        indices = which(object@datapate$id_drain==id_drain)     
        ordre<-order(object@datapate[indices,"dist_amont_drain"],decreasing=TRUE)
        indices <- indices[ordre]

        survies_cumulees_dans_drain <- 1 # defaut pour avoir quelque chose à j = 1
        for (j in 1:length(indices)){
          
          i=indices[j]
		  id_roe<-object@datapate$id_roe[i]		

          survies_cumulees_dans_drain<-survies_cumulees_dans_drain*(1 - object@datapate$mortalite[i])
		  
          #recherche de la mortalité cumulée des ouvrages à l'aval	 
    
          
		  requete@sql<-str_c("select cast(unnest(regexp_split_to_array(ltree2text(chemin),E'\\\\.+')) as integer) from rht.rhtvs2_loirebretagne where id_drain=",id_drain)
		  requete<-connect(requete) 
		  parcours_aval<-requete@query[,1]
          
		  #parcours_aval<-parcours_aval[-length(parcours_aval)]# on ne veut pas du segment lui même ... ben si en fait !
		  # le parcours aval comprends l'ouvrage lui même puisqu'on l'assigne aux tronçons amont			
		  ouvrages_aval<-object@datapate[object@datapate$id_drain%in%parcours_aval & object@datapate$id_drain != id_drain,]
          
          setWinProgressBar(progres,
	          z/zmax,
	          label = str_c("damcur :",id_roe,"(aval=",str_c(ouvrages_aval$id_roe,collapse="-"),")  n=",z,"/",zmax))
          
          
          
		  if (nrow(ouvrages_aval)>0){					
			survieaval<-prod(1-ouvrages_aval$mortalite)				
		  } else survieaval <- 1
          
          # on multiplie par la survie dans le drain, cette survie inclue l'ouvrage lui meme
          # car les segments amont ont appliqué sa mortalite dans survie_finale_par_segment
          # et tous les ouvrages en aval de celui ci au sein du même drain
    
          # 
    
          survieaval <- survieaval*survies_cumulees_dans_drain
          
          

		  # Calcul pour le bassin versant situé à l'amont de l'ouvrage --------------------
		  
		  indx_id_drains_amont<-object@data$id_drain%in%object@datadam[[i]]
		  production<-object@data[indx_id_drains_amont,"pred"]						
		  #vecteur des survies en amont
		  survie<-object@data$survie_finale_par_segment[indx_id_drains_amont]
		  #vecteur des survies augmenté des survies aval (0<survieaval<1 donc ça augmente)
		  survieamont<-survie/survieaval
		  object@datapate[i,"production_potentielle"]<-sum(production,na.rm=TRUE)
		  object@datapate[i,"production_reelle"]<-sum(production*survieamont,na.rm=TRUE)
          # pour la boucle suivante

        }
        z=z+1
      }
	  #========================================
	  odbcCloseAll()	
	  close(progres)
	  
	  object@datapate$nb_mort_potentiel<-object@datapate$mortalite*object@datapate$production_potentielle
	  object@datapate$nb_mort_reel<-object@datapate$mortalite*object@datapate$production_reelle
	  if (round(sum(object@data$nb_mort,na.rm=TRUE))!=round(sum(object@datapate$nb_mort_reel,na.rm=TRUE)))
		print(str_c("Attention : sum(object@data$nb_mort)=",round(sum(object@data$nb_mort,na.rm=TRUE))," sum(object@datapate$nb_mort_reel)=",round(sum(object@datapate$nb_mort_reel,na.rm=TRUE))))
	  return(object)
	})

#' this function applies mortality for each segment
#' the data.frame rhtmortalities is filled with segments upstream from dam, each column corresponds to a dam
#' object<-baseEdaRHTpate
#' 




upstream_iddrain<-function(id_drain){
  #id_drain du bassin versant amont
  requete<-new("RequeteODBC")
  requete@open<-TRUE
  requete@baseODBC<-baseODBC # baseODBCrht
  requete@sql<-str_c('SELECT rht.upstream_segments(',id_drain,');')
  requete<-connect(requete) 
  odbcCloseAll()
  id_drain_bv<-requete@query$upstream_segments
  id_drain_bv<-c(id_drain,id_drain_bv)
  return(id_drain_bv)
}


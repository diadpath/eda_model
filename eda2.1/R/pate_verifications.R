# 
# 
# Author: cedric.briand
###############################################################################
load(file=str_c(datawd,"/dataEDArht/baseEdaRHTpate.Rdata"))
object<-baseEdaRHTpate #(from main_rht_result.R)
bv<-"Adour"
id_roe<-"ROE44851"
necessary = c('sp', 'maptools','rgdal')
if(!all(necessary %in% installed.packages()[, 'Package']))
	install.packages(c('sp', 'maptools','rgdal'), dep = T)
library(sp)
library(maptools)
library(rgdal)
source("EDACCM/fonctions_graphiques.r")
library(lattice)
bvnom<-substr(bv,1,3) #select the first three characters of each name
cat(str_c("1- loading data corresponding to the shapefile : ",bv," named ",bvnom,".shp" ))
bv_layer<-readOGR(dsn=str_c(shpwd,bvnom,".shp"),layer=bvnom)
bv_rht<-object@data[object@data$id_drain%in%bv_layer@data$id_drain,]
# toutes les données du shape ne sont pas dans le rht, on supprime les quelques lignes
bv_layer<-bv_layer[bv_layer@data$id_drain%in%bv_rht$id_drain,]
stopifnot(nrow(bv_layer)==nrow(bv_rht))
plot(bv_layer)

# utilise mod_SpatialDataFrame pour faire la jointure
bv_layer<-mod_SpatialDataFrame(SpPDF=bv_layer,
		data=bv_rht,  #  un dataframe
		by.spdf="id_drain",  # nom de la colonne contenant l'identifiant
		by.data="id_drain")   # nom de la colone contenant l'indentifiant de data


# je cherche à vérifier si les résultats concernent bien l'ensemble de l'Adour
my_id_drain<-object@datapate$id_drain[1] # n'importe lequel c'est pour aller chercher l'id drain entrée du bassin
requete<-new("RequeteODBC")
requete@baseODBC<-baseODBCrht
requete@open=TRUE
requete@sql<-str_c('SELECT rht.sea_riversegment(',my_id_drain,');')
requete<-connect(requete) 
id_drain_entree<-requete@query[1,1] #118671
requete@sql<-str_c("select id_drain,the_geom from rht.rhtvs2 where id_drain in (select rht.upstream_segments(",id_drain_entree,"));")
requete<-connect(requete)
rht_bv=requete@query
odbcCloseAll()
stopifnot(nrow(rht_bv)==nrow(bv_layer@data)) # Ouf

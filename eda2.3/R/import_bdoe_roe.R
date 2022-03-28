# Name : import_bdoe_roe.R
# Date : Date
# Author: cedric.briand
###############################################################################

#https://www.data.gouv.fr/en/datasets/les-referentiels-des-obstacles-a-lecoulement-sur-les-cours-deau-roe/
# les données sont exportées par Mathilde, elles sont dans un répertoire c'est
# un ensemble de fichiers csv
require("RPostgreSQL")
require("sqldf")
thewd<-"F:/eda/data/eda2.3/damsfr/Export BDOE/export_csv_total_bd/"
fi <-list.files("F:/eda/data/eda2.3/damsfr/Export BDOE/export_csv_total_bd")
# i=1
for (i in 1:length(fi)){
  filename<-fi[i]
  tablename <- gsub(".csv","",filename)
  dat <- read.table(str_c(thewd,filename),sep=";",header=TRUE)
  colnames(dat) <- stringi::stri_trans_general(colnames(dat), "latin-ascii")
  colnames(dat) <- gsub("*.\\.\\.","", colnames(dat))
  sqldf(str_c("DROP TABLE if exists bdoe.",tablename))
  sqldf(str_c("CREATE TABLE bdoe.",tablename," as select * from dat"))
  }


# http://www.sandre.eaufrance.fr/atlas/srv/fre/catalog.search#/metadata/5a2cdc66-36be-4bc7-be00-e04736bc7ba6
# METROPOLE
# http://www.sandre.eaufrance.fr/atlas/srv/fre/catalog.search#/metadata/070df464-73d3-4c00-be2f-93f2a97ef8f5

url <- "https://services.sandre.eaufrance.fr/geo/obs?SERVICE=WFS&VERSION=2.0.0&REQUEST=GetFeature&typename=ObstEcoul_FXX&SRSNAME=EPSG:2154&OUTPUTFORMAT=SHAPEZIP"
tempfile <- "C:/temp/roe/ObstEcoul-shp.zip"
exdir <- "C:/temp/roe/files"
# attention de ne pas oublier le wb
download.file(url, tempfile,cacheOK=FALSE,mode="wb") 
#trying URL 'https://services.sandre.eaufrance.fr/geo/obs?SERVICE=WFS&VERSION=2.0.0&REQUEST=GetFeature&typename=ObstEcoul_FXX&SRSNAME=EPSG:2154&OUTPUTFORMAT=SHAPEZIP'
#Content type 'application/zip' length unknown
#downloaded 16.8 MB
unzip(tempfile, exdir=exdir) # warning corrupt files
stopifnot(list.files(exdir))
system2("psql",args='-U postgres -c "drop table if exists roe.roe CASCADE" eda2.3')
system2("psql",args='-U postgres -c "create schema roe" eda2.3')
system2(command='shp2pgsql', args='-s 2154-d -g geom -k -I -D "C:/temp/roe/files/ObstEcoul_FXX.shp" roe.roe',stdout= "C:/temp/roe/roe.sql")
roe_file <- file("C:/temp/roe/roe.sql", open = "rw")
# I need to append the right encoding below could have worked with argument -W
roe_lines <- readLines(roe_file)
#roe_lines[1:10]
# après pas mal d'essais errerus
roe_lines[1] <- "SET CLIENT_ENCODING TO 'LATIN1';"
writeLines(roe_lines, con = "C:/temp/roe/roe1.sql", sep = "\n")
close(roe_file)
system2("psql",args='-U postgres -f "C:/temp/roe/roe1.sql" eda2.3')

#----------------------------------------------------------------------

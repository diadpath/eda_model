# Name : GT2_obstacles.R
# Date : 12/11/2018
# Author: cedric.briand & Maria Mateo
###############################################################################
# create folder EDA/sudoang (update to head)
#  sessionInfo() 

obj<-ls(all=TRUE)
obj<-obj[!obj%in%c("passworddistant","passwordlocal")]
datawd<-"C:/workspace/EDAdata"
edawd="C:/workspace/EDA/"
getUsername <- function(){
	name <- Sys.info()[["user"]]
	return(name)
}
memory.limit(size =4000)
if(getUsername() == 'cedric.briand') setwd("C:/workspace/EDA/")
if(getUsername() == 'maria.mateo') setwd("C:/workspace/EDA/")
require(sqldf)
require(RPostgreSQL)
require(stringr)
require(rgeos)
require(Hmisc)
require(ggplot2)
library(RODBC)
library(stacomirtools)
require(sp)
library(dplyr)
require(sf)
require(XLConnect)
require(sqlpetr) # install.packages("rlang")
#library(readODS)
options(sqldf.RPostgreSQL.user = "postgres", 
		sqldf.RPostgreSQL.password = passwordlocal,
		sqldf.RPostgreSQL.dbname = "eda2.3",
		sqldf.RPostgreSQL.host = "localhost",#  1.100.1.6
		sqldf.RPostgreSQL.port = 5432)
open_in_excel <- function(some_df){
	tFile<-paste("C:/temp/",gsub("\\\\","",tempfile(fileext=paste0(substitute(some_df), ".csv"),tmpdir="")),sep="")
	write.table(some_df, tFile, row.names=F, sep=";", quote=F)
	system(paste('open -a \"/ProgramData/Microsoft/Windows/Start Menu/Programs/Microsoft Office/Microsoft Excel 2010\"', tFile))
}

# Connect to the PostGis database from R with sqlpetr
con <- sp_get_postgres_connection(
		host = "localhost",
		dbname = "eda2.3",
		port = 5432,
		user = "postgres",
		password = passwordlocal,
		seconds_to_test = 30, 
		connection_tab = TRUE
)

# To save the hpp shapefiles:
#setwd("C:\\use\\azti\\sudoang\\data\\GT2_Obstacles\\hpp_spain_portugal")

#############################################################################
# OBSTACLES DATA TO INSERT IN POSTGRESQL
# 		Some of the data has been imported directly from QGis to PostgreSQL
#############################################################################

############################################################################################
#### fichas table (sent by Belen Muñoz) - 

## Data from Spanish Inventory of Dams

path <- "C://workspace//EDAdata//sudoang//fichas.csv"
ebro_datos<- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)
str(spain_obstruction)

spain_obstruction<-killfactor(spain_obstruction)
colnames(spain_obstruction) <- stringi::stri_trans_general(colnames(spain_obstruction),"ASCII-Latin")
colnames(spain_obstruction)[1] <- "PRESA"
colnames(spain_obstruction)[34] <- "CAU_PUNTA_2"
colnames(spain_obstruction)[36] <- "CAU_PUNTA_3"


sqldf("drop table  if exists sudoang.spain_obstruction")
sqldf("create table sudoang.spain_obstruction as select * from spain_obstruction")


############################################################################################
#### Tiposdeturbinas Endesa Anguila table (sent by Cristina Rivero Fernández) - 

## HPP from aelec (association of electric power companies)

path <- "C://workspace//EDAdata//sudoang//Tiposdeturbinas Endesa Anguila.csv"
spain_obstruction_hpp_bis <- readr::read_csv2(path)
str(spain_obstruction_hpp_bis) ## 26 obs. of  13 variables

# TODO Code for Francis vertical and horizontal?
spain_obstruction_hpp_bis$turb_type_code[spain_obstruction_hpp_bis$turb_type == "Francis" & 
				spain_obstruction_hpp_bis$position == "Vertical"] <- ""
spain_obstruction_hpp_bis$turb_type_code[spain_obstruction_hpp_bis$turb_type == "Francis" & 
				spain_obstruction_hpp_bis$position == "Horizontal"] <- ""

# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
spain_obstruction_hpp_bis <- st_as_sf(spain_obstruction_hpp_bis, coords = c("x", "y"), crs = 25830)
spain_obstruction_hpp_bis <- st_transform(x = spain_obstruction_hpp_bis, crs = 3035)

# Id of HPP
spain_obstruction_hpp_bis <- spain_obstruction_hpp_bis%>%
		mutate(sta_id = 1:n())%>%
		mutate(id=paste0("SPH_",sta_id))
str(spain_obstruction_hpp_bis) ## 26 obs. of  14 variables

st_write(spain_obstruction_hpp_bis, dsn = con, layer = "spain_obstruction_hpp_bis", overwrite = TRUE, append = FALSE)

# Saving the shapefile -> be careful: getwd() = "C:/eclipse"
#st_write(spain_obstruction_hpp_bis, "spain_obstruction_hpp_bis.shp", driver="ESRI Shapefile")


############################################################################################
#### edp_plantilla_obstaculos_SUDOANG.1 table (sent by Cristina Rivero Fernández) - 
# TODO
## HPP from edp company (https://www.edpenergia.es/institucional/es/centrales-hidraulicas-1.html)


######################################################################################
#### AMBER Data (sent by rosa del Amo)

#Note for some reasons reading the file as xls, as csv as txt stopped for no reason line 1441
# I've tried many things without success, below finally a solution that works

path <- "C://workspace//EDAdata//sudoang//AMBER_ATLAS_2018_02_19_app.csv"
amber<- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
    stringsAsFactors=FALSE)
str(amber)
amber$Longitude_WGS84 <- as.numeric(amber$Longitude_WGS84)
amber$Latitude_WGS84 <- as.numeric(amber$Latitude_WGS84)

colnames(amber) <- tolower(colnames(amber))
colnames(amber)[1] <- "dbname_"		# María had problem with the name of column "DBName"

sqldf("drop table if exists sudoang.amber")
sqldf("create table sudoang.amber as select * from amber")

strsplit(amber$Longitude_WGS84,split="\\.")
DD = d + (min/60) + (sec/3600)


############################################################################################
#### PO-Grandes e medias PGRH2_INFRAESTRUTURAS_HIDRAULICAS_ENG table

## Data from APA? (sent by Rosa del Olivo: AMBER project)
path <- "C://workspace//EDAdata//sudoang//PO-Grandes e medias PGRH2_INFRAESTRUTURAS_HIDRAULICAS_ENG.xlsx"
file.exists(path)
gdata::sheetNames(path)
portugal_obstruction <- gdata::read.xls(path, sheet="InfraestruturasHidráulicas") 
str(portugal_obstruction)
portugal_obstruction<-killfactor(portugal_obstruction)
colnames(portugal_obstruction) <- stringi::stri_trans_general(colnames(portugal_obstruction),"ASCII-Latin")
portugal_obstruction = portugal_obstruction[-1,]	# the first line includes some comments of columns

## Change the name of columns because they are long and in portuguese
colnames(portugal_obstruction)[1] <- "name"
colnames(portugal_obstruction)[2] <- "coordinates_m"
colnames(portugal_obstruction)[3] <- "coordinates_p"
colnames(portugal_obstruction)[4] <- "code_water_body"
colnames(portugal_obstruction)[5] <- "name_water_body"
colnames(portugal_obstruction)[6] <- "category"
colnames(portugal_obstruction)[7] <- "rh"
colnames(portugal_obstruction)[8] <- "type_barrier"
colnames(portugal_obstruction)[9] <- "type_barrier_height"
colnames(portugal_obstruction)[10] <- "type_discharge"
colnames(portugal_obstruction)[11] <- "status"
colnames(portugal_obstruction)[12] <- "use"
colnames(portugal_obstruction)[13] <- "year_construction"
colnames(portugal_obstruction)[14] <- "height_altura_m"
colnames(portugal_obstruction)[15] <- "height_alturabardata_m"
colnames(portugal_obstruction)[16] <- "flooded_area_km2"
colnames(portugal_obstruction)[17] <- "volume_hm3"
colnames(portugal_obstruction)[18] <- "turb_max_flow"
colnames(portugal_obstruction)[19] <- "downstream_dam"
colnames(portugal_obstruction)[20] <- "rce"
colnames(portugal_obstruction)[21] <- "regularization_index"
colnames(portugal_obstruction)[22] <- "annual_flow_dam_section_hm3"
colnames(portugal_obstruction)[23] <- "fish_passage"
colnames(portugal_obstruction)[24] <- "type_fish_passage"
colnames(portugal_obstruction)[25] <- "length_water_body_dam_restitution_downs_km"
colnames(portugal_obstruction)[26] <- "comments_1"
colnames(portugal_obstruction)[27] <- "comments_2"

portugal_obstruction$coordinates_m <- as.numeric(portugal_obstruction$coordinates_m)
portugal_obstruction$coordinates_p <- as.numeric(portugal_obstruction$coordinates_p)
portugal_obstruction$year_construction <- as.numeric(portugal_obstruction$year_construction)
portugal_obstruction$height_altura_m <- as.numeric(portugal_obstruction$height_altura_m)
portugal_obstruction$height_alturabardata_m <- as.numeric(portugal_obstruction$height_alturabardata_m)
portugal_obstruction$flooded_area_km2 <- as.numeric(portugal_obstruction$flooded_area_km2)
portugal_obstruction$volume_hm3 <- as.numeric(portugal_obstruction$volume_hm3)
portugal_obstruction$turb_max_flow <- as.numeric(portugal_obstruction$turb_max_flow)
portugal_obstruction$regularization_index <- as.numeric(portugal_obstruction$regularization_index)
portugal_obstruction$annual_flow_dam_section_hm3 <- as.numeric(portugal_obstruction$annual_flow_dam_section_hm3)
portugal_obstruction$length_water_body_dam_restitution_downs_km <- as.numeric(portugal_obstruction$length_water_body_dam_restitution_downs_km)

sqldf("drop table  if exists sudoang.amber_portugal")
sqldf("create table sudoang.amber_portugal as select * from portugal_obstruction")


############################################################################################
#### SUDOANG_dams_powerplants_UdG table (sent by Lluis Zamora) - 

## Data from Catalan Water Agency

## Trying to open the SUDOANG_dams_powerplants_UdG table in xls format, the error about 
##		"Wide character in print at...line 327" appears again.
##		As there are two sheets, we separated into two csv files (DAMS and POWER PLANTS)
## DAMS
path <- "C://workspace//EDAdata//sudoang//SUDOANG_dams_UdG.csv"
file.exists(path)
catalonia_obstruction_dams <- read.csv2(path, header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), check.names=FALSE,
		stringsAsFactors=FALSE)
str(catalonia_obstruction_dams) 	# 984 obs. of  14 variables

catalonia_obstruction_dams<-killfactor(catalonia_obstruction_dams)
colnames(catalonia_obstruction_dams) <- stringi::stri_trans_general(colnames(catalonia_obstruction_dams),"ASCII-Latin")
colnames(catalonia_obstruction_dams)[1] <- "obs_id"	# the name of the first column is readed as "ï»¿obs_id"

sqldf("drop table  if exists sudoang.catalonia_obstruction_dams")
sqldf("create table sudoang.catalonia_obstruction_dams as select * from catalonia_obstruction_dams")

## mini POWER PLANTS
path <- "C://workspace//EDAdata//sudoang//SUDOANG_dams_powerplants_UdG_CORRECTED.csv"
file.exists(path)
catalonia_obstruction_hpp <- readr::read_csv2(path)
str(catalonia_obstruction_hpp)		# 591 obs. of  17 variables

# Modification of the table sent by Lluis Zamora:
#	When dam_nb_turbines > 1 and there is only one row -> duplicate the row

# Remove empty rows
#catalonia_obstruction_hpp <- catalonia_obstruction_hpp[!(is.na(catalonia_obstruction_hpp$dam_id) | 
#					is.na(catalonia_obstruction_hpp$dam_name)), ] # 590 obs. of  31 variables

# As.numeric
#catalonia_obstruction_hpp$dam_turb_max_flow <- as.numeric(sub(",", ".", catalonia_obstruction_hpp$dam_turb_max_flow, fixed = TRUE))
#table(is.na(catalonia_obstruction_hpp$dam_turb_max_flow)) # 277 NAs
#catalonia_obstruction_hpp$dam_nb_turbines <- as.numeric(catalonia_obstruction_hpp$dam_nb_turbines, fixed = TRUE)
#table(is.na(catalonia_obstruction_hpp$dam_nb_turbines)) # 329 NAs 'unknown '
#catalonia_obstruction_hpp$turb_type <- as.numeric(catalonia_obstruction_hpp$turb_type, fixed = TRUE)  # 590 NAs
#catalonia_obstruction_hpp$turb_max_power_kw <- as.numeric(catalonia_obstruction_hpp$"turb_max_power (kw)", fixed = TRUE) # 546 NAs
#catalonia_obstruction_hpp$"turb_max_power (kw)" <- NULL
#catalonia_obstruction_hpp$turb_min_working_flow <- as.numeric(catalonia_obstruction_hpp$turb_min_working_flow, fixed = TRUE) # 392 NAs
#catalonia_obstruction_hpp$turb_dam_height <- as.numeric(catalonia_obstruction_hpp$turb_dam_height, fixed = TRUE) # 568 NAs

sqldf("drop table  if exists sudoang.catalonia_obstruction_hpp")
sqldf("create table sudoang.catalonia_obstruction_hpp as select * from catalonia_obstruction_hpp")


#### Inventari estructures database: Catalan Water Agency (sent by Lluis Zamora)
file.exists("C://workspace//EDAdata//sudoang//Inventari estructures.accdb")
channel=odbcConnectAccess2007("C://workspace//EDAdata//sudoang//Inventari estructures.accdb")
sqlTables(channel)

catalonia_obstruction <- sqlQuery(channel,'
				SELECT * 
				FROM 
				"Taula estructures"')

catalonia_obstruction<-killfactor(catalonia_obstruction)
colnames(catalonia_obstruction) <- stringi::stri_trans_general(colnames(catalonia_obstruction),"ASCII-Latin")

sqldf("drop table  if exists sudoang.catalonia_obstruction")
sqldf("create table sudoang.catalonia_obstruction as select * from catalonia_obstruction")

#---- Join the dams and hpp tables to have the coordinates and plot the hpp
# Conexion to database
dsn <-  paste0("PG:dbname='eda2.3' host='localhost' port ='5432'",
		" user='", userlocal,
		"' password='", passwordlocal,"'")

# Joining the tables in sql
query <- "select jj.id as did, h.*, d.obs_id, d.geom  
		from sudoang.catalonia_obstruction_hpp h 
		join sudoang.catalonia_obstruction_join_dams_hpp jj on jj.powerplant_id = h.dam_id
		join sudoang.catalonia_obstruction_dams d on jj.id = d.id"

# Reading the table from eda2.3 database and their geometry
cou <- st_read(dsn= dsn, query=query)
#x11()
#plot(st_geometry(cou)) #, xlim=c(-7,11.5),ylim=c(36,53))

# Saving the shapefile -> be careful: getwd() = "C:/eclipse"
st_write(cou, "catalonia_hpp.shp", driver="ESRI Shapefile")


############################################################################################
#### ANGUILAS.TURBINAS.csv - GALICIA -

## Data from The Xunta of Galicia (sent by Francisco Hervella)
path <- "C://workspace//EDAdata//sudoang//ANGUILA_TURBINAS.csv" # Changed accents in csv and 'ñ' by 'nh' :-(
file.exists(path)
galicia_obstruction_hpp <- readr::read_csv2(path)
str(galicia_obstruction_hpp) ## 409 obs. of  12 variables

## Legend of the obstacles (in the pdf: In bold are the dams of the hydroelectric power plants)
#		Nome <- Name
#		Paso <- Obstruction impact 
#				(F: easy = 1 Passable without apparent difficulty; D: difficult = 3 Difficult to pass; I: impossible = 5 Impassable)
#		Rùio <- River
#		Tipo <- Obstacle type (A: artificial; N: Natural)
# 		T <- Turbine type (Francis = 245, Kaplan = 247, Pelton = 248, Si = 252 (Unknown, No)
#		Nº <- Turbine number
#		Q <- Concession flow_m3s
#		Lim <- Upper_limit
#		H (m) <- Height in meters
#		X, Y <- Coordiantes
#		DM (Km) <- Distance to the sea in Km

colnames(galicia_obstruction_hpp)[1] <- "name"
# Obstacle type from code to name
colnames(galicia_obstruction_hpp)[2] <- "obs_impact"
galicia_obstruction_hpp$obs_impact[galicia_obstruction_hpp$obs_impact == "D"] <- "3"
galicia_obstruction_hpp$obs_impact[galicia_obstruction_hpp$obs_impact == "F"] <- "1"
galicia_obstruction_hpp$obs_impact[galicia_obstruction_hpp$obs_impact == "I"] <- "5"

colnames(galicia_obstruction_hpp)[3] <- "river"
colnames(galicia_obstruction_hpp)[4] <- "obstruction_type"
galicia_obstruction_hpp$obstruction_type[galicia_obstruction_hpp$obstruction_type == "A"] <- "Artificial"
galicia_obstruction_hpp$obstruction_type[galicia_obstruction_hpp$obstruction_type == "N"] <- "Natural"

colnames(galicia_obstruction_hpp)[5] <- "turbine_type"
galicia_obstruction_hpp$turbine_type[galicia_obstruction_hpp$turbine_type == "Francis?"] <- "245"
galicia_obstruction_hpp$turbine_type[galicia_obstruction_hpp$turbine_type == "Francis"] <- "245"
galicia_obstruction_hpp$turbine_type[galicia_obstruction_hpp$turbine_type == "Kaplan"] <- "247"
galicia_obstruction_hpp$turbine_type[galicia_obstruction_hpp$turbine_type == "Pelton"] <- "248"
galicia_obstruction_hpp$turbine_type[galicia_obstruction_hpp$turbine_type == "Si"] <- "252"

colnames(galicia_obstruction_hpp)[6] <- "turbine_number" 
galicia_obstruction_hpp$turbine_number <- as.numeric(galicia_obstruction_hpp$turbine_number, fixed = TRUE)

colnames(galicia_obstruction_hpp)[7] <- "concession_flow_m3s"
galicia_obstruction_hpp$concession_flow_m3s <- as.numeric(galicia_obstruction_hpp$concession_flow_m3s, fixed = TRUE)

colnames(galicia_obstruction_hpp)[8] <- "upper_lim"
galicia_obstruction_hpp$upper_lim <- as.numeric(galicia_obstruction_hpp$upper_lim, fixed = TRUE)

colnames(galicia_obstruction_hpp)[9] <- "height_m"
galicia_obstruction_hpp$height_m <- as.numeric(galicia_obstruction_hpp$height_m, fixed = TRUE)

colnames(galicia_obstruction_hpp)[10] <- "x"
colnames(galicia_obstruction_hpp)[11] <- "y"
colnames(galicia_obstruction_hpp)[12] <- "dist_sea_km"
galicia_obstruction_hpp$dist_sea_km <- as.numeric(galicia_obstruction_hpp$dist_sea_km, fixed = TRUE)

galicia_obstruction_hpp$x[nchar(as.character(galicia_obstruction_hpp$x)) == 5] <- 10 * galicia_obstruction_hpp$x[nchar(as.character(galicia_obstruction_hpp$x)) == 5]
galicia_obstruction_hpp$x[nchar(as.character(galicia_obstruction_hpp$x)) == 4] <- 100 * galicia_obstruction_hpp$x[nchar(as.character(galicia_obstruction_hpp$x)) == 4]

table(galicia_obstruction_hpp$turbine_type)	# Francis: 27; Francis: 10; Kaplan: 3; Pelton: 11; Si: 6; No: 352
# Subset obstacles with No HPP
galicia_obstruction_dams <- subset(galicia_obstruction_hpp, galicia_obstruction_hpp$turbine_type == "No")
# TODO: CHECK if these 352 rows are already in the ddbb 

# Subset obstacles with Francis, Kaplan, Pelton, Si and Francis?
galicia_obstruction_hpp <- subset(galicia_obstruction_hpp, turbine_type != "No") # 57 obs. of  12 variables

# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
galicia_obstruction_hpp <- st_as_sf(galicia_obstruction_hpp, coords = c("x", "y"), crs = 25829)
galicia_obstruction_hpp <- st_transform(x = galicia_obstruction_hpp, crs = 3035)

# Id of HPP
galicia_obstruction_hpp <- galicia_obstruction_hpp%>%
		mutate(sta_id = 1:n())%>%
		mutate(id=paste0("GHP_",sta_id))
str(galicia_obstruction_hpp) ## 57 obs. of  13 variables

st_write(galicia_obstruction_hpp, dsn = con, layer = "galicia_obstruction_hpp", overwrite = TRUE, append = FALSE)

# Saving the shapefile -> be careful: getwd() = "C:/eclipse"
#st_write(galicia_obstruction_hpp, "galicia_hpp.shp", driver="ESRI Shapefile")


########################################################
#### BARRAGENS_BACIA (sent by Carlos Antunes) - 45 dams

path <- "C://workspace//EDAdata//sudoang//BARRAGENS_BACIA.csv"
minho_obstruction<- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)
str(minho_obstruction)

minho_obstruction<-killfactor(minho_obstruction)
colnames(minho_obstruction) <- stringi::stri_trans_general(colnames(minho_obstruction),"ASCII-Latin")
minho_obstruction$DATA_CONST <- as.Date(minho_obstruction$DATA_CONST)
## LONG and LAT aren't in the good format
## Row 39 in "MUNICIPIO" column there was "Veiga, A; Bolo, O" adding another column and moving the columns (hand change)
# minho_obstruction$UTM_X <- as.numeric(gsub(",", ".", gsub("\\.", "", minho_obstruction$UTM_X)))

sqldf("drop table  if exists sudoang.minho_obstruction")
sqldf("create table sudoang.minho_obstruction as select * from minho_obstruction")


############################################################################################
#### tabla_obstaculos_SUDOANG_E.2.1-15-04-19_ANDALUCIA table

## Data from Iberdrola Andalucia? (sent by Carlos Fernandez: UCO)
## The table has been transformed into 2 csv files:
## DAM data Andalucia (dam_data_andalucia.csv)
path <- "C://workspace//EDAdata//sudoang//dam_data_andalucia.csv"
file.exists(path)
andalucia_obstruction_dams <- read.csv2(path, header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), check.names=FALSE,
		stringsAsFactors=FALSE)
str(andalucia_obstruction_dams) 	# 186 obs. of  12 variables
andalucia_obstruction_dams<-killfactor(andalucia_obstruction_dams)
colnames(andalucia_obstruction_dams) <- stringi::stri_trans_general(colnames(andalucia_obstruction_dams),"ASCII-Latin")

sqldf("drop table if exists sudoang.andalucia_obstruction_dams")
sqldf("create table sudoang.andalucia_obstruction_dams as select * from andalucia_obstruction_dams")


## POWER PLANT data Andalucia (power_plant_data_andalucia.csv)
path <- "C://workspace//EDAdata//sudoang//power_plant_andalucia.csv"
file.exists(path)
andalucia_obstruction_hpp <- readr::read_csv2(path)
str(andalucia_obstruction_hpp) 	#  obs. of  variables
andalucia_obstruction_hpp<-killfactor(andalucia_obstruction_hpp)

sqldf("drop table if exists sudoang.andalucia_obstruction_hpp")
sqldf("create table sudoang.andalucia_obstruction_hpp as select * from andalucia_obstruction_hpp")

#---- Join the dams and hpp tables to have the coordinates and plot the hpp
# Conexion to database
dsn <-  paste0("PG:dbname='eda2.3' host='localhost' port ='5432'",
		" user='", userlocal,
		"' password='", passwordlocal,"'")

# Joining the tables in sql
query <- "select jj.dam_id as did, jj.geom, h.*  
		from sudoang.andalucia_obstruction_hpp h 
		join sudoang.andalucia_obstruction_dams jj on jj.dam_id = h.dam_id"

# Reading the table from eda2.3 database and their geometry
cou <- st_read(dsn= dsn, layer = "no warning", query=query)
#x11()
#plot(st_geometry(cou)) #, xlim=c(-7,11.5),ylim=c(36,53))

# Saving the shapefile -> be careful: getwd() = "C:/eclipse"
st_write(cou, "andalucia_hpp.shp", driver="ESRI Shapefile")


###############################################################################################
#### BD_INVENTARIO OBSTACULOS CAPV_2018.csv --> 4.APROVECHAMIENTOS sheet - BASQUE COUNTRY -

## Data from URA (sent by Fran Silvan)
## The dams have already been inserted because there is a shapefile = bc_obsrtuction_dams in postgresql
path <- "C://workspace//EDAdata//sudoang//BD_INVENTARIO OBSTACULOS CAPV_2018.csv"
file.exists(path)
bc_obstruction_hpp <- readr::read_csv2(path)
str(bc_obstruction_hpp) ## 283 obs. of  24 variables
names(bc_obstruction_hpp) <- tolower(names(bc_obstruction_hpp))

# Turbine or stone pairs
table(bc_obstruction_hpp$aprvtipo) # "Central Hidroelectri" = 82
table(bc_obstruction_hpp$aprvtipoda) # 189 Nas; 54 "nb Parejas de piedra", 40 "nb Turbinas"

# Subset obstacles with Francis, Kaplan, Pelton, Si and Francis?
bc_obstruction_hpp <- subset(bc_obstruction_hpp, bc_obstruction_hpp$aprvtipoda == "nb Turbinas") # 40 obs. of  24 variables

# Id of HPP
bc_obstruction_hpp <- bc_obstruction_hpp%>%
		mutate(sta_id = 1:n())%>%
		mutate(id=paste0("BCH_",sta_id))
str(bc_obstruction_hpp) ## 40 obs. of  26 variables

sqldf("drop table if exists sudoang.bc_obstruction_hpp")
sqldf("create table sudoang.bc_obstruction_hpp as select * from bc_obstruction_hpp")

#---- Join the dams and hpp tables to have the coordinates and plot the hpp
# Conexion to database
dsn <-  paste0("PG:dbname='eda2.3' host='localhost' port ='5432'",
		" user='", userlocal,
		"' password='", passwordlocal,"'")

# Joining the tables in sql (Only 36 HPP from 40)
query <- "select jj.codigo_ori as did, jj.geom, h.*  
		from sudoang.bc_obstruction_hpp h 
		join sudoang.bc_obstruction_dams jj on jj.codigo_ori = h.codigo_origen"

# Reading the table from eda2.3 database and their geometry
cou <- st_read(dsn= dsn, layer ="no warning", query=query)

# Saving the shapefile
st_write(cou, "bc_hpp.shp", driver="ESRI Shapefile")


############################################################################################
#### obstaculos_portugal_datacollectionFCULMARE_04_2019 table

## Data from APA (sent by Isabel Domingos: FCUL)
path <- "C://workspace//EDAdata//sudoang//obstaculos_portugal_datacollectionFCULMARE_04_2019.csv"
file.exists(path)
fcul_obstruction <- read.csv2(path)
str(fcul_obstruction) ## 322 row with dams and hpp in the same table (duplicates when there are more than one turbine)

colnames(fcul_obstruction)[1] <- "obs_id" ## Solved some incomprehensible problem with obs_id
colnames(fcul_obstruction)[13] <- "main_grid_production"

## DAMS data
fcul_obstruction_dams <- fcul_obstruction%>%
		mutate(key=paste0(X,"_",Y))%>%
		group_by(key)%>%
		summarize(obs_id = first(obs_id), obs_name = first(obs_name), X = first(X), Y = first(Y), 
				obs_height = first(obs_height), obs_presence_eel_pass = first(obs_presence_eel_pass))%>% 		## all parameters of dams
		mutate(id = 1:n())%>%
		mutate(id=paste0("POD_",id))%>%
		ungroup()%>%
		as.data.frame()
str(fcul_obstruction_dams) ## 277 obs. of  8 variables

sqldf("drop table if exists sudoang.fcul_obstruction_dams")
sqldf("create table sudoang.fcul_obstruction_dams as select * from fcul_obstruction_dams")


## HPP data
summary(fcul_obstruction) 	## Following parameres are empties, don't imported: 
## dam_surface_bar_rack, dam_inclination_bar_rack, dam_presence_bypass_trashrack, dam_nb_trashrack_bypass, bypass_water_depth, dam_flow_trashrack

fcul_obstruction_hpp <- fcul_obstruction%>%
		mutate(key=paste0(X,"_",Y))%>%
		group_by(key)%>%
		summarize(obs_id = first(obs_id), obs_name = first(obs_name), main_grid_production = first( main_grid_production),
				dam_presence_bypass = first(dam_presence_bypass), dam_total_flow_bypass = first(dam_total_flow_bypass), dam_orient_flow = first(dam_orient_flow),
				dam_presence_of_bar_rack = first(dam_presence_of_bar_rack), turb_rack_bar_space = first(turb_rack_bar_space), bypass_width = first(bypass_width),
				bypass_position = first(bypass_position), dam_turb_max_flow = first(dam_turb_max_flow), dam_reserved_flow = first(dam_reserved_flow),
				dam_max_power = first(dam_max_power), dam_nb_turbines = first(dam_nb_turbines))%>% 		## all parameters of HPP
#		select(obs_id,obs_name,key,obs_height,obs_presence_eel_pass,main_grid_production,dam_presence_bypass,dam_total_flow_bypass, 
#				dam_orient_flow, dam_presence_of_bar_rack, turb_rack_bar_space, bypass_water_depth, bypass_width)%>%
#		filter(any(!is.na(main_grid_production),!is.na(dam_presence_bypass), !is.na(dam_total_flow_bypass), !is.na(dam_orient_flow),
#						!is.na(dam_presence_of_bar_rack), !is.na(turb_rack_bar_space), !is.na(bypass_water_depth), !is.na(bypass_width)))%>%
#		filter(!is.na(main_grid_production) | !is.na(dam_presence_bypass) | !is.na(dam_total_flow_bypass) | !is.na(dam_orient_flow) | !is.na(dam_presence_of_bar_rack) | 
#						!is.na(turb_rack_bar_space) | !is.na(bypass_width) | !is.na(bypass_position) | !is.na(dam_turb_max_flow) | !is.na(dam_reserved_flow)
#						| !is.na(dam_max_power) | !is.na(dam_nb_turbines))%>%
		mutate(id = 1:n())%>%
		mutate(id=paste0("POH_",id))%>%
		ungroup()%>%
		as.data.frame()
str(fcul_obstruction_hpp) ## 277 obs of  16 variables

# Keeping the key and the id of dams:
test <- inner_join(fcul_obstruction_hpp, fcul_obstruction_dams[,c("key","id")], by="key")
colnames(test)[16] <- "id"
colnames(test)[17] <- "dams_id"
length(unique(test$dams_id)) ## 277 rows
str(test)


sqldf("drop table if exists sudoang.fcul_obstruction_hpp")
sqldf("create table sudoang.fcul_obstruction_hpp as select * from test")

## TURBINE data
summary(fcul_obstruction) 

fcul_obstruction_turbine <- fcul_obstruction%>%
		mutate(key=paste0(X,"_",Y))%>%
		select(obs_id, obs_name, key, dam_nb_turbines, turb_type, typt_id, turb_in_service, turb_max_power, turb_min_working_flow, turb_dam_height, turb_diameter,
				turb_rotation_speed, turb_nb_blades, turb_max_turbine_flow, turb_description, remmarks)%>%
		mutate(id = 1:n())%>%
		mutate(id=paste0("POT_",id))%>%
		as.data.frame()
str(fcul_obstruction_turbine) ## 322 obs. of  17 variables

# Keeping the key and the id of hpp:
test2 <- inner_join(fcul_obstruction_turbine, fcul_obstruction_hpp[,c("key","id")], by="key")
colnames(test2)[17] <- "id"
colnames(test2)[18] <- "hpp_id"
length(unique(test2$hpp_id)) ## 277 rows
str(test2)


sqldf("drop table if exists sudoang.fcul_obstruction_turbine")
sqldf("create table sudoang.fcul_obstruction_turbine as select * from test2")


#---- Join the dams and hpp tables to have the coordinates and plot the hpp
# Conexion to database
dsn <-  paste0("PG:dbname='eda2.3' host='localhost' port ='5432'",
		" user='", userlocal,
		"' password='", passwordlocal,"'")

# Joining the tables in sql
query <- "select jj.obs_id as did, jj.geom, h.*  
		from sudoang.fcul_obstruction_hpp h 
		join sudoang.fcul_obstruction_dams jj on jj.obs_id = h.obs_id"

# Reading the table from eda2.3 database and their geometry
cou <- st_read(dsn= dsn, query=query)
#x11()
#plot(st_geometry(cou)) #, xlim=c(-7,11.5),ylim=c(36,53))

# Saving the shapefile -> be careful: getwd() = "C:/eclipse"
st_write(cou, "fcul_hpp.shp", driver="ESRI Shapefile")


############################################################################################
#### Obstaclesturbines_datacollectionFCUL_Portugal (sent by Isabel Domingos) - 70 lare dams

## In the Obstaclesturbines_datacollectionFCUL_Portugal.xlsx there is three lines of columns
##		Maria deletes two of them and enregister as csv file

path <- "C://workspace//EDAdata//sudoang//Obstaclesturbines_datacollectionFCUL_Portugal.csv"
fcul_obstruction<- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)
str(fcul_obstruction)

fcul_obstruction<-killfactor(fcul_obstruction)
colnames(fcul_obstruction) <- stringi::stri_trans_general(colnames(fcul_obstruction),"ASCII-Latin")

sqldf("drop table  if exists sudoang.fcul_obstruction")
sqldf("create table sudoang.fcul_obstruction as select * from fcul_obstruction")


############################################################################################
#### EEL CONSENSUS PROJECT: EELCONSENSUSobstaculos.SPAIN table

## Data from CCAA (sent by Esti Diaz)

##		As there are two sheets, we separated into two tables (block and mort)
## Bloqueanpresencia
path <- "C://workspace//EDAdata//sudoang//EELCONSENSUSobstaculos.SPAIN.xlsx"
file.exists(path)
gdata::sheetNames(path)
eelconsensus_obstruction_block <- gdata::read.xls(path, sheet="Bloqueanpresencia") 
str(eelconsensus_obstruction_block)
eelconsensus_obstruction_block<-killfactor(eelconsensus_obstruction_block)
colnames(eelconsensus_obstruction_block) <- stringi::stri_trans_general(colnames(eelconsensus_obstruction_block),"ASCII-Latin")

sqldf("drop table  if exists sudoang.eelconsensus_obstruction_block")
sqldf("create table sudoang.eelconsensus_obstruction_block as select * from eelconsensus_obstruction_block")

## Causan mortalidad
eelconsensus_obstruction_mort <- gdata::read.xls(path, sheet="Causan mortalidad") 
str(eelconsensus_obstruction_mort)
# There are some commas in coordinates, 
eelconsensus_obstruction_mort$XUTM <- as.numeric(gsub(",","",eelconsensus_obstruction_mort$XUTM))
eelconsensus_obstruction_mort$YUTM <- as.numeric(gsub(",","",eelconsensus_obstruction_mort$YUTM))

eelconsensus_obstruction_mort<-killfactor(eelconsensus_obstruction_mort)
colnames(eelconsensus_obstruction_mort) <- stringi::stri_trans_general(colnames(eelconsensus_obstruction_mort),"ASCII-Latin")

sqldf("drop table  if exists sudoang.eelconsensus_obstruction_mort")
sqldf("create table sudoang.eelconsensus_obstruction_mort as select * from eelconsensus_obstruction_mort")


########################
# CORRECTIONS FOR SHINY
########################

#TODO Import and check all excel files from Ramon
#TODO use comments to separate treatement
# OK => comment_update
# HEIGHT => check change in height, write comment update with change in height, update height
# NAME
# DISMISS remove from database
# TYPE 
# 
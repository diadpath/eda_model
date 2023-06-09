# Name : SIBIC.R
# Date : 19/06/2018
# Author: Cedric Briand & Mar�a Mateo
###############################################################################
# create folder EDAdata/sudoang
# create folder EDA/sudoang (update to head)
# sessionInfo() 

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
require(XLConnect)
library(lubridate)
library("readxl")
#library(sqlpetr)
library(sf)
library(celestial)
#library(readODS)
library(sp)
library(maptools)
library(rgdal)
library(data.table)
library(RColorBrewer)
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
# remotes::install_github("smithjd/sqlpetr", force = TRUE, build = FALSE, quiet = TRUE)
#con <- sp_get_postgres_connection(
#		host = "localhost",
#		dbname = "eda2.3",
#		port = 5432,
#		user = "postgres",
#		password = passwordlocal,
#		seconds_to_test = 30, 
#		connection_tab = TRUE
#)
# install.packages("data.table")

con <- DBI::dbConnect(drv = Postgres(),
		host = "localhost",
		dbname= "eda2.3",
		user= "postgres",
		password= "postgres")

######################
# 

# this works for Cedric but not for Maria (after downloading �2007 Office System Driver' it works also for Maria) :-)
file.exists("C://workspace//EDAdata//sudoang//CPI_20171205.mdb")
channel=odbcConnectAccess2007("C://workspace//EDAdata//sudoang//CPI_20171205.mdb")
sqlTables(channel)
query="select * from Site"
sites=sqlQuery(channel, query, errors = TRUE)

# trial using ODBC connexion pool

# this will tell to show all queries
envir_stacomi <- new.env()
#assign("showmerequest",1,envir_stacomi)
#library(stacomirtools)
req=new("RequeteODBC")
req@baseODBC=c("SIBIC","","")
#req@sql="select TOP 5 locationid from Location"
req@sql="select locationid,
	Location.codhb,
    subbassin,
    stretch_place, 
    coordenadasXX,
    coordenadasYY,
	place_classification,
    Observaciones,
    HydrographicBasin_PT,
    HydrographicBasin_ES,
    Hydrobass.s_Generation,
    Hydrobass.s_GUID,
    Hydrobass.ES,
    Hydrobass.PT       
    FROM Location LEFT JOIN Hydrobass ON Location.codhb=Hydrobass.codhb"
req<-connect(req)
loc<-req@query #troncon

save(loc,file=str_c(datawd,"/sudoang/","loc.Rdata"))

load(file=str_c(datawd,"/sudoang/","loc.Rdata")) # loc



req=new("RequeteODBC")
req@baseODBC=c("SIBIC","","")
#req@sql="select TOP 5 locationid from Location"
req@sql="select * FROM References"
req<-connect(req)
ref<-req@query 
table_ref <- DBI::Id(
    schema = "sudoang",
    table = "references"
)
DBI::dbWriteTable(conn= con, name = table_ref, ref)


#loc$coordenadasXX
#loc$coordenadasXX[nchar(loc$coordenadasXX)!=14&!is.na(loc$coordenadasXX)]
loc$coordenadasXX[loc$coordenadasXX=="N/A"]<-NA
loc$coordenadasXX[loc$coordenadasXX=="N/D"]<-NA
#loc$coordenadasXX[nchar(loc$coordenadasXX)!=14&!is.na(loc$coordenadasXX)]
#grep(" 4",loc$coordenadasXX)
loc$coordenadasXX<-gsub(" 4","4",loc$coordenadasXX)
stopifnot(length(loc$coordenadasXX[nchar(loc$coordenadasXX)!=14&!is.na(loc$coordenadasXX)])==0)

#loc$coordenadasYY
#loc$coordenadasYY[nchar(loc$coordenadasYY)!=13&!is.na(loc$coordenadasYY)]
loc$coordenadasYY[loc$coordenadasYY=="N/A"]<-NA
loc$coordenadasYY[loc$coordenadasYY=="N/D"]<-NA
#loc$coordenadasYY[nchar(loc$coordenadasYY)!=13&!is.na(loc$coordenadasYY)]
#grep("  3",loc$coordenadasYY)
loc$coordenadasYY<-gsub("  3","3",loc$coordenadasYY)
loc$coordenadasYY<-gsub(" 2","2",loc$coordenadasYY)
loc$coordenadasYY<-gsub("\t","",loc$coordenadasYY)
# i still have
# "25�28'21.54''W" "25�46'45.43''W" "25�19'59.47''W" 
# these three coordinates correspond to the A�ores
stopifnot(length(loc$coordenadasYY[!nchar(loc$coordenadasYY)%in%c(13,14)&!is.na(loc$coordenadasYY)])==0)

##########################################
# Trying to get points coordinates in R
##########################################
#install.packages("measurements")
loc$coordenadasXX = gsub('�', ' ', loc$coordenadasXX)
loc$coordenadasXX = gsub("''N", '', loc$coordenadasXX)
loc$coordenadasXX = gsub("'", ' ', loc$coordenadasXX)

loc$coordenadasYY = gsub('�', ' ', loc$coordenadasYY)
loc$coordenadasYY = gsub("''W", '', loc$coordenadasYY)
is_east<-grepl("E",loc$coordenadasYY)
loc$coordenadasYY = gsub("''E", '', loc$coordenadasYY)
loc$coordenadasYY = gsub("'", ' ', loc$coordenadasYY)


loc$X  = as.numeric(measurements::conv_unit(loc$coordenadasXX, from = 'deg_min_sec', to = 'dec_deg'))
loc$Y = as.numeric(measurements::conv_unit(loc$coordenadasYY, from = 'deg_min_sec', to = 'dec_deg'))
loc$Y[!is_east]<--loc$Y[!is_east]

############################
# Save this to postgres
# see dbeel_sudoang.sql
############################
options(sqldf.RPostgreSQL.user = "postgres", 
	sqldf.RPostgreSQL.password = passwordlocal,
	sqldf.RPostgreSQL.dbname = "dbeel",
	sqldf.RPostgreSQL.host = "localhost",#  1.100.1.6
	sqldf.RPostgreSQL.port = 5432)
sqldf("drop table if exists sudoang.location")
sqldf("create table sudoang.location as select * from loc")


# pour l'instant on vire les NA


nr1<-nrow(loc)
loc1<-loc[!is.na(loc$X),]
nr2<-nrow(loc1)
na_loc<-nr1-nr2


locsp <- sp::SpatialPointsDataFrame(coords = loc1[,c("Y","X")], data = loc1,
    proj4string = CRS("+proj=longlat +datum=WGS84 +ellps=WGS84 +towgs84=0,0,0"))
plot(locsp)

# to parse date in various format
#tidyverse::parse_datetime()
#parsedate package



#######################
# Species_Location
#######################
req=new("RequeteODBC")
req@baseODBC=c("SIBIC","","")
#req@open=TRUE
#req@sql="select TOP 5 locationid from Location"
req@sql='select 
    locationid,
    codspecies,
    capture_date,
    capture_year,
    abundance_order,
    Time1,
    Time2,
    Time3,
    Run1,
    Run2,
    Run3,
    length,
    width,
    Area,
    "ind/ha",
    "ind/hour",
    abundance_CPUE,
    unit_CPUE,
    efficiency,
    methods,
    s_Generation,
    population_tendencies,
    s_GUID,
    reproduction_season,
    MatSex_male,
    MatSex_female,
    medium_number_of_eggs,
    idref,
    spec_loc_id	       
    FROM Species_Location'
req<-connect(req)
Species_Location<-req@query #troncon
save(Species_Location,file=str_c(datawd,"/sudoang/","Species_Location.Rdata"))
load(file=str_c(datawd,"/sudoang/","Species_Location.Rdata")) # Species_Location

nr0=nrow(Species_Location)
stopifnot(all(Species_Location$locationid%in%loc$locationid))
describe(Species_Location$codspecies) # 2 missing species and 370 species
Species_Location<-Species_Location[!is.na(Species_Location$codspecies),]
nr1=nrow(Species_Location)
sum(Species_Location$codspecies=='aang') # 3959
index_ang<-Species_Location$codspecies=='aang'
table(Species_Location$method[index_ang])
Species_Location$capture_date
barplot(table(Species_Location$capture_year))
sum(Species_Location$capture_year==0,na.rm=TRUE)
describe(Species_Location$capture_year)
describe(Species_Location$abundance_order)
unique(Species_Location$abundance_order)
unique(Species_Location$abundance_order[index_ang])
# we can replace all different from absent to present
summary(Species_Location$Time1) # time of first passage 
hist(Species_Location$Run1[index_ang],500,xlim=c(0,100))
sum(!is.na(Species_Location$Run1[index_ang])) # 1811
sum(!is.na(Species_Location$Run2[index_ang])) #0
# v�rifier les calculs
sum(!is.na(Species_Location$Run3[index_ang])) #0
describe(Species_Location$length[index_ang]) # 3619 missing # 340
describe(Species_Location$width[index_ang]) # 3619 missing # 340
describe(Species_Location$Area[index_ang]) #1239 #2720 missing
area_ang<-Species_Location$Area[index_ang]
area_ang<-gsub(",",".",area_ang)
area_ang<-as.numeric(area_ang)
area_ang<-area_ang*10000
area_ang[area_ang>1000000]<-NA

surface<-Species_Location$length[index_ang]*Species_Location$width[index_ang]
length(surface)
plot(surface,area_ang) # c'est bien une ligne

plot(log(area_ang))
plot(area_ang[area_ang<1000000])
describe(Species_Location$"ind/ha"[index_ang])
describe(Species_Location$abundance_CPUE)
isCPUE<-!is.(Species_Location$abundance_CPUE)
sum(isCPUE)
Species_Location$abundance_CPUE<-gsub(",",".",Species_Location$abundance_CPUE)



table(Species_Location$method[isCPUE])
describe(Species_Location$unit_CPUE)
sqldf('drop table sudoang.species_location')
sqldf('create table sudoang.species_location as select * from "Species_Location"')

barplot(table(Species_Location$capture_year[index_ang]))


#################################
#ANALYSIS OF ELECTROFISHING EFFICIENCY
##################################
eff <-sqldf("select round(run1::numeric/area/indha,2) as capturabilidad, capture_year, hydrographic_basin_es from sudoang.temp_pesca_electrica 
where indha is not null 
and area is not null 
and run1 is not null
and codspecies='aang'
order by hydrographic_basin_es;")
str(eff)

Sys.setlocale(locale="French_France.1252")

#options(encoding = "UTF-8")
stringi::stri_enc_detect(eff$hydrographic_basin_es)

# remve all characters
Encoding(eff$hydrographic_basin_es) <- "UTF-8"
eff$hy<- iconv(eff$hydrographic_basin_es,from="UTF-8",to="ASCII//TRANSLIT")

eff$pb <-eff$capturabilidad>1
ggplot(eff)+geom_histogram(aes(x=capturabilidad))+facet_wrap(~hy,scales="free_y")
ggplot(eff)+geom_jitter(aes(x=capture_year,y=capturabilidad,colour=pb))+
    facet_wrap(~hy,scales="free_y")+
    scale_colour_brewer(palette="Set2")


#################################
# ANALYSIS OF temp_pesca_electrica
##################################

temp_pesca_electrica <-sqldf("select * from sudoang.temp_pesca_electrica")
str(temp_pesca_electrica)

# remve all characters
Encoding(temp_pesca_electrica$hydrographic_basin_es) <- "UTF-8"
temp_pesca_electrica$hy<- iconv(temp_pesca_electrica$hydrographic_basin_es,from="UTF-8",to="ASCII//TRANSLIT")

table(temp_pesca_electrica$codspecies)
barplot(table(temp_pesca_electrica$capture_year), las=2, ylim=c(0,2000), ylab="Number of total operations", xlab="year", border = 0, cex.lab=1, cex.axis=1, font=1)

sum(temp_pesca_electrica$codspecies=='aang') # 1273
index_ang<-temp_pesca_electrica$codspecies=='aang'
barplot(table(temp_pesca_electrica$capture_year[index_ang]), ylab="Number of eel operations", xlab="year", border = 0, cex.lab=1, cex.axis=1, font=1)

hist(temp_pesca_electrica$run1[index_ang],500,xlim=c(0,100), xlab="Eels caugth in Run 1", cex.lab=1, cex.axis=1, font=1, main="", border = 0, col="grey")
sum(!is.na(temp_pesca_electrica$run1[index_ang])) # 1127
sum(temp_pesca_electrica$run2[index_ang]) # NA
sum(!is.na(temp_pesca_electrica$run3[index_ang])) #0

# v�rifier les calculs
describe(temp_pesca_electrica$length[index_ang])	# 933 missing # 340
describe(temp_pesca_electrica$width[index_ang]) 	# 933 missing # 340
describe(temp_pesca_electrica$area[index_ang]) 		# 1238 missing # 35
area_ang<-temp_pesca_electrica$area[index_ang]
area_ang<-gsub(",",".",area_ang)
area_ang<-as.numeric(area_ang)
area_ang<-area_ang*10000
area_ang[area_ang>1000000]<-NA
surface<-temp_pesca_electrica$length[index_ang]*temp_pesca_electrica$width[index_ang]
length(surface)
plot(surface,area_ang) # c'est bien une ligne

###############################
# Checking data from the EBRO 
###############################
file.exists("C://workspace//EDAdata//sudoang//Ebro Datos IBI.xls") # TRUE

### EBRO_LOCATION table 
## Maria: ActivePerl modules installed for read xls files using gdata package
# ebro_datos <- gdata::read.xls("C://workspace//EDAdata//sudoang//Ebro Datos IBI.xls", sheet="Parametros")
# ebro_datos <- gdata::read.xls("C://workspace//EDAdata//sudoang//Ebro Datos IBI.xls", sheet="Parametros", perl = "C:\\Perl64\\bin\\perl.exe")
## ERROR: Wide character in print at C:/use/R/win-library/3.5/gdata/perl/xls2csv.pl line 327.
## This error is coming from Perl, not from R

path <- "C://workspace//EDAdata//sudoang//Ebro Datos IBI.csv"
ebro_datos<- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)
str(ebro_datos)
colnames(ebro_datos)[1] <- "cemas"
colnames(ebro_datos)[4] <- "rio"

## Maria: Trail XLConnect package to read xls file (https://www.r-bloggers.com/read-excel-files-from-r/)
# install.packages("XLConnect")
# excel.file <- file.path("C://workspace//EDAdata//sudoang//Ebro Datos IBI.xls")
# ebro_datos <- loadWorkbook(excel.file, create = FALSE)
# ebro_datos_param = readWorksheet (ebro_datos,"Parametros", header = TRUE)

## Trail as ods file
# install.packages("readODS")
#ods.file <- file.path("C://workspace//EDAdata//sudoang//Ebro Datos IBI.ods")
#ebro_datos <- read_ods(ods.file, sheet = "Parametros", col_names = TRUE)

# ebro_datos <- killfactor(ebro_datos) # There are 80 columns! 
# str(ebro_datos)

ebro_datos_short<-killfactor(ebro_datos[,1:16])
ebro_datos_short$Fecha <- as.Date(ebro_datos_short$Fecha, "%d/%m/%Y")
# ebro_datos_short <-ebro_datos_short%>%mutate_at(vars(1,10:16),as.numeric)

ebro_datos_short$"Longitud (m)" <- as.numeric(gsub(",",".",ebro_datos_short$"Longitud (m)")) 
table(is.na(ebro_datos_short$"Longitud (m)")) ## 39 NAs because of text
ebro_datos_short$"Anchura media (m)" <- as.numeric(gsub(",",".",ebro_datos_short$"Anchura media (m)"))
table(is.na(ebro_datos_short$"Anchura media (m)")) ## 37 NAs because of text

# this one does not work
#ebro_datos_short <- ebro_datos_short%>%
#    mutate_at(colnames(ebro_datos_short[sapply(ebro_datos_short, class)=="character"]),function(X)rlang::set_chr_encoding(X,"latin1"))%>%
#    mutate_at(colnames(ebro_datos_short[sapply(ebro_datos_short, class)=="character"]),function(X)iconv(X,from="latin1",to="UTF8"))

# this one does not work
#%>%    mutate_at(colnames(ebro_datos_short[sapply(ebro_datos_short, class)=="character"]),function(X)iconv(X,from="UTF8",to="UTF8",sub=''))

# this one does not work
#removeunicode <- function (q) sub("^\\s*<U\\+\\w+>\\s*", "", q)
#q <-c("<0x22>","<0x6f>","<0xed>") 
#removeunicode(q)
#ebro_datos_short <-ebro_datos_short  %>% select(which(sapply(ebro_datos_short, class)=="character"))%>% # select character columns
#    mutate_all(funs(removeunicode(.)))

# trial with stringi
#stringi::stri_enc_detect(ebro_datos_short$COMUNIDAD.AUTONOMA)
#stringi::stri_enc_get() 
#stringi::stri_enc_isutf8(ebro_datos_short$COMUNIDAD.AUTONOMA)JES�S LECUMBERRI RADA
#stringi::stri_enc_toutf8(ebro_datos_short$COMUNIDAD.AUTONOMA)
stringi::stri_trans_list()
ebro_datos_short <- ebro_datos_short%>%
    mutate_at(colnames(ebro_datos_short[sapply(ebro_datos_short, class)=="character"]),function(X)stringi::stri_enc_toutf8(X))

## Mar�a: trail to get coordinates 
# ebro_datos_short$UTM.X<-gsub('^(.{2}).',".",ebro_datos_short$UTM.X) # it replaces the first two characters by a point, I wanted to add a point
# ebro_datos_short$UTM.X  = as.numeric(measurements::conv_unit(ebro_datos_short$UTM.X, from = 'deg_min_sec', to = 'dec_deg'))
## COORDINATES IN UTM 


#Pattern details:
    
#    ^ - start of string
# \\s* - zero or more whitespaces
# <U\\+ - a literal char sequence <U+
#  \\w+ - 1 or more letters, digits or underscores
# > - a literal >
# \\s* - zero or more whitespaces.


## "IBI" corresponds to "place_classification" from sibic database
ebro_datos_short["place_classification"] <- gsub(" ","",ebro_datos_short$IBI)
ebro_datos_short$place_classification <- paste0("(", format(unlist(ebro_datos_short$place_classification)),")")

colnames(ebro_datos_short) <- stringi::stri_trans_general(colnames(ebro_datos_short),"ASCII-Latin")
# Do not work (neither using gdata nor XLConnect, same problem of codification system)

sqldf("drop table  if exists sudoang.ebro_location")
sqldf("create table sudoang.ebro_location as select * from ebro_datos_short")

### EBRO_FISH table: LENGTH and WEIGHT of individuals
ebro_datos_peces_tallas <- gdata::read.xls("C://workspace//EDAdata//sudoang//Ebro Datos IBI.xls", sheet="Peces_tallas")
ebro_datos_peces_tallas<-killfactor(ebro_datos_peces_tallas)
ebro_datos_peces_tallas <- ebro_datos_peces_tallas%>%
		mutate_at(colnames(ebro_datos_peces_tallas[sapply(ebro_datos_peces_tallas, class)=="character"]),function(X)stringi::stri_enc_toutf8(X))
ebro_datos_peces_tallas["place_classification"] <- gsub(" ","",ebro_datos_peces_tallas$IBI)
ebro_datos_peces_tallas$place_classification <- paste0("(", format(unlist(ebro_datos_peces_tallas$place_classification)),")")
colnames(ebro_datos_peces_tallas) <- stringi::stri_trans_general(colnames(ebro_datos_peces_tallas),"ASCII-Latin")

describe(ebro_datos_peces_tallas$LF..mm.) # 13170 measured fished of 337 species
aang <- ebro_datos_peces_tallas[ebro_datos_peces_tallas$Especie=="Anguilla anguilla",]
describe(aang$LF..mm.)
unique(unlist(aang$place_classification))

sqldf("drop table if exists sudoang.ebro_fish")
sqldf("create table sudoang.ebro_fish as select * from ebro_datos_peces_tallas")

### EBRO_OPE table: NB of INDIVIDUALS, BIOMASS and DENSITY 
ebro_datos_peces <- gdata::read.xls("C://workspace//EDAdata//sudoang//Ebro Datos IBI.xls", sheet="Peces_dens_biom")
ebro_datos_peces<-killfactor(ebro_datos_peces)
ebro_datos_peces <- ebro_datos_peces%>%
		mutate_at(colnames(ebro_datos_peces[sapply(ebro_datos_peces, class)=="character"]),function(X)stringi::stri_enc_toutf8(X))
ebro_datos_peces["place_classification"] <- gsub(" ","",ebro_datos_peces$IBI)
ebro_datos_peces$place_classification <- paste0("(", format(unlist(ebro_datos_peces$place_classification)),")")
colnames(ebro_datos_peces) <- stringi::stri_trans_general(colnames(ebro_datos_peces),"ASCII-Latin")

sqldf("drop table  if exists sudoang.ebro_ope")
sqldf("create table sudoang.ebro_ope as select * from ebro_datos_peces")



#####################################################################
# Checking data from the Doadrio database (11 communities involved)
######################################################################
file.exists("C://workspace//EDAdata//sudoang//Doadrio.mdb")
channel=odbcConnectAccess2007("C://workspace//EDAdata//sudoang//Doadrio.mdb")
sqlTables(channel)
#query="select * from Site"						# There is no this information
#sites=sqlQuery(channel, query, errors = TRUE)	# There is no this information


# this will tell to show all queries
envir_stacomi <- new.env()
#assign("showmerequest",1,envir_stacomi)

## It does not work for Mar�a :-(
#req=new("RequeteODBC")
#req@baseODBC=c("Doadrio","","")
#req@sql="select TOP 5 locationid from Location"
#req@sql="SELECT PtoMuestreo,
#			TblPeces.PtoMuestreo,
#			TblPeces.TipoMasa,
#			TblPeces.NombreMasa,
#			TblPeces.Cuenca,
#			TblPeces.Localidad,
#			TblPeces.Paraje,
#			TblPeces.ComunidadAutonoma,
#			TblPeces.Provincia,
#			TblPeces.Huso,
#			TblPeces.X,
#			TblPeces.Y,
#			TblPeces.Fecha,
#			TblPeces.Longitud,
#			TblPeces.AnchuraRio,
#			TblPeces.AnchuraMuestreada,
#			TblPeces.ProfundidaMaxima,
#			TblPeces.Observaciones,
#			TblPersonal.Personal
#			FROM TblPeces LEFT JOIN TblPersonal ON TblPeces.PtoMuestreo=TblPersonal.PtoMuestreo"
#req<-connect(req)
#loc<-req@query #troncon

tblpeces <- sqlQuery(channel, "
				SELECT * 
				FROM 
				TblPeces")

tblpeces<-killfactor(tblpeces)
colnames(tblpeces) <- stringi::stri_trans_general(colnames(tblpeces),"ASCII-Latin")

## "PtoMuestreo" corresponds to "place_classification" from sibic database
tblpeces["place_classification"] <- tblpeces$PtoMuestreo

sqldf("drop table  if exists sudoang.doadrio_location")
sqldf("create table sudoang.doadrio_location as select * from tblpeces")



###################################################################
# Checking data from the BD_IBICAT CPE table (Catalonia 2007/2008) 
#####################################################################
file.exists("C://workspace//EDAdata//sudoang//BD_IBICAT CPE.xlsx") # TRUE

ibicat_datos <- gdata::read.xls("C://workspace//EDAdata//sudoang//BD_IBICAT CPE.xlsx", sheet="Estaci�_mostreig")
## Notes: "Estaci�_mostreig" sheet includes parameters of stations
##		  "Captures" sheet includes the abundances of species by station (and a fishing area?)

## "COD_EST" corresponds to "place_classification" from location (sibic database)
ibicat_datos["place_classification"] <- ibicat_datos$COD_EST
ibicat_datos$place_classification <- paste0("(",unlist(ibicat_datos$place_classification),")")

ibicat_datos<-killfactor(ibicat_datos)
colnames(ibicat_datos) <- stringi::stri_trans_general(colnames(ibicat_datos),"ASCII-Latin")

sqldf("drop table  if exists sudoang.ibicat_location")
sqldf("create table sudoang.ibicat_location as select * from ibicat_datos")



#######################################################################################
# Checking data from the Datos peces Cantabria 2010-2013 table (Cantabria 2010 - 2013) 
#######################################################################################
file.exists("C://workspace//EDAdata//sudoang//Datos peces Cantabria 2010-2013.xls") # TRUE

cantabria_datos <- gdata::read.xls("C://workspace//EDAdata//sudoang//Datos peces Cantabria 2010-2013.xls")
## Notes: the columns in excel was modified because there were combined cells in the colnames
## Notes II: X and Y were transformed into numbers in excel (when it was opened here, they appeared as factors)
## Notes III: ID station is missing!!!

colnames(cantabria_datos) <- stringi::stri_trans_general(colnames(cantabria_datos),"ASCII-Latin")
cantabria_datos$Fecha.de.muestreo <- as.Date(cantabria_datos$Fecha.de.muestreo)

cantabria_datos<-killfactor(cantabria_datos)

sqldf("drop table  if exists sudoang.cantabria_location")
sqldf("create table sudoang.cantabria_location as select * from cantabria_datos")



#################################################################
# Checking data from the Levante PECES_2011 table (Levante 2011) 
#################################################################

file.exists("C://workspace//EDAdata//sudoang//Levante PECES_2011.xls") # TRUE

### LEVANTE_LOCATION table: STATIONS (FQ_SITU_TRAMO sheet)
levante_datos <- gdata::read.xls("C://workspace//EDAdata//sudoang//Levante PECES_2011.xls", sheet="FQ_SITU_TRAMO")
## Notes: there aren't the coordinates, but in location (sibic database) there exist

## "PMSPCOD" and "OTROS_CODIGOS" correspond to "place_classification" from location (sibic database)
levante_datos["place_classification"] <- levante_datos$PMSPCOD
levante_datos$place_classification <- paste0("(",unlist(levante_datos$place_classification),"-",unlist(levante_datos$OTROS_CODIGOS),")")

colnames(levante_datos) <- stringi::stri_trans_general(colnames(levante_datos),"ASCII-Latin")
levante_datos$ANSPFMUES <- as.Date(levante_datos$ANSPFMUES)

levante_datos<-killfactor(levante_datos)

sqldf("drop table  if exists sudoang.levante_location")
sqldf("create table sudoang.levante_location as select * from levante_datos")


### LEVANTE_OPE table: OPERATIONS with the number of individuals (AGREGADOS sheet)
levante_ope <- gdata::read.xls("C://workspace//EDAdata//sudoang//Levante PECES_2011.xls", sheet="AGREGADOS")
colnames(levante_ope) <- stringi::stri_trans_general(colnames(levante_ope),"ASCII-Latin")
levante_ope<-killfactor(levante_ope)

levante_ope["place_classification"] <- levante_ope$PMSPCOD
levante_ope$place_classification <- paste0("(",unlist(levante_ope$place_classification),"-",unlist(levante_ope$OTROS_CODIGOS),")")

sqldf("drop table  if exists sudoang.levante_ope")
sqldf("create table sudoang.levante_ope as select * from levante_ope")


#### LEVANTE_FISH: SIZE of fish (CAPTURAS sheet)
## Notes: Take the stations where eels are measured.
##			In the excel file the coordinates don't exist.
##			Take the list of the stations and select in Qgis (see Notepad++ to write the query of selection in Qgis). 
levante_capturas <- gdata::read.xls("C://workspace//EDAdata//sudoang//Levante PECES_2011.xls", sheet="CAPTURAS")
colnames(levante_capturas) <- stringi::stri_trans_general(colnames(levante_capturas),"ASCII-Latin")
levante_capturas<-killfactor(levante_capturas)

levante_capturas["place_classification"] <- levante_capturas$PMSPCOD
levante_capturas$place_classification <- paste0("(",unlist(levante_capturas$place_classification),"-",unlist(levante_capturas$OTROS_CODIGOS),")")

sqldf("drop table  if exists sudoang.levante_fish")
sqldf("create table sudoang.levante_fish as select * from levante_capturas")

describe(levante_capturas$CPEZLTOTAL) # 13170 measured fished of 337 species
aang <- levante_capturas[levante_capturas$"NOMBRE_TAXON"=="Anguilla anguilla",]
describe(aang$CPEZLTOTAL) # There are duplicates!!!
unique(unlist(aang$place_classification))

#################################################################################
# Checking data from the NSp_EFIplus database (4 northern communities involved)
#################################################################################
file.exists("C://workspace//EDAdata//sudoang//NSp_EFIplus.mdb")
channel=odbcConnectAccess2007("C://workspace//EDAdata//sudoang//NSp_EFIplus.mdb")
sqlTables(channel)
# query="select * from Site"
# sites=sqlQuery(channel, query, errors = TRUE)

nsp_efiplus_datos <- sqlQuery(channel, 'SELECT
				s."Site code" as code,
				s."Latitude" as latitude,
				s."Longitude" as longitude,
				s."Site name" as site_name,
				s."Country abbreviation" as country,
				s."Geomorph river type" as geomorph_river,
				s."River name" as river_name,
				s."Catchment name" as catchment_name,
				s."Distance from source" as dist_from_source,
				s."Size of catchment" as size_catchment,
				s."Flow regime" as flow_regime,
				s."Lakes upstream" as lakes_upstream,
				f."Fishing_occasion_id" as fishing_occasion_id,
				f."Date",
				f."Number of runs" as nb_runs,
				f."Runs separated" as runs_separated,
				f."Water temperature" as water_temp,
				f."Locality length" as locality_length,
				f."Locality width" as locality_width,
				f."Fished area" as fished_area,
				f."Wetted width" as wetted_area
				FROM "Site" s LEFT JOIN "Fishing_occasion" f ON f."Site code" =  s."Site code"')

nsp_efiplus_datos<-killfactor(nsp_efiplus_datos)
colnames(nsp_efiplus_datos) <- stringi::stri_trans_general(colnames(nsp_efiplus_datos),"ASCII-Latin")

## using as.Date, the date "2003-09-11 CEST" is changed into "2003-09-10" (because of CEST?)
# nsp_efiplus_datos$Date <- as.Date(nsp_efiplus_datos$Date) ## Do not changed it, waiting for discussion

## "code" corresponds to "place_classification" from sibic database
nsp_efiplus_datos["place_classification"] <- nsp_efiplus_datos$code
nsp_efiplus_datos$place_classification <- paste0("(",unlist(nsp_efiplus_datos$place_classification),")")

sqldf("drop table  if exists sudoang.nsp_efiplus_location")
sqldf("create table sudoang.nsp_efiplus_location as select * from nsp_efiplus_datos")


### NSP_EFIPLUS_FISH table: LENGTH and WEIGHT of individuals
length_efiplus <- sqlQuery(channel, "
				SELECT * 
				FROM 
				Length")

colnames(length_efiplus)[1] <- "lenth_id"
colnames(length_efiplus)[2] <- "site_code"
colnames(length_efiplus)[4] <- "species"
colnames(length_efiplus)[5] <- "run"
colnames(length_efiplus)[6] <- "total_length"

length_efiplus<-killfactor(length_efiplus)
colnames(length_efiplus) <- stringi::stri_trans_general(colnames(length_efiplus),"ASCII-Latin")
length_efiplus["place_classification"] <- length_efiplus$site_code
length_efiplus$place_classification <- paste0("(",unlist(length_efiplus$place_classification),")")

describe(length_efiplus$total_length)
aang <- length_efiplus[length_efiplus$species=="Anguilla anguilla",]
describe(aang$total_length)
unique(unlist(aang$place_classification))

sqldf("drop table if exists sudoang.nsp_efiplus_fish")
sqldf("create table sudoang.nsp_efiplus_fish as select * from length_efiplus")

### NSP_EFIPLUS_OPE table: NB of INDIVIDUALS and BIOMASS
biomass_efiplus <- sqlQuery(channel,' 
				SELECT 
				"Catch_id",
				"Site code" as site_code,
				"Date",
				"Species",
				"Run1 number all" as run_1,
				"Run2 number all" as run_2,
				"Run3 number all" as run_3,
				"Run4 number all" as run_4,
				"Total number all" as total_nb,
				"Recruitment",
				"Fishlength", 
				"Length calculate method" as length_calculate_method,
				"Biomass estimate" as biomass_estimate,
				"Total abundance" as total_abundace,
				"Abundance estimate" as abundance_estimate,
				"Estimated efficiency" as "estimated_efficiency"
				FROM 
				Catch')
# fishlength s= whether they have taken size or not
# total abundance =10^4 NCS/surface (it's per ha)

biomass_efiplus<-killfactor(biomass_efiplus)
colnames(biomass_efiplus) <- stringi::stri_trans_general(colnames(biomass_efiplus),"ASCII-Latin")
biomass_efiplus["place_classification"] <- biomass_efiplus$site_code
biomass_efiplus$place_classification <- paste0("(",unlist(biomass_efiplus$place_classification),")")

sqldf("drop table  if exists sudoang.nsp_efiplus_ope")
sqldf("create table sudoang.nsp_efiplus_ope as select * from biomass_efiplus")


########################################################################
# Checking data from the PECES_URSAREA table (Basque Country 1993/2013) 
########################################################################
file.exists("C://workspace//EDAdata//sudoang//PECES_URSAREA.XLSX") # TRUE

peces_ursarea_datos <- gdata::read.xls("C://workspace//EDAdata//sudoang//PECES_URSAREA.XLSX")

## "COD_ESTACION " corresponds to "place_classification" from location (sibic database)
## Notes: In COD_ESTACION there are 196 levels for 16601 rows
peces_ursarea_datos["place_classification"] <- peces_ursarea_datos$COD_ESTACION 

peces_ursarea_datos<-killfactor(peces_ursarea_datos)
colnames(peces_ursarea_datos) <- stringi::stri_trans_general(colnames(peces_ursarea_datos),"ASCII-Latin")
peces_ursarea_datos$FECHA <- as.Date(peces_ursarea_datos$FECHA)

sqldf("drop table  if exists sudoang.peces_ursarea_datos_location")
sqldf("create table sudoang.ursarea_location as select * from peces_ursarea_datos")


table(peces_ursarea_datos$VARIABLE) # 2493 measured fished of 31 species
aang <- peces_ursarea_datos[peces_ursarea_datos$ESPECIE=="Anguilla anguilla",]
long <- aang[aang$VARIABLE=="Longitud media",] # 281 measured eels, 2002-2013, 31.15cm mean
describe(long$COD_ESTACION) # 92
unique(unlist(long$COD_ESTACION))

#########################################################################################################
# Checking data from the REGISTRO ICTIOLOGICO DE NAVARRA database (1998-2012 and 52 communities invoved)
#########################################################################################################
file.exists("C://workspace//EDAdata//sudoang//REGISTRO ICTIOLOGICO DE NAVARRA.accdb")
channel=odbcConnectAccess2007("C://workspace//EDAdata//sudoang//REGISTRO ICTIOLOGICO DE NAVARRA.accdb")
sqlTables(channel)
#query="select * from Site"						# There is no this information
#sites=sqlQuery(channel, query, errors = TRUE)	# There is no this information

## Query: select * from CABECERA_FICHA and left join with:
##												- PROVINCIAS (Cod Provincia)
##												- TRAMOS (Cod tramo)
##												- RIOS (Cod Rio)
##												- SUBCUENCAS (Cod SubCuenca)
#tram."Cod Tramo",
#rio."Cod Rio",
#sub."Cod SubCuenca",

navarra_datos <- sqlQuery(channel, '
				SELECT 
				cab."Cod tramo",
				cab."Fecha",
				cab."UTMX",
				cab."UTMY",
				cab."Localidad",
				cab."Cod provincia",
				cab."Tiempo muestreo",
				cab."Longitud muestreo",
				cab."Anchura rio",
				prov."Cod Provincia",
				prov."NombreProvincia",
				
				tram."NombreTramo",
				tram."Cod rio",

				rio."NombreRio",
				rio."Cod SubCuenca",

				sub."NombreSubCuenca",
				sub."Cod Cuenca"
				FROM "CABECERA_FICHA" cab JOIN "PROVINCIAS" prov ON prov."Cod Provincia" = cab."Cod provincia" 
				JOIN "TRAMOS" tram ON tram."Cod Tramo" = cab."Cod tramo"')

#				JOIN "RIOS" rio ON rio."Cod Rio" = tram."Cod rio"
#				JOIN "SUBCUENCAS" sub ON sub."Cod SubCuenca" = rio."Cod SubCuenca"')


navarra_datos<-killfactor(navarra_datos)
colnames(navarra_datos) <- stringi::stri_trans_general(colnames(navarra_datos),"ASCII-Latin")

## "" corresponds to "place_classification" from sibic database
navarra_datos["place_classification"] <- navarra_datos$

sqldf("drop table  if exists sudoang.navarra_location")
sqldf("create table sudoang.navarra_location as select * from navarra_datos")



###############################################################
# UPDATED DATA TO INSERT IN POSTGRESQL
# 		Have a first look to present int La Coru�a meeting
#		For the moment, only the stations are taken
###############################################################

#### Guipuzkoa data (sent by Iker) -----------------------------
#### DFG_GIPUZKOA FISH DATABASE_12_11_2018 table ---------------
################################################################
## In DFG_DATABASE_Density_biomass_before 1996.xlsx table there are information about:
##		species table: species code
##		Density_biomass<1996 table: sample code, station, date, nb of captured fish in each sample, density, estimated biomass 
## Coordinates don't appear

path <- "C://workspace//EDAdata//sudoang//DFG_GIPUZKOA FISH DATABASE_12_11_2018.xlsx"
file.exists(path)
gdata::sheetNames(path)

### GUIPUZ_STATION table: stations
guipuz_station <- gdata::read.xls(path, sheet="Stations") 
str(guipuz_station)
#data.frame':	427 obs. of  11 variables:
# 		$ Station     : Factor w/ 427 levels "555555","AGA08500",..: 1 2 3 4 5 6 7 8 9 10 ...
# 		$ Ecorregi�n  : Factor w/ 5 levels "","EJP","PRC",..: 1 5 5 5 5 5 5 5 5 5 ...
# 		$ River       : Factor w/ 105 levels "AGA","AIT","AIX",..: 4 1 1 1 1 1 1 1 1 1 ...
# 		$ Estaci�n    : Factor w/ 420 levels "A. AB. AIXOLA",..: 277 140 109 138 253 60 117 113 128 201 ...
# 		$ UTMX_ETRS89 : num  NA 569172 568764 568761 567821 ...
# 		$ UTMY_ETRS89 : num  NA 4756608 4756587 4756504 4756969 ...
# 		$ UTMZ_ETRS89 : int  NA 300 0 285 0 270 0 0 0 215 ...
# 		$ PKdes..m.   : Factor w/ 294 levels "","1,096.10",..: 1 57 1 54 48 239 1 1 1 236 ...
# 		$ Localizaci�n: Factor w/ 368 levels ""," En frente segundo caser�o",..: 1 24 66 142 247 159 67 332 68 316 ...
# 		$ ECORREG_2   : int  NA 0 0 0 0 0 0 0 0 0 ...
# 		$ Station.1   : int  998 174 932 149 490 115 933 854 934 167 ...

guipuz_station<-killfactor(guipuz_station)
colnames(guipuz_station) <- stringi::stri_trans_general(colnames(guipuz_station),"ASCII-Latin")
sqldf("create table sudoang.guipuz_station as select * from guipuz_station")

### GUIPUZ_OPE table: NB of INDIVIDUALS and BIOMASS
path <- "C://workspace//EDAdata//sudoang//DFG_GIPUZKOA FISH DATABASE_12_11_2018.csv"
gipuz_ope<- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)
str(gipuz_ope)

colnames(gipuz_ope)[1] <- "type"
colnames(gipuz_ope)[2] <- "organization"
colnames(gipuz_ope)[3] <- "year"
colnames(gipuz_ope)[4] <- "n_series"
colnames(gipuz_ope)[5] <- "sampling"
colnames(gipuz_ope)[6] <- "station"
colnames(gipuz_ope)[7] <- "study"
colnames(gipuz_ope)[8] <- "date"
colnames(gipuz_ope)[9] <- "nb_tot_ha"
colnames(gipuz_ope)[10] <- "biom_tot_ha"
colnames(gipuz_ope)[11] <- "nb_tot"
colnames(gipuz_ope)[12] <- "shannon_index"
colnames(gipuz_ope)[13] <- "sampling_surface"
colnames(gipuz_ope)[14] <- "nb_species"
colnames(gipuz_ope)[15] <- "sampling_length"
colnames(gipuz_ope)[16] <- "sampling_width"

gipuz_ope <- killfactor(gipuz_ope)
colnames(gipuz_ope) <- stringi::stri_trans_general(colnames(gipuz_ope),"ASCII-Latin")

# Delete rows when station is null
gipuz_ope <- gipuz_ope[complete.cases(gipuz_ope[ , 6]),]

#Problem with date: modification in the excel table to obtain numerical format, and switch to the good order
gipuz_ope$date <- as.Date(parse_date_time(gipuz_ope$date, orders = "dmY"))

sqldf("drop table if exists sudoang.gipuz_ope")
sqldf("create table sudoang.guipuz_ope as select * from gipuz_ope")

### GIPUZ_FISH table: LENGTH and WEIGHT of individuals
path <- "C://workspace//EDAdata//sudoang//DFG_GIPUZKOA FISH DATABASE_12_11_2018_biom.csv"
gipuz_fish<- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)
str(gipuz_fish)

colnames(gipuz_fish)[1] <- "sampling"
colnames(gipuz_fish)[2] <- "pass"
colnames(gipuz_fish)[3] <- "species"
colnames(gipuz_fish)[5] <- "length_mm"
colnames(gipuz_fish)[6] <- "weight_g"
colnames(gipuz_fish)[7] <- "nb_scale"
colnames(gipuz_fish)[8] <- "class_age"
colnames(gipuz_fish)[9] <- "typeang"
colnames(gipuz_fish)[10] <- "marca"
colnames(gipuz_fish)[11] <- "dv_mm"
colnames(gipuz_fish)[12] <- "dh_mm"
colnames(gipuz_fish)[13] <- "lap_mm"

gipuz_fish <- killfactor(gipuz_fish)
colnames(gipuz_fish) <- stringi::stri_trans_general(colnames(gipuz_fish),"ASCII-Latin")

sqldf("drop table if exists sudoang.guipuz_fish")
sqldf("create table sudoang.guipuz_fish as select * from gipuz_fish")


#### PORTUGAL, NEW DATA FROM Isabel ---------------------------------
#### Anguillaanguilla_datacollectionFCUL_Portugal_Review table-------
#####################################################################
### Portugal table: stations
path <- "C://workspace//EDAdata//sudoang//Anguillaanguilla_datacollectionFCUL_Portugal_Review.xlsx"
file.exists(path)
gdata::sheetNames(path)
#  "help-EEL_data" "stations"      "operation"     "fish"    
station_p <- gdata::read.xls(path, sheet="stations") 
str(station_p)
#data.frame':	745 obs. of  15 variables:
#     $ Identifier                  : int  1 2 3 4 5 6 7 8 9 10 ...
#     $ Source                      : Factor w/ 4 levels "Almeida et al",..: 1 1 1 1 1 1 1 1 1 1 ...
#     $ Layer.name                  : logi  NA NA NA NA NA NA ...
#     $ Code                        : Factor w/ 743 levels "A1","A2","A3",..: 1 2 3 149 150 151 727 728 729 147 ...
#     $ Label                       : Factor w/ 403 levels "","-","Abela Jusante",..: 2 2 2 2 2 2 2 2 2 2 ...
#     $ X.longitude                 : num  -8.24 -8.21 -8.2 -8.32 -8.32 ...
#     $ Y.latitude                  : num  40.3 40.3 40.3 40.2 40.2 ...
#     $ Spatial.Reference.Identifier: Factor w/ 1 level "WGS1984-EPSG4326": 1 1 1 1 1 1 1 1 1 1 ...
#     $ Basin                       : Factor w/ 33 levels "ALGARVE","ANCORA",..: 20 20 20 20 20 20 32 32 32 12 ...
#     $ Stream                      : Factor w/ 563 levels "Afl. R. Gondar",..: 470 470 470 501 501 501 521 521 521 557 ...
#     $ X                           : logi  NA NA NA NA NA NA ...
#     $ X.1                         : logi  NA NA NA NA NA NA ...
#     $ X.2                         : logi  NA NA NA NA NA NA ...
#     $ X.3                         : logi  NA NA NA NA NA NA ...
#     $ X.4                         : logi  NA NA NA NA NA NA ...
station_p<-station_p[,1:10]
station_p <- stacomirtools::killfactor(station_p)
sqldf("create table sudoang.portugal_location as select * from station_p")

### Portugal table: operations
path <- "C://workspace//EDAdata//sudoang//Anguillaanguilla_datacollectionFCUL_Portugal_Review_operation.csv"
file.exists(path)
portugal_ope<- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)
str(portugal_ope)

colnames(portugal_ope) <- stringi::stri_trans_general(colnames(portugal_ope),"ASCII-Latin")

# Convert character into date but it is in different formats:
portugal_ope$op_dat[grepl("0000",portugal_ope$op_dat)] <- substring(portugal_ope$op_dat[grepl("0000",portugal_ope$op_dat)], 1, 4)

# "08-01" is given for those dates with day and month. The same is done for the rest of data (SIBIC for example)
portugal_ope$op_dat[nchar(portugal_ope$op_dat)==4] <- str_c(portugal_ope$op_dat[nchar(portugal_ope$op_dat)==4], "-08-01")

# Using lubridate::parse produces error for which dates whose length are different of the rest
portugal_ope$dat[nchar(portugal_ope$op_dat)==10] <- as.Date(lubridate::parse_date_time(portugal_ope$op_dat[nchar(portugal_ope$op_dat)==10], orders = c("dmy","ymd")))
portugal_ope$dat[nchar(portugal_ope$op_dat)==8] <- as.Date(lubridate::parse_date_time(portugal_ope$op_dat[nchar(portugal_ope$op_dat)==8], orders = "ymd"))

# The date is numeric, change into date format, but specifying the beginning of the date series (1970-01-01)
portugal_ope$dat <- zoo::as.Date(portugal_ope$dat)

portugal_ope_cor <- portugal_ope
str(portugal_ope_cor)

# The date is also corrected in porstgresql
sqldf("update sudoang.portugal_ope set op_dat = portugal_ope_cor.dat from portugal_ope_cor where portugal_ope_cor.op_id = portugal_ope.op_id")

sqldf("drop table if exists sudoang.portugal_ope")
sqldf("create table sudoang.portugal_ope as select * from portugal_ope")

### Portugal table: LENGTH of individuals
path <- "C://workspace//EDAdata//sudoang//Anguillaanguilla_datacollectionFCUL_Portugal_Review_fish.csv"
portugal_fish<- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)
str(portugal_fish)


# Convert character into date but it is in different formats:
portugal_fish$op_dat[grepl("0000",portugal_fish$op_dat)] <- substring(portugal_fish$op_dat[grepl("0000",portugal_fish$op_dat)], 1, 4)

# "08-01" is given for those dates with day and month. The same is done for the rest of data (SIBIC for example)
portugal_fish$op_dat[nchar(portugal_fish$op_dat)==4] <- str_c(portugal_fish$op_dat[nchar(portugal_fish$op_dat)==4], "-08-01")

# Using lubridate::parse produces error for which dates whose length are different of the rest
portugal_fish$dat[nchar(portugal_fish$op_dat)==10] <- as.Date(lubridate::parse_date_time(portugal_fish$op_dat[nchar(portugal_fish$op_dat)==10], orders = c("dmy","ymd")))
portugal_fish$dat[nchar(portugal_fish$op_dat)==8] <- as.Date(lubridate::parse_date_time(portugal_fish$op_dat[nchar(portugal_fish$op_dat)==8], orders = "ymd"))

# The date is numeric, change into date format, but specifying the beginning of the date series (1970-01-01)
portugal_fish$dat <- zoo::as.Date(portugal_fish$dat)

portugal_fish_cor <- portugal_fish
str(portugal_fish_cor)

portugal_fish_cor$ang_pds<-as.numeric(portugal_fish_cor$ang_pds)
portugal_fish_cor$ang_samplnb<-as.numeric(portugal_fish_cor$ang_samplnb)
portugal_fish_cor$ang_pect<-as.numeric(portugal_fish_cor$ang_pect)
portugal_fish_cor$ang_eye_diam_vert<-as.numeric(portugal_fish_cor$ang_eye_diam_vert)
portugal_fish_cor$ang_eye_diam_horiz<-as.numeric(portugal_fish_cor$ang_eye_diam_horiz)

sqldf("drop table if exists sudoang.portugal_fish")
sqldf("create table sudoang.portugal_fish as select * from portugal_fish_cor")


#### PORTUGAL BIS, with SILVERING DATA FROM Isabel ----------------------------
#### silver eels_portugal_sampling prior to SUDOANG Apr 2019 table ------------
###############################################################################
### Portugal table: stations
path <- "C://workspace//EDAdata//sudoang//silver eels_portugal_sampling prior to SUDOANG Apr 2019.xlsx"
file.exists(path)

portugal_location_bis <- read_excel(path, sheet=1, skip=0)
str(portugal_location_bis)

duplicated(portugal_location_bis$sta_id)

sqldf("drop table if exists sudoang.portugal_location_bis")
sqldf("create table sudoang.portugal_location_bis as select * from portugal_location_bis")


### Portugal table: operations
portugal_ope_bis <- read_excel(path, sheet=3, skip=0)
str(portugal_ope_bis)

portugal_ope_bis$op_dat <- as.Date(portugal_ope_bis$op_dat)
portugal_ope_bis$op_dens <- as.numeric(portugal_ope_bis$op_dens)

sqldf("drop table if exists sudoang.portugal_ope_bis")
sqldf("create table sudoang.portugal_ope_bis as select * from portugal_ope_bis")


### Portugal table: fish
portugal_fish_bis <- read_excel(path, sheet=2, skip=0)
str(portugal_fish_bis)

sqldf("drop table if exists sudoang.portugal_fish_bis")
sqldf("create table sudoang.portugal_fish_bis as select * from portugal_fish_bis")


#### ASTURIAS_pesca_electrica: the government agency of Asturias (sent by Luc�a Garc�a Florez)------
####################################################################################################
file.exists("C://workspace//EDAdata//sudoang//ASTURIAS_pesca_electrica.xlsx")

# STATION
asturias_location <- gdata::read.xls("C://workspace//EDAdata//sudoang//ASTURIAS_pesca_electrica.xlsx", sheet="station")

asturias_location<-killfactor(asturias_location)
colnames(asturias_location) <- stringi::stri_trans_general(colnames(asturias_location),"ASCII-Latin")

sqldf("drop table if exists sudoang.asturias_location")
sqldf("create table sudoang.asturias_location as select * from asturias_location")

# OPERATION
asturias_ope <- read_excel("C://workspace//EDAdata//sudoang//ASTURIAS_pesca_electrica.xlsx", sheet="operation", skip=0)
asturias_ope$X__1 <- NULL
asturias_ope$op_dat <- as.Date(asturias_ope$op_dat)
str(asturias_ope) # 210 obs. of  15 variables

asturias_ope<-killfactor(asturias_ope)
colnames(asturias_ope) <- stringi::stri_trans_general(colnames(asturias_ope),"ASCII-Latin")

sqldf("drop table if exists sudoang.asturias_ope")
sqldf("create table sudoang.asturias_ope as select * from asturias_ope")

# FISH
asturias_fish <- read_excel("C://workspace//EDAdata//sudoang//ASTURIAS_pesca_electrica.xlsx", sheet="fish", skip=0)
asturias_fish$ang_pect <- as.numeric(asturias_fish$ang_pect)
str(asturias_fish) # 12830 obs. of  12 variables

sqldf("drop table if exists sudoang.asturias_fish")
sqldf("create table sudoang.asturias_fish as select * from asturias_fish")


#### Peixos_SUDOANG database: Catalan Water Agency (sent by Lluis Zamora)-------------------------
###################################################################################################
file.exists("C://workspace//EDAdata//sudoang//Peixos_SUDOANG.accdb")
channel=odbcConnectAccess2007("C://workspace//EDAdata//sudoang//Peixos_SUDOANG.accdb")
sqlTables(channel)

# STATION
peixos_loc <- sqlQuery(channel,"
				SELECT 
				Codigo AS cod_stat,
				Nombre AS name_stat,
				COD_DEMAR AS code_demar,
				COD_CUENCA AS code_basin,
				UTMX AS utm_x,
				UTMY AS utm_y,
				Huso AS time_zone,
				Altitud AS altitude,
				ID AS id_stat
				FROM Tbl_Estaciones
				WHERE UTMX > 0")

peixos_loc<-killfactor(peixos_loc)
colnames(peixos_loc) <- stringi::stri_trans_general(colnames(peixos_loc),"ASCII-Latin")
str(peixos_loc) # 300 obs. of  9 variables

sqldf("drop table  if exists sudoang.catalonia_station")
sqldf("create table sudoang.catalonia_station as select * from peixos_loc")

# OPERATION
# Joining two tables to have all the information about operations
catalonia_ope1 <- sqlQuery(channel, "SELECT 
				Codigo AS cod_stat,
				Nombre AS name_ope,
				Fecha AS date_ope,
				NombreEspecie AS name_species,
				CuentaDeLong AS nb_indiv,
				SumaDePeso AS sum_weight,
				SuperficiePesca AS fishing_surface,
				Densitat AS density,
				Biomassa AS biomass 
				FROM Densitat_Biomassa")
catalonia_ope1<-killfactor(catalonia_ope1)
colnames(catalonia_ope1) <- stringi::stri_trans_general(colnames(catalonia_ope1),"ASCII-Latin")
str(catalonia_ope1) # 443 obs. of  9 variables
catalonia_ope1$date_ope <- as.Date(catalonia_ope1$date_ope)

catalonia_ope2 <- sqlQuery(channel, "SELECT 
				ID as id_ope,
				IDEstacion as id_stat,
				Fecha AS date_ope,
				LongPesca as fihsed_length,
				AnchoPesca as fihsed_width,
				SuperficiePesca as fihsed_surface,
				TipCant as type_quantity,
				Result as comment 
				FROM Tbl_Peces_ind")
catalonia_ope2<-killfactor(catalonia_ope2)
colnames(catalonia_ope2) <- stringi::stri_trans_general(colnames(catalonia_ope2),"ASCII-Latin")
str(catalonia_ope2) # 206 obs. of  8 variables
catalonia_ope2$date_ope <- as.Date(catalonia_ope2$date_ope)

# It doesn't work:
test<- sqlQuery(channel, "SELECT 
				ope.Codigo AS cod_ope,
				ope.Nombre AS name_ope,
				ope.Fecha AS date_ope,
				ope.NombreEspecie AS name_species,
				ope.CuentaDeLong AS nb_indiv,
				ope.SumaDePeso AS sum_weight,
				ope.SuperficiePesca AS fishing_surface,
				ope.Densitat AS density,
				ope.Biomassa AS biomass,
				stat.Codigo AS cod_stat,
				stat.ID AS id0,
				fish.ID as id_ope,
				fish.IDEstacion as id_stat,
				fish.Fecha AS date_op,
				fish.LongPesca as fihsed_length,
				fish.AnchoPesca as fihsed_width,
				fish.SuperficiePesca as fihsed_surface,
				fish.TipCant as type_quantity,
				fish.Result as result
				FROM Densitat_Biomassa AS ope 
				JOIN Tbl_Estaciones AS stat ON stat.Codigo = ope.Codigo 
				JOIN Tbl_Peces_ind AS fish ON fish.IDEstacion = stat.ID")

# As alternative:
ope1 <- merge(peixos_loc[, c("cod_stat", "id_stat")], catalonia_ope1, by = "cod_stat", all.y = TRUE)
str(ope1) # 443 obs. of  10 variables
ope2 <- merge(x = ope1, y = catalonia_ope2, by = c("id_stat", "date_ope"), all.x = TRUE)
str(ope2) # 443 obs. of  16 variables

sqldf("drop table  if exists sudoang.catalonia_ope")
sqldf("create table sudoang.catalonia_ope as select * from ope2")

# FISH
catalonia_fish <- sqlQuery(channel, "
				SELECT 
				ID as id_fish,
				IDTblPeces as id_ope, 
				IDEspecie as id_species,
				Long as length,
				Peso as weight
				FROM 
				Tbl_Peces_dat")
catalonia_fish <- killfactor(catalonia_fish)
str(catalonia_fish) # 22102 obs. of  5 variables

sqldf("drop table  if exists sudoang.catalonia_fish")
sqldf("create table sudoang.catalonia_fish as select * from catalonia_fish")


#### ANGUILAS_GALICIA_2017 table: the Xunta of Galicia (sent by Fernando Tilves Pazos)---------------
#### CEROS_ANGUILA shapefile: the Xunta of Galicia (sent by Francisco Hervella)----------------------
#####################################################################################################

setwd("C://workspace//EDAdata//sudoang")

# STATION
galicia_sta_ope <- read_excel("ANGUILAS_GALICIA_2017.xlsx", sheet=1, skip=0)
colnames(galicia_sta_ope)[1] <- "cod_stat"
colnames(galicia_sta_ope)[2] <- "data_source"
colnames(galicia_sta_ope)[3] <- "station"
colnames(galicia_sta_ope)[4] <- "op_dat"
colnames(galicia_sta_ope)[5] <- "river"
colnames(galicia_sta_ope)[6] <- "place"
colnames(galicia_sta_ope)[7] <- "province"
colnames(galicia_sta_ope)[8] <- "efi_code"
colnames(galicia_sta_ope)[9] <- "utm_x"
colnames(galicia_sta_ope)[10] <- "utm_y"
colnames(galicia_sta_ope)[11] <- "nb_pass"
colnames(galicia_sta_ope)[12] <- "fished_length"
colnames(galicia_sta_ope)[13] <- "fished_width"

galicia_sta_ope$op_dat <- as.Date(galicia_sta_ope$op_dat)
galicia_sta_ope<-killfactor(galicia_sta_ope)
str(galicia_sta_ope) # 3700 obs. of  13 variables

# There is another table with the operations of other species than eels:
galicia <- rgdal::readOGR(dsn="C://use/azti/sudoang/data/GT1_eel_database/Galicia/ceros_anguila_shp", layer="Ceros_anguila")
galicia_zeros <- galicia@data
galicia_zeros <- killfactor(galicia_zeros)
# Fecha = date is character
galicia_zeros$Fecha <- as.Date(galicia_zeros$Fecha)

colnames(galicia_zeros)[1] <- "data_source"
colnames(galicia_zeros)[2] <- "cod_stat"
colnames(galicia_zeros)[3] <- "station"
colnames(galicia_zeros)[4] <- "op_dat"
colnames(galicia_zeros)[5] <- "river"
colnames(galicia_zeros)[6] <- "place"
colnames(galicia_zeros)[7] <- "province"
colnames(galicia_zeros)[11] <- "utm_x"
colnames(galicia_zeros)[12] <- "utm_y"
colnames(galicia_zeros)[18] <- "nb_pass"
colnames(galicia_zeros)[19] <- "fished_length"
colnames(galicia_zeros)[20] <- "fished_width"
galicia_zeros <- galicia_zeros[, c("data_source", "cod_stat", "station", "op_dat", "river", "place", "province", "utm_x", "utm_y",
				"nb_pass", "fished_length", "fished_width", "ZEC")] # 1602 obs. of  13 variables
str(galicia_zeros)
# There is no duplicates between the stations of the two tables:
# test <- merge(x = galicia_sta_ope, y = galicia_zeros, by = "cod_stat") # 0 obs

galicia_ope <- plyr::rbind.fill(galicia_sta_ope, galicia_zeros)
str(galicia_ope) # 5302 obs. of  14 variables

# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
galicia_ope <- st_as_sf(galicia_ope, coords = c("utm_x", "utm_y"), crs = 25829)
galicia_ope <- st_transform(x = galicia_ope, crs = 3035)

galicia_ope <- galicia_ope%>%
		mutate(sta_id = 1:n())%>%
		mutate(id=paste0("GAL_",sta_id))
str(galicia_ope) ## 5302 obs. of  15 variables

st_write(galicia_ope, dsn = con, layer = "galicia_ope", overwrite = TRUE, append = FALSE)

# FISH
galicia_fish <- read_excel("ANGUILAS_GALICIA_2017.xlsx", sheet=2, skip=0)
str(galicia_fish) # 44191 obs. of  8 variables

colnames(galicia_fish)[1] <- "cod_stat"
colnames(galicia_fish)[2] <- "species"
colnames(galicia_fish)[3] <- "length"
colnames(galicia_fish)[4] <- "weight"
colnames(galicia_fish)[5] <- "op_pass"
colnames(galicia_fish)[6] <- "frequency"
colnames(galicia_fish)[7] <- "age"
colnames(galicia_fish)[8] <- "stage"

sqldf("drop table if exists sudoang.galicia_fish")
sqldf("create table sudoang.galicia_fish as select * from galicia_fish")


#### BASQUE COUNTRY (sent by Alberto Aguirre, ANBIOTEK, data from URA)) ------------------------------
#### ANBIOTEK_pesca_electrica_SUDOANG_E.1.1 table ----------------------------------------------------
#### 2013_anguila_datos table (SILVERING information): URA basque gouvernment (sent by Esti D�az) ----
#### 2014_anguila_datos table (SILVERING information): URA basque gouvernment (sent by Esti D�az) ----
######################################################################################################

# STATION
bc_station <- read_excel("C://workspace//EDAdata//sudoang//ANBIOTEK_pesca_electrica_SUDOANG_E.1.1.xlsx", sheet=1, skip=0)
str(bc_station) # 179 obs. of  9 variables
bc_station <- killfactor(bc_station)

# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
bc_station$sta_X <- as.numeric(bc_station$sta_X)
bc_station$sta_Y <- as.numeric(bc_station$sta_Y)
bc_station <- st_as_sf(bc_station, coords = c("sta_X", "sta_Y"), crs = 25830)
bc_station <- st_transform(x = bc_station, crs = 3035)

bc_station <- bc_station%>%
		mutate(id0 = 1:n())%>%
		mutate(id=paste0("BAS_",id0))
str(bc_station) ## 179 obs. of  10 variables

st_write(bc_station, dsn = con, layer = "bc_station", overwrite = TRUE, append = FALSE)

# OPERATION
bc_ope <- read_excel("C://workspace//EDAdata//sudoang//ANBIOTEK_pesca_electrica_SUDOANG_E.1.1.xlsx", sheet=2, skip=0)
bc_ope$op_dat <- as.Date(bc_ope$op_dat)
str(bc_ope) # 885 obs. of  16 variables

bc_ope<-killfactor(bc_ope)
colnames(bc_ope) <- stringi::stri_trans_general(colnames(bc_ope),"ASCII-Latin")

sqldf("drop table if exists sudoang.bc_ope")
sqldf("create table sudoang.bc_ope as select * from bc_ope")

# FISH
bc_fish <- read_excel("C://workspace//EDAdata//sudoang//ANBIOTEK_pesca_electrica_SUDOANG_E.1.1.xlsx", sheet=3, skip=0)
bc_fish <- killfactor(bc_fish)

colnames(bc_fish)[1] <- "ang_op_id"
colnames(bc_fish)[2] <- "ang_sta_id"
colnames(bc_fish)[3] <- "ang_sta2"
colnames(bc_fish)[4] <- "ang_pass"
colnames(bc_fish)[5] <- "ang_lng_cm"
colnames(bc_fish)[6] <- "ang_pds_g"
colnames(bc_fish)[7] <- "ang_pds_estimated_g"
str(bc_fish) # 5981 obs. of  7 variables

bc_fish[,"pectoral_fin_mm"] <- NA
bc_fish$pectoral_fin_mm <- as.numeric(bc_fish$pectoral_fin_mm)
bc_fish[,"horiz_diam_mm"] <- NA
bc_fish$horiz_diam_mm <- as.numeric(bc_fish$horiz_diam_mm)
bc_fish[,"vert_diam_mm"] <- NA
bc_fish$vert_diam_mm <- as.numeric(bc_fish$vert_diam_mm)
bc_fish[,"back_color"] <- NA
bc_fish$back_color <- as.character(bc_fish$back_color)
bc_fish[,"belly_color"] <- NA
bc_fish$belly_color <- as.character(bc_fish$belly_color)
bc_fish[,"lateral_line"] <- NA
bc_fish$lateral_line <- as.numeric(bc_fish$lateral_line)

bc_fish <- bc_fish[, c("ang_op_id", "ang_sta_id", "ang_sta2", "ang_pass", "ang_lng_cm", "ang_pds_g", "ang_pds_estimated_g",
				"pectoral_fin_mm", "horiz_diam_mm", "vert_diam_mm", "back_color", "belly_color","lateral_line")]
str(bc_fish) # 5981 obs. of  13 variables

sqldf("drop table if exists sudoang.bc_fish")
sqldf("create table sudoang.bc_fish as select * from bc_fish")

# More tables for fish: Information about SILVERING
# Only the data of fish is imported because the operation are already in the previous tables
## 2013
path <- "C://workspace//EDAdata//sudoang//2013_anguila_datos.csv"
bc_2013 <- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)
str(bc_2013) # 99 obs. of  10 variables

colnames(bc_2013)[1] <- "ang_op_id"
colnames(bc_2013)[2] <- "ang_sta_id"
colnames(bc_2013)[3] <- "ang_lng_cm"
colnames(bc_2013)[4] <- "ang_pds_estimated_g"
colnames(bc_2013)[5] <- "pectoral_fin_mm"
colnames(bc_2013)[6] <- "horiz_diam_mm"
colnames(bc_2013)[7] <- "vert_diam_mm"
colnames(bc_2013)[8] <- "back_color"		# �NG�, black; �OS�, dark; �PR�, brown or bronze
colnames(bc_2013)[9] <- "belly_color"		# �AM�, yellow; �BA�, white-yellow; �BL�, white; �PL�, silver
colnames(bc_2013)[10] <- "lateral_line" 	# �0�, without; �1�, moderately marked; �2�, very marked

bc_2013[,"ang_sta2"] <- NA
bc_2013[,"ang_pass"] <- NA
bc_2013[,"ang_pds_g"] <- NA

bc_2013 <- bc_2013[, c("ang_op_id", "ang_sta_id", "ang_sta2", "ang_pass", "ang_lng_cm", "ang_pds_g", "ang_pds_estimated_g",
				"pectoral_fin_mm", "horiz_diam_mm", "vert_diam_mm", "back_color", "belly_color","lateral_line")]
str(bc_2013) # 99 obs. of  13 variables

## 2014
path <- "C://workspace//EDAdata//sudoang//2014_anguila_datos.csv"
bc_2014 <- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)

colnames(bc_2014)[1] <- "ang_op_id"
colnames(bc_2014)[2] <- "ang_sta_id"
colnames(bc_2014)[3] <- "ang_lng_cm"
colnames(bc_2014)[4] <- "ang_pds_estimated_g"
colnames(bc_2014)[5] <- "pectoral_fin_mm"
colnames(bc_2014)[6] <- "horiz_diam_mm"
colnames(bc_2014)[7] <- "vert_diam_mm"
colnames(bc_2014)[8] <- "back_color"		# �NG�, black; �OS�, dark; �PR�, brown or bronze
colnames(bc_2014)[9] <- "belly_color"		# �AM�, yellow; �BA�, white-yellow; �BL�, white; �PL�, silver
colnames(bc_2014)[10] <- "lateral_line" 	# �0�, without; �1�, moderately marked; �2�, very marked

bc_2014[,"ang_sta2"] <- NA
bc_2014[,"ang_pass"] <- NA
bc_2014[,"ang_pds_g"] <- NA

bc_2014 <- bc_2014[, c("ang_op_id", "ang_sta_id", "ang_sta2", "ang_pass", "ang_lng_cm", "ang_pds_g", "ang_pds_estimated_g",
				"pectoral_fin_mm", "horiz_diam_mm", "vert_diam_mm", "back_color", "belly_color","lateral_line")]
str(bc_2014) # 136 obs. of  13 variables

# Join two tables
bc_silv <- plyr::rbind.fill(bc_2013, bc_2014) 
str(bc_silv) # 235 obs. of  13 variables

sqldf("drop table if exists sudoang.bc_silv")
sqldf("create table sudoang.bc_silv as select * from bc_silv")


#### BASQUE COUNTRY (sent by Esti Diaz, AZTI, data from URA) ---
#### GVanguila table  (station and operation data) -------------
#### datos_biometricos table (fish data) -----------------------
################################################################

# STATION
bc_station_bis <- read_excel("C://workspace//EDAdata//sudoang//GVanguila.xlsx", sheet=4, skip=0)

bc_station_bis <- killfactor(bc_station_bis)
str(bc_station_bis) # 132 obs. of  13 variables

colnames(bc_station_bis)[1] <- "sta_id"
colnames(bc_station_bis)[5] <- "sta_basin"
colnames(bc_station_bis)[6] <- "sta_x"
colnames(bc_station_bis)[7] <- "sta_y"
colnames(bc_station_bis)[13] <- "sta_river"
bc_station_bis <- as.data.frame(bc_station_bis[, c("sta_id", "sta_basin", "sta_x", "sta_y", "sta_river")]) # 132 obs. of  5 variables

# Remove rows where coordinates are null
bc_station_bis <- bc_station_bis[complete.cases(bc_station_bis$sta_x), ]  # 128 obs. of  5 variables

# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
bc_station_bis$sta_x <- as.numeric(bc_station_bis$sta_x)
bc_station_bis$sta_y <- as.numeric(bc_station_bis$sta_y)
bc_station_bis <- st_as_sf(bc_station_bis, coords = c("sta_x", "sta_y"), crs = 25830)
bc_station_bis <- st_transform(x = bc_station_bis, crs = 3035)

bc_station_bis <- bc_station_bis%>%
		mutate(id0 = seq(180, 307, by=1))%>%
		mutate(id=paste0("BAS_",id0))
str(bc_station_bis) ## 128 obs. of  6 variables

st_write(bc_station_bis, dsn = con, layer = "bc_station_bis", overwrite = TRUE, append = FALSE)

# OPERATION
bc_ope_bis <- read_excel("C://workspace//EDAdata//sudoang//GVanguila.xlsx", sheet=1, skip=0)
bc_ope_bis<-killfactor(bc_ope_bis)

str(bc_ope_bis) # 324 obs. of  26 variables

colnames(bc_ope_bis)[1] <- "op_dat"
bc_ope_bis$op_dat <- as.Date(bc_ope_bis$op_dat, "%d-%m-%Y")
colnames(bc_ope_bis)[3] <- "op_sta_id"
colnames(bc_ope_bis)[4] <- "op_id"
colnames(bc_ope_bis)[9] <- "op_surface_m2"
colnames(bc_ope_bis)[12] <- "estimation_method"
colnames(bc_ope_bis)[13] <- "fishing_objective"
colnames(bc_ope_bis)[14] <- "nb_pass"
colnames(bc_ope_bis)[16] <- "op_dens_nha"
colnames(bc_ope_bis)[17] <- "op_nb_eels"
colnames(bc_ope_bis)[18] <- "op_p1"
colnames(bc_ope_bis)[19] <- "op_p2"
colnames(bc_ope_bis)[20] <- "op_p3"

bc_ope_bis <- as.data.frame(bc_ope_bis[, c("op_dat", "op_sta_id", "op_id", "op_surface_m2", "estimation_method", "fishing_objective", 
						"nb_pass", "op_dens_nha", "op_nb_eels", "op_p1", "op_p2", "op_p3")]) # 324 obs. of  12 variables

sqldf("drop table if exists sudoang.bc_ope_bis")
sqldf("create table sudoang.bc_ope_bis as select * from bc_ope_bis")

# FISH
bc_fish_bis <- read_excel("C://workspace//EDAdata//sudoang//datos_biometricos.xlsx", sheet=4, skip=0)
bc_fish_bis <- killfactor(bc_fish_bis)

str(bc_fish_bis) # 3790 obs. of  10 variables

bc_fish_bis$ang_dat <- as.Date(bc_fish_bis$ang_dat, "%d-%m-%Y")
bc_fish_bis$ang_length_cm <- as.numeric(gsub(",",".",bc_fish_bis$ang_length_cm))

sqldf("drop table if exists sudoang.bc_fish")
sqldf("create table sudoang.bc_fish_bis as select * from bc_fish_bis")


#### NAVARRA (sent by Josu I�aki Elso Huarte, Gestion Ambiental de Navarra) ------
#### tabla_pesca_electrica_SUDOANG_E.1.1_Navarra table ---------------------------
##################################################################################

# STATION
navarra_station <- read_excel("C://workspace//EDAdata//sudoang//tabla_pesca_electrica_SUDOANG_E.1.1_Navarra.xlsx", sheet=1, skip=0)
navarra_station <- killfactor(navarra_station)
str(navarra_station) # 12 obs. of  8 variables

# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
navarra_station <- st_as_sf(navarra_station, coords = c("sta_X", "sta_Y"), crs = 4326)
navarra_station <- st_transform(x = navarra_station, crs = 3035)

navarra_station <- navarra_station%>%
		mutate(id0 = 1:n())%>%
		mutate(id=paste0("NAV_",id0))
str(navarra_station) ## 12 obs. of  9 variables

st_write(navarra_station, dsn = con, layer = "navarra_station", overwrite = TRUE, append = FALSE)

# OPERATION
navarra_ope <- read_excel("C://workspace//EDAdata//sudoang//tabla_pesca_electrica_SUDOANG_E.1.1_Navarra.xlsx", sheet=2, skip=0)
navarra_ope$op_dat <- as.Date(navarra_ope$op_dat)
navarra_ope<-killfactor(navarra_ope)
str(navarra_ope) # 885 obs. of  16 variables

sqldf("drop table if exists sudoang.navarra_ope")
sqldf("create table sudoang.navarra_ope as select * from navarra_ope")

# FISH
navarra_fish <- read_excel("C://workspace//EDAdata//sudoang//tabla_pesca_electrica_SUDOANG_E.1.1_Navarra.xlsx", sheet=3, skip=0)
navarra_fish <- killfactor(navarra_fish)
str(navarra_fish) # 12830 obs. of  12 variables

sqldf("drop table if exists sudoang.navarra_fish")
sqldf("create table sudoang.navarra_fish as select * from navarra_fish")


#### ANDALUCIA (sent by Ramon, UCO) ------------------------------------------------------------------
#### CORREGIDA-guadalquivir_capturas_anguila_pesca_electrica_cursos_bajo_presa_alcala_2012 table -----
#######################################################################################################

# OPERATION
# andalucia_sta_ope1: 2012
andalucia_sta_ope1 <- read_excel("C://workspace//EDAdata//sudoang//CORREGIDA-guadalquivir capturas anguila pesca electrica cursos bajo presa alcala 2012.xls", sheet=1, skip=0)
andalucia_sta_ope1 <- killfactor(andalucia_sta_ope1)
str(andalucia_sta_ope1) # 62 obs. of  52 variables
colnames(andalucia_sta_ope1)[1] <- "sta_id"
colnames(andalucia_sta_ope1)[2] <- "utm_x"
colnames(andalucia_sta_ope1)[3] <- "utm_y"
colnames(andalucia_sta_ope1)[4] <- "riverbed"
colnames(andalucia_sta_ope1)[5] <- "meter_fished"
colnames(andalucia_sta_ope1)[6] <- "surface_m2"
colnames(andalucia_sta_ope1)[7] <- "op_dat"
#colnames(andalucia_sta_ope)[9] <- "unsampled"
#colnames(andalucia_sta_ope)[10] <- "fish_sampled"
#colnames(andalucia_sta_ope)[13] <- "fish_time_min"
colnames(andalucia_sta_ope1)[14] <- "nb_eels"
#colnames(andalucia_sta_ope)[50] <- "comments"
colnames(andalucia_sta_ope1)[51] <- "eel_abundance_cpue"
#colnames(andalucia_sta_ope)[52] <- "eel_biomass_bpue"

andalucia_sta_ope1$op_dat <- as.Date(andalucia_sta_ope1$op_dat)
andalucia_sta_ope1 <- as.data.frame(andalucia_sta_ope1[1:62, c("sta_id", "utm_x", "utm_y", "riverbed", "meter_fished", "surface_m2", 
				"op_dat","nb_eels", "eel_abundance_cpue")]) # 62 obs. of  9 variables

# andalucia_sta_ope2: 2005-2009
andalucia_sta_ope2 <- read_excel("C://workspace//EDAdata//sudoang//CORREGIDA-guadalquivir capturas anguila pesca electrica cursos bajo presa alcala 2012.xls", sheet=3, skip=0)
andalucia_sta_ope2 <- killfactor(andalucia_sta_ope2)
str(andalucia_sta_ope2) # 67 obs. of  9 variables
colnames(andalucia_sta_ope2)[1] <- "sta_id"
colnames(andalucia_sta_ope2)[2] <- "op_dat"
colnames(andalucia_sta_ope2)[3] <- "riverbed"
colnames(andalucia_sta_ope2)[4] <- "meter_fished"
colnames(andalucia_sta_ope2)[5] <- "surface_m2"
colnames(andalucia_sta_ope2)[6] <- "nb_eels"
colnames(andalucia_sta_ope2)[7] <- "eel_abundance_cpue"
andalucia_sta_ope2[,"utm_x"] <- NA
andalucia_sta_ope2[,"utm_y"] <- NA

andalucia_sta_ope2$op_dat <- as.Date(andalucia_sta_ope2$op_dat)
andalucia_sta_ope2 <- as.data.frame(andalucia_sta_ope2[, c("sta_id", "utm_x", "utm_y", "riverbed", "meter_fished", "surface_m2", 
				"op_dat","nb_eels", "eel_abundance_cpue")]) # 47 obs. of  9 variables

# andalucia_sta_ope2 doesn't have the coordinates but the stations match with andalucia_sta_ope1
andalucia_sta_ope2$utm_x <- andalucia_sta_ope1$utm_x[match(andalucia_sta_ope2$sta_id, andalucia_sta_ope1$sta_id)]
andalucia_sta_ope2$utm_y <- andalucia_sta_ope1$utm_y[match(andalucia_sta_ope2$sta_id, andalucia_sta_ope1$sta_id)]

andalucia_sta_ope2 <- andalucia_sta_ope2[-24,]	# andalucia_sta_ope2$sta_id != "1.29.30"

andalucia_sta_ope <- rbind(andalucia_sta_ope1, andalucia_sta_ope2)
str(andalucia_sta_ope) # 108 obs. of  9 variables

# There are 15 stations in 2012 that the surface isn't indicated, we tried to match with the second table, 
andalucia_sta_ope2$surface_m2[match(andalucia_sta_ope1$sta_id, andalucia_sta_ope2$sta_id)]
# but these stations are missing in the second table. So, remove them
andalucia_ope <- andalucia_sta_ope[complete.cases(andalucia_sta_ope$surface_m2), ]  # 93 obs. of  9 variables

# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
andalucia_ope <- st_as_sf(andalucia_ope, coords = c("utm_x", "utm_y"), crs = 25830)
andalucia_ope <- st_transform(x = andalucia_ope, crs = 3035)

st_write(andalucia_ope, dsn = con, layer = "andalucia_ope", overwrite = TRUE, append = FALSE)

# STATION
andalucia_station <-  andalucia_sta_ope[,c("sta_id", "utm_x", "utm_y", "riverbed", "meter_fished", "surface_m2")]
str(andalucia_station) # 93 obs. of  6 variables
andalucia_station <- distinct(andalucia_station, sta_id, .keep_all= TRUE) # 47 obs. of  6 variables

# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
andalucia_station <- st_as_sf(andalucia_station, coords = c("utm_x", "utm_y"), crs = 25830)
andalucia_station <- st_transform(x = andalucia_station, crs = 3035)

andalucia_station <- andalucia_station%>%
		mutate(id0 = 1:n())%>%
		mutate(id=paste0("AND_",id0))
str(andalucia_station) ## 47 obs. of  7 variables

st_write(andalucia_station, dsn = con, layer = "andalucia_station", overwrite = TRUE, append = FALSE)

# FISH
andalucia_fish <- read_excel("C://workspace//EDAdata//sudoang//CORREGIDA-guadalquivir capturas anguila pesca electrica cursos bajo presa alcala 2012.xls", sheet=2, skip=0)
andalucia_fish <- killfactor(andalucia_fish)
str(andalucia_fish) # 34 obs. of  6 variables

colnames(andalucia_fish)[1] <- "fish_sta_id"
colnames(andalucia_fish)[2] <- "fish_op_dat"
andalucia_fish$fish_op_dat <- as.Date(andalucia_fish$fish_op_dat)
colnames(andalucia_fish)[3] <- "utm_x"
colnames(andalucia_fish)[4] <- "utm_y"
colnames(andalucia_fish)[5] <- "length_mm"
colnames(andalucia_fish)[6] <- "weigth_g"
andalucia_fish$weigth_g <- as.numeric(round(andalucia_fish$weigth_g, 3))
andalucia_fish <- as.data.frame(andalucia_fish[1:31,]) # 31 obs. of  6 variables

sqldf("drop table if exists sudoang.andalucia_fish")
sqldf("create table sudoang.andalucia_fish as select * from andalucia_fish")


#### Electrofishingeels_MinhoRiver_sampling prior to SUDOANG Modelo_CIIMAR table (sent by Ana Moura) ---------------
#### MINHO river ---------------------------------------------------------------------------------------------------
####################################################################################################################
# STATION
minho_station <- read_excel("C://workspace//EDAdata//sudoang//Electrofishingeels_MinhoRiver_sampling prior to SUDOANG Modelo_CIIMAR.xlsx", sheet=1, skip=0)
minho_station <- killfactor(minho_station)
str(minho_station) # 29 obs. of  8 variables

# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
minho_station <- st_as_sf(minho_station, coords = c("sta_X", "sta_Y"), crs = 4326)
minho_station <- st_transform(x = minho_station, crs = 3035)

minho_station <- minho_station%>%
		mutate(id0 = 1:n())%>%
		mutate(id=paste0("NAV_",id0))
str(minho_station) ## 29 obs. of  9 variables

st_write(minho_station, dsn = con, layer = "minho_station", overwrite = TRUE, append = FALSE)

# OPERATION
minho_ope <- read_excel("C://workspace//EDAdata//sudoang//Electrofishingeels_MinhoRiver_sampling prior to SUDOANG Modelo_CIIMAR.xlsx", sheet=2, skip=0)
minho_ope$op_dat <- as.Date(minho_ope$op_dat)
minho_ope<-killfactor(minho_ope)
str(minho_ope) # 89 obs. of  16 variables

sqldf("drop table if exists sudoang.minho_ope")
sqldf("create table sudoang.minho_ope as select * from minho_ope")

# FISH
minho_fish <- read_excel("C://workspace//EDAdata//sudoang//Electrofishingeels_MinhoRiver_sampling prior to SUDOANG Modelo_CIIMAR.xlsx", sheet=3, skip=0)
minho_fish <- killfactor(minho_fish)
str(minho_fish) # 2010 obs. of  12 variables

sqldf("drop table if exists sudoang.minho_fish")
sqldf("create table sudoang.minho_fish as select * from minho_fish")


#### Belen_pesca_electrica_SUDOANG_E.1.1 table: MITECO spanish gouvernment (sent by Belen Mu�oz) ----------------
#### Belen_Puntos_pesca_identificados_los_de_anguila table: MITECO spanish gouvernment (sent by Belen Mu�oz) ----
######################################################################################################################

# STATION
sp_location <- read_excel("C://workspace//EDAdata//sudoang//Belen_pesca_electrica_SUDOANG_E.1.1_v3.xlsx", sheet=1, skip=0)
sp_location <- killfactor(sp_location)
str(sp_location) # 251 obs. of  8 variables

spain_sta<- st_as_sf(sp_location, coords = c("sta_X", "sta_Y"), crs = 4258)
spain_sta <- st_transform(x = spain_sta, crs = 3035)
# sqldf("create table sudoang.sp_location as select * from sp_location")

# There is another table with the operations of other species than eels:
spain_sta_zeros <- read_excel("C://workspace//EDAdata//sudoang//Belen_Puntos_pesca_identificados_los_de_anguila.xlsx", sheet=1, skip=0)
spain_sta_zeros <- killfactor(spain_sta_zeros)
str(spain_sta_zeros) # 614 obs. of  11 variables

colnames(spain_sta_zeros)[2] <- "sta_id"
colnames(spain_sta_zeros)[3] <- "sta_cod"
colnames(spain_sta_zeros)[4] <- "sta_X"
colnames(spain_sta_zeros)[5] <- "sta_Y"
colnames(spain_sta_zeros)[9] <- "sta_lib"
spain_sta_zeros$sta_source <- NA
spain_sta_zeros$sta_layername <- NA
spain_sta_zeros$SRID <- NA
spain_sta_zeros <- spain_sta_zeros[, c("sta_id", "sta_source", "sta_layername", "sta_cod", "sta_lib", 
				"sta_X", "sta_Y", "SRID")] # 614 obs. of  8 variables

spain_sta_zeros<- st_as_sf(spain_sta_zeros, coords = c("sta_X", "sta_Y"), crs = 25830)
spain_sta_zeros <- st_transform(x = spain_sta_zeros, crs = 3035)

# Join two tables and removes duplicated stations
spain_station <- plyr::rbind.fill(spain_sta, spain_sta_zeros) 
str(spain_station) # 865 obs. of  7 variables
spain_station <- spain_station[!duplicated(spain_station$sta_id), ] # 717 obs. of  7 variables

spain_station <- spain_station%>%
		mutate(sta_id = 1:n())%>%
		mutate(id=paste0("SPA_",sta_id))
str(spain_station) ## 717 obs. of  8 variables

st_write(spain_station, dsn = con, layer = "spain_station", overwrite = TRUE, append = FALSE)

# OPERATION
spain_ope <- read_excel("C://workspace//EDAdata//sudoang//Belen_pesca_electrica_SUDOANG_E.1.1_v3.xlsx", sheet=2, skip=0)
spain_ope$op_dat <- as.Date(spain_ope$op_dat)
spain_ope<-killfactor(spain_ope)
spain_ope$sta_cod <- NA
colnames(spain_ope)[16] <- "op_surface"
str(spain_ope) # 300 obs. of  17 variables

# There is another table with the operations of other species than eels:
spain_ope_zeros <- read_excel("C://workspace//EDAdata//sudoang//Belen_Puntos_pesca_identificados_los_de_anguila.xlsx", sheet=2, skip=0)
spain_ope_zeros <- killfactor(spain_ope_zeros)
str(spain_ope_zeros) # 1064 obs. of  11 variables

colnames(spain_ope_zeros)[2] <- "op_sta_id"
colnames(spain_ope_zeros)[3] <- "sta_cod"
colnames(spain_ope_zeros)[4] <- "op_dat"
colnames(spain_ope_zeros)[5] <- "op_eel"
spain_ope_zeros$op_dat <- as.Date(spain_ope_zeros$op_dat)

spain_ope_zeros <- subset(spain_ope_zeros, is.na(op_eel), select = c(op_sta_id,sta_cod,op_dat,op_eel))
str(spain_ope_zeros) # 916 obs. of  4 variables

spain_ope_zeros$op_id <- NA
spain_ope_zeros$op_cod <- NA
spain_ope_zeros$op_typ <- NA
spain_ope_zeros$op_length <- 0
spain_ope_zeros$op_width <- 0
spain_ope_zeros$op_nbpass <- 1
spain_ope_zeros$op_p1 <- 0
spain_ope_zeros$op_p2 <- NA
spain_ope_zeros$op_p3 <- NA
spain_ope_zeros$op_p4 <- NA
spain_ope_zeros$op_p5 <- NA
spain_ope_zeros$op_dens <- NA
spain_ope_zeros$op_nbeel <- 0
spain_ope_zeros$op_surface <- 0

spain_ope_zeros <- spain_ope_zeros[, c("op_id", "op_cod", "op_sta_id", "op_dat", "op_typ", "op_length", "op_width",
				"op_nbpass", "op_p1", "op_p2", "op_p3", "op_p4", "op_p5", "op_dens", "op_nbeel", "op_surface", "sta_cod")] 
# 916 obs. of  17 variables

# Join two tables and removes duplicated stations
spain_ope <- plyr::rbind.fill(spain_ope, spain_ope_zeros) 
str(spain_ope) # 1216 obs. of  17 variables
#spain_ope <- spain_ope[!duplicated(spain_ope$op_sta_id,spain_ope$op_dat), ] # 717 obs. of  7 variables

sqldf("drop table if exists sudoang.spain_ope")
sqldf("create table sudoang.spain_ope as select * from spain_ope")

# FISH
spain_fish <- read_excel("C://workspace//EDAdata//sudoang//Belen_pesca_electrica_SUDOANG_E.1.1.xlsx", sheet=3, skip=0)
spain_fish <- killfactor(spain_fish)
str(spain_fish) # 3488 obs. of  12 variables

sqldf("drop table if exists sudoang.spain_fish")
sqldf("create table sudoang.spain_fish as select * from spain_fish")


#### BASE_PESCAS_desde_2014 table: Vaersa Generalitat Valenciana (sent by Nacho Ferrando Belloch)------------
#### BASE_PESCAS_hasta_2013 table: Vaersa Generalitat Valenciana (sent by Nacho Ferrando Belloch)------------
#############################################################################################################

# download the shp of grid
grid= rgdal::readOGR(str_c(datawd,"/dataEDAccm/shape/Malla10x10_Ter_p.shp"))
dat <- grid@data

str_c(datawd,"dataEDAccm/shape")
subdat <- dat[,c("XCENTROIDE","YCENTROIDE","UTMCODE")]
colnames(subdat) <- c("X_3042","y_3042","UTM")

valencia_pre_2013 <- gdata::read.xls("C://workspace//EDAdata//sudoang//BASE PESCAS_hasta 2013.xlsx", sheet="Muestreos hasta 2013")
valencia_pre_2013<-killfactor(valencia_pre_2013)
colnames(valencia_pre_2013) <- stringi::stri_trans_general(colnames(valencia_pre_2013),"ASCII-Latin")

valencia_pre_2013 <- dplyr::left_join(valencia_pre_2013, subdat, by="UTM")

center <- SpatialPointsDataFrame(coords=gCentroid(grid, byid=TRUE),  data=grid@data, match.ID=TRUE)
plot(grid)
points(center)
proj4string(center) <- CRS("+init=epsg:3042")
print(summary(center))
center<- spTransform(center, CRS("+init=epsg:25830"))

writeOGR(obj=center, dsn=str_c(datawd,"/dataEDAccm/shape/Malla10x10_Ter_p_center_25830.shp"), layer="projected_square_center", driver="ESRI Shapefile") 

# these data are not projected well enough, we will ignore them

# USE ONLY DATA WITH THE RIGHT PROJECTION
# STATION & OPERATION

## AFTER 2014
valencia_2014 <- read_excel("C://workspace//EDAdata//sudoang//BASE PESCAS _desde2014.xlsx", sheet=1, skip=0)
str(valencia_2014) # 1076 obs. of  94 variables

colnames(valencia_2014)[1] <- "op_sta_id"
colnames(valencia_2014)[2] <- "op_dat"
colnames(valencia_2014)[4] <- "observer"
colnames(valencia_2014)[5] <- "place_name"
colnames(valencia_2014)[6] <- "water_body"
colnames(valencia_2014)[7] <- "basin"
colnames(valencia_2014)[8] <- "town"
colnames(valencia_2014)[9] <- "province"
colnames(valencia_2014)[14] <- "length"
colnames(valencia_2014)[15] <- "nb_tot_species"
colnames(valencia_2014)[21] <- "nb_eels"
colnames(valencia_2014)[71] <- "coord_start_x"
colnames(valencia_2014)[72] <- "coord_start_y"
colnames(valencia_2014)[73] <- "coord_start_z"
colnames(valencia_2014)[74] <- "coord_end_x"
colnames(valencia_2014)[75] <- "coord_end_y"
colnames(valencia_2014)[76] <- "coord_end_z"
colnames(valencia_2014)[77] <- "mean_width_m"
colnames(valencia_2014)[88] <- "comments"

valencia_2014 <- valencia_2014[, c("op_sta_id", "op_dat", "observer", "place_name", "water_body", "basin", "town", "province", "length", 
				"nb_tot_species","nb_eels", "coord_start_x", "coord_start_y", "coord_start_z", "coord_end_x", "coord_end_y",
				"coord_end_z", "mean_width_m","comments")] # 1076 obs. of  18 variables

valencia_2014 <- valencia_2014[!is.na(valencia_2014$coord_start_x), ]

valencia_2014$op_dat <- as.Date(valencia_2014$op_dat)

# The length is in text with measurement inside the row
valencia_2014["length"] <- as.numeric(gsub(" MTS","",valencia_2014$length))

# The mean width is in text, convert to numeric and take one value:
#sapply(strsplit(gsub(" MTS","",c("10-12 MTS", "1-2 MTS", "12-15 MTS", "15-17 MTS", "2-3 MTS", "2-4 MTS", "3-4 MTS", "3-5 MTS", "4-5 MTS",
#								"4-5MTS", "4-6 MTS", "5-6 MTS", "5-7 MTS", "6-10 MTS", "6-8 MTS", "7-6 MTS","7-6MTS", "7-8 MTS",
#								"7-9 MTS", "8-10 MTS", "3.5 MTS")),"-"),function(X)mean(as.numeric(X)))
valencia_2014$mean_width_m <- gsub(",",".",valencia_2014$mean_width_m)
valencia_2014$mean_width_m <-as.numeric(sapply(strsplit(gsub(" MTS","",valencia_2014$mean_width_m),"-"),function(X)mean(as.numeric(X))))

summary(valencia_2014) # There are 17NAs in length, and 14NAs in width, remove them!
valencia_2014 <- valencia_2014[!is.na(valencia_2014$length), ]
valencia_2014 <- valencia_2014[!is.na(valencia_2014$mean_width_m), ]

str(valencia_2014) # 158 obs. of  19 variables

## BEFORE 2014
# valencia_2013 <- read_excel("C://workspace//EDAdata//sudoang//BASE PESCAS_hasta 2013.xlsx", sheet=1, skip=0) # coordinates as logical
path <- "C://workspace//EDAdata//sudoang//BASE PESCAS_hasta 2013.csv"
valencia_2013 <- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)
str(valencia_2013) # 1997 obs. of  90 variables

colnames(valencia_2013)[1] <- "op_sta_id"
colnames(valencia_2013)[2] <- "op_dat"
colnames(valencia_2013)[4] <- "observer"
colnames(valencia_2013)[5] <- "place_name"
colnames(valencia_2013)[6] <- "water_body"
colnames(valencia_2013)[7] <- "basin"
colnames(valencia_2013)[8] <- "town"
colnames(valencia_2013)[9] <- "province"
colnames(valencia_2013)[12] <- "length"
colnames(valencia_2013)[13] <- "nb_tot_species"
colnames(valencia_2013)[19] <- "nb_eels"
colnames(valencia_2013)[66] <- "coord_start_x"
colnames(valencia_2013)[67] <- "coord_start_y"
colnames(valencia_2013)[68] <- "coord_start_z"
colnames(valencia_2013)[69] <- "coord_end_x"
colnames(valencia_2013)[70] <- "coord_end_y"
colnames(valencia_2013)[71] <- "coord_end_z"
colnames(valencia_2013)[72] <- "mean_width_m"
colnames(valencia_2013)[83] <- "comments"

valencia_2013 <- valencia_2013[, c("op_sta_id", "op_dat", "observer", "place_name", "water_body", "basin", "town", "province", "length", 
				"nb_tot_species","nb_eels", "coord_start_x", "coord_start_y", "coord_start_z", "coord_end_x", "coord_end_y",
				"coord_end_z", "mean_width_m","comments")] # 1997 obs. of  19 variables

valencia_2013 <- valencia_2013[!is.na(valencia_2013$coord_start_x), ] # 154 obs. of  19 variables


valencia_2013$op_dat <- as.Date(valencia_2013$op_dat, "%d/%m/%Y")

# The length is in text with measurement inside the row
valencia_2013["length"] <- as.numeric(gsub(" metros","",valencia_2013$length))

# The mean width is in text, convert to numeric and take one value:
valencia_2013$mean_width_m <- gsub(",",".",valencia_2013$mean_width_m)
valencia_2013$mean_width_m <-as.numeric(sapply(strsplit(gsub(" MTS","",valencia_2013$mean_width_m),"-"),function(X)mean(as.numeric(X))))

summary(valencia_2013) # There are 152NAs in length, and 28NAs in width, remove them!
valencia_2013 <- valencia_2013[!is.na(valencia_2013$length), ]
valencia_2013 <- valencia_2013[!is.na(valencia_2013$mean_width_m), ]

str(valencia_2013) # 39 obs. of  19 variables

## MERGING ALL THE DATA
valencia <- rbind(valencia_2014, valencia_2013)
valencia <- valencia[!duplicated(valencia$op_sta_id), ] # 197 obs. of  19 variables

# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
valencia_25830 <- valencia[valencia$coord_start_x > 300000,]
valencia_25831 <- valencia[valencia$coord_start_x < 300000,]

valencia_25830 <- st_as_sf(valencia_25830, coords = c("coord_start_x", "coord_start_y"), crs = 25830)
valencia_25830 <- st_transform(x = valencia_25830, crs = 3035)

valencia_25831 <- st_as_sf(valencia_25831, coords = c("coord_start_x", "coord_start_y"), crs = 25831)
valencia_25831 <- st_transform(x = valencia_25831, crs = 3035)

valencia_sf <- rbind(valencia_25830, valencia_25831) # 197 obs. of  18 variables

valencia_sta_ope <- valencia_sf%>%
		mutate(sta_id = 1:n())%>%
		mutate(id=paste0("VAL_",sta_id))
str(valencia_sta_ope) ## 197 obs. of 20 variables

st_write(valencia_sta_ope, dsn = con, layer = "valencia_sta_ope", overwrite = TRUE, append = FALSE)

library(RPostgreSQL)
basin <- st_read(dsn= str_c("PG:dbname='eda2.3' host='localhost' port='5432' user='postgres' password='",passwordlocal,"'"), layer="spain.wise_rbd_f1v3")
plot(basin["name"])


# FISH
## AFTER 2014
val_2014_fish <- read_excel("C://workspace//EDAdata//sudoang//BASE PESCAS _desde2014.xlsx", sheet=2, skip=0)
str(val_2014_fish) # 32931 obs. of  14 variables

colnames(val_2014_fish)[1] <- "ang_sta_id"
colnames(val_2014_fish)[2] <- "ang_id"
colnames(val_2014_fish)[3] <- "specie"
colnames(val_2014_fish)[4] <- "fl"
colnames(val_2014_fish)[5] <- "tl"
colnames(val_2014_fish)[6] <- "weight"
colnames(val_2014_fish)[7] <- "scale"
colnames(val_2014_fish)[10] <- "comments"
colnames(val_2014_fish)[11] <- "pect_fin"
colnames(val_2014_fish)[12] <- "diam_vert"
colnames(val_2014_fish)[13] <- "diam_horiz"
colnames(val_2014_fish)[14] <- "p_m"

valencia_2014_end <- st_as_sf(valencia_2014, coords = c("coord_end_x", "coord_end_y"), crs = 25829)
valencia_2014_end <- st_transform(x = valencia_2014_end, crs = 3035)

valencia_2014 <- st_as_sf(valencia_2014, coords = c("coord_end_x", "coord_end_y"), crs = 25829)
plot(st_geometry(basin))
plot(st_geometry(valencia_2014),add=TRUE)
valencia_2014_end <- st_transform(x = valencia_2014_end, crs = 3035)

val_2014_fish <- val_2014_fish[, c("ang_sta_id", "ang_id", "specie", "fl", "tl", "weight", "scale", "comments", "pect_fin", 
				"diam_vert", "diam_horiz", "p_m")] # 32931 obs. of  12 variables

val_2014_fish <- val_2014_fish[val_2014_fish$specie == "ANG",] # 3121 obs. of  12 variables

## BEFORE 2014
path <- "C://workspace//EDAdata//sudoang//BASE PESCAS_hasta 2013_fish.csv"
val_2013_fish <- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)
str(val_2013_fish) # 17675 obs. of  15 variables

colnames(val_2013_fish)[1] <- "ang_sta_id"
colnames(val_2013_fish)[2] <- "ang_id"
colnames(val_2013_fish)[3] <- "specie"
colnames(val_2013_fish)[4] <- "fl"
colnames(val_2013_fish)[5] <- "tl"
colnames(val_2013_fish)[6] <- "weight"
colnames(val_2013_fish)[7] <- "scale"
colnames(val_2013_fish)[10] <- "comments"
colnames(val_2013_fish)[11] <- "pect_fin"
colnames(val_2013_fish)[12] <- "diam_vert"
colnames(val_2013_fish)[13] <- "diam_horiz"
colnames(val_2013_fish)[14] <- "p_m"

val_2013_fish <- val_2013_fish[, c("ang_sta_id", "ang_id", "specie", "fl", "tl", "weight", "scale", "comments", "pect_fin", 
				"diam_vert", "diam_horiz", "p_m")] # 17675 obs. of  12 variables

val_2013_fish <- val_2013_fish[val_2013_fish$specie == "ANG",] # 1063 obs. of  12 variables

## MERGING ALL THE DATA
valencia_fish <- rbind(val_2014_fish, val_2013_fish)
str(valencia_fish) # 4184 obs. of  12 variables

sqldf("drop table if exists sudoang.valencia_fish")
sqldf("create table sudoang.valencia_fish as select * from valencia_fish")


## SILVERING: check if the table is dupluicated
path <- "C://workspace//EDAdata//sudoang//PlateamientoValencia.csv"
val_silv <- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)

colnames(val_silv)[1] <- "ang_sta_id" 		# convert into numeric

colnames(val_silv)[2] <- "ang_id" 			# numeric
colnames(val_silv)[3] <- "tl" 				# numeric
colnames(val_silv)[4] <- "weight" 			# numeric
colnames(val_silv)[5] <- "pect_fin" 		# numeric
colnames(val_silv)[7] <- "diam_vert"		# numeric
colnames(val_silv)[8] <- "diam_horiz"		# numeric
colnames(val_silv)[9] <- "p_m" 				# text

val_silv$scale <- NA						# convert into text
val_silv$scale <- as.character(val_silv$scale)
val_silv$comments <- NA						# convert into text
val_silv$comments <- as.character(val_silv$comments)
val_silv$specie <- NA						# convert into text
val_silv$specie <- as.character(val_silv$specie)
val_silv$fl <- NA							# convert into numeric
val_silv$fl <- as.numeric(val_silv$fl)

val_silv <- val_silv[, c("ang_sta_id", "ang_id", "specie", "fl", "tl", "weight", "scale", "comments", "pect_fin", 
				"diam_vert", "diam_horiz", "p_m")]
str(val_silv) # 331 obs. of  12 variables

# Join two tables and removes duplicated fish
val_fish_dup <- plyr::rbind.fill(valencia_fish, val_silv) 
str(val_fish_dup) # 4515 obs. of  12 variables
val_fish_dup <- val_fish_dup[!duplicated(val_fish_dup$ang_sta_id, val_fish_dup$ang_id), ] # 286 obs. of  7 variables
## These data won't be inserted into dbeel

################################################################
# UPDATED DATA TO INSERT IN POSTGRESQL
# PILOT BASINS
################################################################

#### Tables are merged before being imported

### Path for each basin
setwd("C://workspace//EDAdata//sudoang")

### STATIONS
nivelle_station <- read_excel("Ecobiop_ sudoang_sampling_data_final_jan_Feb2019_TP.xlsx", sheet=4, skip=0)
str(nivelle_station) # 8 variables
# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
nivelle_station <- st_as_sf(nivelle_station, coords = c("sta_y", "sta_x"), crs = 4326)
nivelle_station <- st_transform(x = nivelle_station, crs = 3035)

ter_station <- read_excel("Sudoang_Electrofishing_Girona_recodFinal.xlsx", sheet=4, skip=0) # sheet = 1 ope; 3 fish
str(ter_station) # 8 variables
# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
ter_station <- st_as_sf(ter_station, coords = c("sta_x", "sta_y"), crs = 32631)
ter_station <- st_transform(x = ter_station, crs = 3035)

ciimar_station <- read_excel("SUDOANG_electrofishing_sampling_ data_ciimar_TP.xlsx", sheet=4, skip=0)
str(ciimar_station) # 8 variables
# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
ciimar_station <- st_as_sf(ciimar_station, coords = c("sta_y", "sta_x"), crs = 4326)
ciimar_station <- st_transform(x = ciimar_station, crs = 3035)

fcul_station <- read_excel("sudoang_sampling_data_final_mondego_fculmare.xlsx", sheet=4, skip=0)
str(fcul_station) # 8 variables
# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
fcul_station <- st_as_sf(fcul_station, coords = c("sta_x", "sta_y"), crs = 4326)
fcul_station <- st_transform(x = fcul_station, crs = 3035)

oria_station <- read_excel("sudoang_sampling_data_final_feb2019_ORIA_TP.xlsx", sheet=5, skip=0)
str(oria_station) # 8 variables
# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
oria_station <- st_as_sf(oria_station, coords = c("sta_x", "sta_y"), crs = 25830)
oria_station <- st_transform(x = oria_station, crs = 3035)

guadiaro_station <- read_excel("sudoang_sampling_data_final_feb2019_UCO_Guadiaro_28-03-2019.xlsx", sheet=4, skip=0)
str(guadiaro_station) # 8 variables
# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
guadiaro_station <- st_as_sf(guadiaro_station, coords = c("sta_y", "sta_x"), crs = 4326)
guadiaro_station <- st_transform(x = guadiaro_station, crs = 3035)

bages_station <- read_excel("sudoang_sampling_data_Bages Sigean150319_TP.xlsx", sheet=4, skip=0)  # sheet = 4 station; 5 ope; 6 fish
str(bages_station) # 8 variables
# add aditional information:
bages_station$sta_source <- "upvd"
bages_station$sta_cod <- "BAG1"
bages_station$sta_lib <- "bages_sigean"
# change the degree symbol to a :
bages_station$sta_y <- gsub('[""]', '',bages_station$sta_y)
bages_station$sta_y <- gsub('[�]', ':', bages_station$sta_y)
bages_station$sta_y <- gsub("[']", ':', bages_station$sta_y)
bages_station$sta_y <- gsub('E', '', bages_station$sta_y) 
bages_station$sta_x <- gsub('[""]', '',bages_station$sta_x)
bages_station$sta_x <- gsub('[�]', ':', bages_station$sta_x)
bages_station$sta_x <- gsub("[']", ':', bages_station$sta_x)
bages_station$sta_x <- gsub('N', '', bages_station$sta_x) 
# convert from decimal minutes to decimal degrees
bages_station$sta_y <- dms2deg(bages_station$sta_y)
bages_station$sta_x <- dms2deg(bages_station$sta_x)
# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
bages_station <- st_as_sf(bages_station, coords = c("sta_y", "sta_x"), crs = 4326)
bages_station <- st_transform(x = bages_station, crs = 3035)

gt6_station <- rbind(nivelle_station, ter_station, ciimar_station, fcul_station, oria_station, guadiaro_station, bages_station)
gt6_station <- gt6_station%>%
		mutate(sta_id = 1:n())%>%
		mutate(id=paste0("GT6_",sta_id))
str(gt6_station) ## 277 rows

st_write(gt6_station, dsn = con, layer = "gt6_station", overwrite = TRUE, append = FALSE)

### OPERATIONS
pb_nivelle_ope <- read_excel("Ecobiop_ sudoang_sampling_data_final_jan_Feb2019_TP.xlsx", sheet=5, skip=0)
pb_nivelle_ope$op_dat <- as.Date(gsub("_", "-", pb_nivelle_ope$op_dat))
str(pb_nivelle_ope) # 10 obs. of  15 variables (Date, format: "2018-09-19")
pb_nivelle_ope$op_name <- NA
# The station ID's not right:
pb_nivelle_ope$op_sta_id[1:9] <- substring(pb_nivelle_ope$op_cod[pb_nivelle_ope$op_cod %in% c("dor_10001","tfo_20001","nvl_30001",
						"nvl_40001","nvl_50001","liz_60001","lur_70001","nvl_80001","nvl_90001")], 1, 5)
pb_nivelle_ope$op_sta_id[10] <- substring(pb_nivelle_ope$op_cod[pb_nivelle_ope$op_cod %in% c("ame_100001")], 1, 6)
		
ter_ope <- read_excel("Sudoang_Electrofishing_Girona_recodFinal.xlsx", sheet=1, skip=0) # sheet = 2 station; 1 ope; 3 fish
ter_ope$op_dat <- as.Date(ter_ope$op_dat)
str(ter_ope) # 16 obs. of  16 variables (Date, format: "2019-02-20") (4th position: Site name)
names(ter_ope)[names(ter_ope) == "Site name"] <- "op_name"
# The station ID's not right:
ter_ope$op_sta_id[1:9] <- str_remove(toupper(substring(ter_ope$op_cod[ter_ope$op_cod %in% c("ter_10001","ter_20001","ter_30001","ter_40001","ter_50001",
						"ter_60001","ter_70001","ter_80001","ter_90001")], 1, 5)), "_")
ter_ope$op_sta_id[10:12] <- str_remove(toupper(substring(ter_ope$op_cod[ter_ope$op_cod %in% c("ter_100001","ter_110001",
										"ter_120001")], 1, 6)), "_")
ter_ope$op_sta_id[13:16] <- paste0('TER', 13:16)


ciimar_ope <- read_excel("SUDOANG_electrofishing_sampling_ data_ciimar_TP.xlsx", sheet=5, skip=0)  # sheet = 4 station; 5 ope; 6 fish
ciimar_ope$op_dat <- as.Date(ciimar_ope$op_dat)
str(ciimar_ope) # 10 obs. of  15 variables (Date, format: "2018-10-02")
ciimar_ope$op_name <- NA
# The station ID's not right:
ciimar_ope$op_sta_id[1:9] <- substring(ciimar_ope$op_cod[ciimar_ope$op_cod %in% c("mou_10001","gon_20002",
										"ins_30003","gad_40004","ins_50005","mou_60006","laj_70007","min_80008","mou_90009")],1, 5)
ciimar_ope$op_sta_id[10] <- substring(ciimar_ope$op_cod[ciimar_ope$op_cod %in% c("gad_100010")], 1, 6)

fcul_ope <- read_excel("sudoang_sampling_data_final_mondego_fculmare.xlsx", sheet=5, skip=0)  # sheet = 4 station; 5 ope; 6 fish
fcul_ope$op_dat <- as.Date(fcul_ope$op_dat)
str(fcul_ope) # 15 obs. of  15 variables (Date, format: "2018-11-06")
fcul_ope$op_name <- NA
# The station ID's not right:
fcul_ope$op_sta_id <- substring(fcul_ope$op_cod, 1, 5)

oria_ope <- read_excel("sudoang_sampling_data_final_feb2019_ORIA_TP.xlsx", sheet=6, skip=0)  # sheet = 5 station; 6 ope; 7 fish
oria_ope$op_dat <- as.Date(oria_ope$op_dat)
str(oria_ope) # 25 obs. of  15 variables (Date, format: "2018-10-19")
oria_ope$op_name <- NA
# The station ID's not right:
oria_ope$op_sta_id <- paste0('ori_', oria_ope$op_sta_id)

guadiaro_ope <- read_excel("sudoang_sampling_data_final_feb2019_UCO_Guadiaro_28-03-2019.xlsx", sheet=5, skip=0) # sheet = 4 station; 5 ope; 6 fish
guadiaro_ope$op_dat <- as.Date(as.numeric(guadiaro_ope$op_dat), origin = "1899-12-30")
str(guadiaro_ope) # 22 obs. of  15 variables (Date, format: "2018-09-24")
guadiaro_ope$op_name <- NA
# The station ID's not right:
guadiaro_ope$op_sta_id <- paste0('GRO', guadiaro_ope$op_sta_id)

# NO OPERATIONS IN BAGES SIGEAN

gt6_ope <- plyr::rbind.fill(pb_nivelle_ope, ter_ope, ciimar_ope, fcul_ope, oria_ope, guadiaro_ope)
str(gt6_ope) # 98 obs. of  16 variables

sqldf("drop table if exists sudoang.gt6_ope")
sqldf("create table sudoang.gt6_ope as select * from gt6_ope")


### FISH
nivelle_fish <- read_excel("Ecobiop_ sudoang_sampling_data_final_jan_Feb2019_TP.xlsx", sheet=6, skip=0)
# ang_op_id matches with op_id in operation table (example 10001) 
# But we need to add also the op_cod of operation table because 
# 	when all the tables of pilot basins are joint by rows, these codes are duplicated (example 10001 and so on)
pb_nivelle_ope$id0 <- pb_nivelle_ope$op_id
nivelle_fish$id0 <- nivelle_fish$ang_op_id
nivelle_fish <- merge(x = nivelle_fish, y = pb_nivelle_ope[, c("id0", "op_cod", "op_sta_id")], by = "id0", all.x = TRUE)
str(nivelle_fish) # 426 obs. of 15 variables

ter_fish <- read_excel("Sudoang_Electrofishing_Girona_recodFinal.xlsx", sheet=3, skip=0) # sheet = 2 station; 1 ope; 3 fish
# ang_op_id matches with op_id in operation table (example 10001)
ter_ope$id0 <- ter_ope$op_id
ter_fish$id0 <- ter_fish$ang_op_id
ter_fish <- merge(x = ter_fish, y = ter_ope[, c("id0", "op_cod", "op_sta_id")], by = "id0", all.x = TRUE)
str(ter_fish) # 827 obs. of 15 variables

ciimar_fish <- read_excel("SUDOANG_electrofishing_sampling_ data_ciimar_TP.xlsx", sheet=6, skip=0)  # sheet = 4 station; 5 ope; 6 fish
# ang_op_id matches with op_id in operation table (example 10001)
ciimar_ope$id0 <- ciimar_ope$op_id
ciimar_fish$id0 <- ciimar_fish$ang_op_id
ciimar_fish <- merge(x = ciimar_fish, y = ciimar_ope[, c("id0", "op_cod", "op_sta_id")], by = "id0", all.x = TRUE)
str(ciimar_fish) # 211 obs. of 15 variables

fcul_fish <- read_excel("sudoang_sampling_data_final_mondego_fculmare.xlsx", sheet=6, skip=0)  # sheet = 4 station; 5 ope; 6 fish
# ng_op_id matches with op_id in operation table (example 10001)
fcul_ope$id0 <- fcul_ope$op_id
fcul_fish$id0 <- fcul_fish$ang_op_id
fcul_fish <- merge(x = fcul_fish, y = fcul_ope[, c("id0", "op_cod", "op_sta_id")], by = "id0", all.x = TRUE)
str(fcul_fish) # 603 obs. of 15 variables

oria_fish <- read_excel("sudoang_sampling_data_final_feb2019_ORIA_TP.xlsx", sheet=7, skip=0)  # sheet = 5 station; 6 ope; 7 fish
# ang_op_id matches with op_id in operation table (example 10001)
oria_ope$id0 <- oria_ope$op_id
oria_fish$id0 <- oria_fish$ang_op_id
oria_fish <- merge(x = oria_fish, y = oria_ope[, c("id0", "op_cod", "op_sta_id")], by = "id0", all.x = TRUE)
str(oria_fish) # 1980 obs. of 15 variables

guadiaro_fish <- read_excel("sudoang_sampling_data_final_feb2019_UCO_Guadiaro_28-03-2019.xlsx", sheet=6, skip=0) # sheet = 4 station; 5 ope; 6 fish
# ang_op_id matches with op_id in operation table (example 10001)
guadiaro_ope$id0 <- guadiaro_ope$op_id
guadiaro_fish$id0 <- guadiaro_fish$ang_op_id
guadiaro_fish <- merge(x = guadiaro_fish, y = guadiaro_ope[, c("id0", "op_cod", "op_sta_id")], by = "id0", all.x = TRUE)
str(guadiaro_fish) # 419 obs. of 15 variables

gt6_fish <- plyr::rbind.fill(nivelle_fish, ter_fish, ciimar_fish, fcul_fish, oria_fish, guadiaro_fish)
gt6_fish$id0 <- NULL
gt6_fish$ang_pds[gt6_fish$ang_pds == "?" ] <- NA
gt6_fish$ang_op_id <- as.numeric(gt6_fish$ang_op_id)
gt6_fish$ang_samplnb <- as.numeric(gt6_fish$ang_samplnb)
gt6_fish$ang_pds <- as.numeric(gt6_fish$ang_pds)
gt6_fish$ang_pect <- as.numeric(gt6_fish$ang_pect)
gt6_fish$ang_eye_diam_vert <- as.numeric(gt6_fish$ang_eye_diam_vert)
gt6_fish$ang_eye_diam_horiz <- as.numeric(gt6_fish$ang_eye_diam_horiz)
str(gt6_fish) # 4466 obs. of  14 variables

sqldf("drop table if exists sudoang.gt6_fish")
sqldf("create table sudoang.gt6_fish as select * from gt6_fish")

# This table is imported only because it will be stored differently because the sampling method is not the same 
# (for this, we have to create dbeel_batch_ope_other that refers to other fish that aren't sampled in electrofishing)
gt6_bages_fish <- read_excel("sudoang_sampling_data_Bages Sigean150319_TP.xlsx", sheet=6, skip=0)  # sheet = 4 station; 5 ope; 6 fish
gt6_bages_fish$ang_op_id <- as.numeric(gt6_bages_fish$ang_op_id)
str(gt6_bages_fish) # 166 obs. of 12 variables

sqldf("drop table if exists sudoang.gt6_bages_fish")
sqldf("create table sudoang.gt6_bages_fish as select * from gt6_bages_fish")


################################################################
# CORRECTING DATA
################################################################

## Regarding silvering data, a problem was found in length, several values were in cm but they were included in mm
#	To load the data -> chunk data_integration_silvering (EDA_build.Rnw) 
load(file="C:/workspace/EDAdata/report2.3/data/table_silv.Rdata")

# 	Searching the wrong data in Spain
wrong_size <- table_silv[which(table_silv$country == "SP" & table_silv$length < 100 & table_silv$weight > 0),]

display.brewer.all() 								#all palette available from RColorBrewer
cols <- brewer.pal(n=9,name="Set1") 				# select the first 9 colors in the Set1 palette
cols_t1 <- cols[as.factor(wrong_size$ob_dp_name)] 	#create a color vector corresponding to levels in ob_dp_name

x11()
plot(wrong_size$length, wrong_size$weight, cex = 0.5, pch = 20, xlab = "Length (mm)", ylab = "weight (g)", col = cols_t1)
legend("topleft",legend=c("Iker Azpiroz","Francisco Hervella","Rafael Miranda Ferreiro","Isabel Domingos","ALberto Aguirre","Lluis Zamora",
				"Luc�a Garc�a Florez","Nacho Ferrando Belloch","Carlos Fernandez"), pch = 20,
		col=c("#FF7F00","#984EA3","#999999", "#FF7F00", "#E41A1C", "#FFFF33", "#A65628", "#F781BF", "#377EB8"), cex=1, pt.cex=1)

#	Data from Alberto Aguirre were wrong, but not all the data
data_alberto <- table_silv[which(table_silv$country == "SP" & table_silv$ob_dp_name=="ALberto Aguirre"),]
x11()
plot(data_alberto$length, data_alberto$weight, cex = 0.5, pch = 20, xlab = "Length (mm)", ylab = "weight (g)")

#The data in CM is provided by "ALberto Aguirre" during 2007, but there is a mix between unit measures
data_alberto_2007 <- table_silv[which(table_silv$country == "SP" & table_silv$ob_dp_name=="ALberto Aguirre" & table_silv$year=="2007"),]
x11()
plot(data_alberto_2007$length, data_alberto_2007$weight, cex = 0.5, pch = 20, xlab = "Length (mm)", ylab = "weight (g)")

#	Use the log transformation to create two linear models in order to filter the wrong data
x11()
plot(log(data_alberto$length), log(data_alberto$weight), cex = 0.5, pch = 20, xlab = "Length (mm)", ylab = "weight (g)")

data_alberto$logL <- log(data_alberto$length)
data_alberto$logW <- log(data_alberto$weight)
lm1 <- lm(logW ~ logL,data=subset(data_alberto, logL > 4))
lm2 <- lm(logW ~ logL,data=subset(data_alberto, logL <= 4))

summary(lm1)
summary(lm2)

# 	Create test variable where the lm1 is specified 
data_alberto$test <- (data_alberto$logW - 2.74 * data_alberto$logL + 11) > 4

x11()
ggplot(data_alberto) + geom_point(aes(x=logL, y=logW, color = test))

#	Try this test variable in sql to correct the data in the dbeel (import_sibic_dbeel.sql -> 12365 line)



################################################################
# II UPDATED DATA TO INSERT IN POSTGRESQL
# PILOT BASINS 2019
################################################################

#### Tables are merged before being imported

### Path for each basin
setwd("C://workspace//EDAdata//sudoang")

### STATIONS
# NIVELLE = stations

# TER: 1 new station
ter_station <- read_excel("TER_Yellow_Silver_SUDOANG_sampling_data_2019_GIRONA_14022020.xlsx", sheet=6, skip=0) # sheet = 1 ope; 3 fish
str(ter_station) # 10 variables
# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
ter_station <- st_as_sf(ter_station, coords = c("sta_x", "sta_y"), crs = 32631)
ter_station <- st_transform(x = ter_station, crs = 3035)

# CIIMAR: 11 new stations
ciimar_station <- read_excel("MINHO_Yellow-Silver_SUDOANG_sampling_data_CIIMAR_26022020.xlsx", sheet=6, skip=0)
str(ciimar_station) # 10 variables
# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
ciimar_station <- st_as_sf(ciimar_station, coords = c("sta_y", "sta_x"), crs = 4326)
ciimar_station <- st_transform(x = ciimar_station, crs = 3035)

# FCUL = stations

# ORIA: 1 new station
oria_station <- read_excel("ORIA_Yellow-Silver_SUDOANG_sampling_data_2019_AZTI_15032019.xlsx", sheet=6, skip=0)
str(oria_station) # 10 variables
# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
oria_station <- st_as_sf(oria_station, coords = c("sta_x", "sta_y"), crs = 25830)
oria_station <- st_transform(x = oria_station, crs = 3035)

# GUDIARO = stations

# TODO Bages Sigean Lake


gt6_station2 <- rbind(ter_station, ciimar_station, oria_station)
str(gt6_station2) ## 13 obs. of  9 variables

st_write(gt6_station2, dsn = con, layer = "gt6_station2", overwrite = TRUE, append = FALSE)

### OPERATIONS
pb_nivelle_ope <- read_excel("NIVELLE_Yellow-Silver_SUDOANG_sampling_data_2019_INRA_07102019.xlsx", sheet=6, skip=0)
pb_nivelle_ope$op_dat <- as.Date(gsub("_", "-", pb_nivelle_ope$op_dat))
str(pb_nivelle_ope) # 10 obs. of  53 variables (Date, format: "2018-09-19")
# The station ID's not right:
pb_nivelle_ope$op_sta_id[1:9] <- substring(pb_nivelle_ope$op_cod[pb_nivelle_ope$op_cod %in% c("dor_10001","tfo_20001","nvl_30001",
						"nvl_40001","nvl_50001","liz_60001","lur_70001","nvl_80001","nvl_90001")], 1, 5)
pb_nivelle_ope$op_sta_id[10] <- substring(pb_nivelle_ope$op_cod[pb_nivelle_ope$op_cod %in% c("ame_100001")], 1, 6)
pb_nivelle_ope <- pb_nivelle_ope[,1:13] # 10 obs. of  13 variables

ter_ope <- read_excel("TER_Yellow_Silver_SUDOANG_sampling_data_2019_GIRONA_14022020.xlsx", sheet=7, skip=0)
ter_ope$op_dat <- as.Date(ter_ope$op_dat)
str(ter_ope) # 15 obs. of  53 variables (Date, format: "2019-02-20")
# The station ID's was corrected in the excel
ter_ope <- ter_ope[,2:14]

ciimar_ope <- read_excel("MINHO_Yellow-Silver_SUDOANG_sampling_data_CIIMAR_26022020.xlsx", sheet=7, skip=0)
ciimar_ope$op_dat <- as.Date(ciimar_ope$op_dat)
str(ciimar_ope) # 28 obs. of  53 variables (Date, format: "2018-10-02")
# The station ID's not right was corrected in the excel
ciimar_ope <- ciimar_ope[,1:13]

fcul_ope <- read_excel("MONDEGO_Yellow-Silver_SUDOANG_sampling data_2019_FCUL_31012020.xlsx", sheet=6, skip=0)
fcul_ope$op_dat <- as.Date(fcul_ope$op_dat)
str(fcul_ope) # 15 obs. of  53 variables (Date, format: "2018-11-06")
# The station ID's and the operation ID's were corrected in the excel (to put the same format than last year)
fcul_ope <- fcul_ope[,1:13]

oria_ope <- read_excel("ORIA_Yellow-Silver_SUDOANG_sampling_data_2019_AZTI_15032019.xlsx", sheet=7, skip=0)
oria_ope$op_dat <- as.Date(oria_ope$op_dat)
str(oria_ope) # 24 obs. of  53 variables (Date, format: "2018-10-19")
# The station ID's not right:
oria_ope$op_sta_id <- paste0('ori_', oria_ope$op_sta_id)
oria_ope <- oria_ope[,1:13]

guadiaro_ope <- read_excel("GUADIARO_Yellow-Silver_SUDOANG_sampling_data_2019_UCO_28112019.xlsx", sheet=6, skip=0)
# Some rows are removed in the excel because the operation didn't take place (not sampled)
str(guadiaro_ope) # 15 obs. of  53 variables (Date, format: "2018-09-24")
guadiaro_ope$op_dat <- as.Date(guadiaro_ope$op_dat)
# The station ID's not right:
guadiaro_ope$op_sta_id <- paste0('GRO', guadiaro_ope$op_sta_id)
guadiaro_ope <- guadiaro_ope[,1:13]

# TODO BAGES SIGEAN

gt6_ope <- plyr::rbind.fill(pb_nivelle_ope, ter_ope, ciimar_ope, fcul_ope, oria_ope, guadiaro_ope)
str(gt6_ope) # 107 obs. of  13 variables

sqldf("drop table if exists sudoang.gt6_ope2")
sqldf("create table sudoang.gt6_ope2 as select * from gt6_ope")


### FISH
nivelle_fish <- read_excel("NIVELLE_Yellow-Silver_SUDOANG_sampling_data_2019_INRA_07102019.xlsx", sheet=7, skip=0)
# ang_op_id matches with op_id in operation table (example 10001) 
# But we need to add also the op_cod of operation table because 
# 	when all the tables of pilot basins are joint by rows, these codes are duplicated (example 10001 and so on)
pb_nivelle_ope$id0 <- pb_nivelle_ope$op_id
nivelle_fish$id0 <- nivelle_fish$ang_op_id
nivelle_fish <- merge(x = nivelle_fish, y = pb_nivelle_ope[, c("id0", "op_cod", "op_sta_id")], by = "id0", all.x = TRUE)
str(nivelle_fish) # 338 obs. of  15 variables

ter_fish <- read_excel("TER_Yellow_Silver_SUDOANG_sampling_data_2019_GIRONA_14022020.xlsx", sheet=8, skip=0) # sheet = 2 station; 1 ope; 3 fish
# ang_op_id matches with op_id in operation table (example 10001)
ter_ope$id0 <- ter_ope$op_id
ter_fish$id0 <- ter_fish$ang_op_id
ter_fish <- merge(x = ter_fish, y = ter_ope[, c("id0", "op_cod", "op_sta_id")], by = "id0", all.x = TRUE)
str(ter_fish) # 488 obs. of  15 variables

ciimar_fish <- read_excel("MINHO_Yellow-Silver_SUDOANG_sampling_data_CIIMAR_26022020.xlsx", sheet=8, skip=0)
# ang_op_id matches with op_id in operation table (example 10001)
ciimar_ope$id0 <- ciimar_ope$op_id
ciimar_fish$id0 <- ciimar_fish$ang_op_id
ciimar_fish <- merge(x = ciimar_fish, y = ciimar_ope[, c("id0", "op_cod", "op_sta_id")], by = "id0", all.x = TRUE)
str(ciimar_fish) # 725 obs. of  15 variables

fcul_fish <- read_excel("MONDEGO_Yellow-Silver_SUDOANG_sampling data_2019_FCUL_31012020.xlsx", sheet=7, skip=0)
# ng_op_id matches with op_id in operation table (example 10001)
fcul_ope$id0 <- fcul_ope$op_id
fcul_fish$id0 <- fcul_fish$ang_op_id
fcul_fish <- merge(x = fcul_fish, y = fcul_ope[, c("id0", "op_cod", "op_sta_id")], by = "id0", all.x = TRUE)
str(fcul_fish) # 624 obs. of  15 variables

oria_fish <- read_excel("ORIA_Yellow-Silver_SUDOANG_sampling_data_2019_AZTI_15032019.xlsx", sheet=8, skip=0)  # sheet = 5 station; 6 ope; 7 fish
# ang_op_id matches with op_id in operation table (example 10001)
oria_ope$id0 <- oria_ope$op_id
oria_fish$id0 <- oria_fish$ang_op_id
oria_fish <- merge(x = oria_fish, y = oria_ope[, c("id0", "op_cod", "op_sta_id")], by = "id0", all.x = TRUE)
str(oria_fish) # 1566 obs. of  15 variables

guadiaro_fish <- read_excel("GUADIARO_Yellow-Silver_SUDOANG_sampling_data_2019_UCO_28112019.xlsx", sheet=7, skip=0)
# ang_op_id matches with op_id in operation table (example 10001)
guadiaro_ope$id0 <- guadiaro_ope$op_id
guadiaro_fish$id0 <- guadiaro_fish$ang_op_id
guadiaro_fish <- merge(x = guadiaro_fish, y = guadiaro_ope[, c("id0", "op_cod", "op_sta_id")], by = "id0", all.x = TRUE)
str(guadiaro_fish) # 318 obs. of  15 variables

gt6_fish2 <- plyr::rbind.fill(nivelle_fish, ter_fish, ciimar_fish, fcul_fish, oria_fish, guadiaro_fish)
gt6_fish2$id0 <- NULL
gt6_fish2$ang_op_id <- as.numeric(gt6_fish2$ang_op_id)
str(gt6_fish2) # 4059 obs. of  14 variables

sqldf("drop table if exists sudoang.gt6_fish2")
sqldf("create table sudoang.gt6_fish2 as select * from gt6_fish2")

# This table is imported only because it will be stored differently because the sampling method is not the same 
# (for this, we have to create dbeel_batch_ope_other that refers to other fish that aren't sampled in electrofishing)
gt6_bages_fish <- read_excel("sudoang_sampling_data_Bages Sigean150319_TP.xlsx", sheet=6, skip=0)  # sheet = 4 station; 5 ope; 6 fish
gt6_bages_fish$ang_op_id <- as.numeric(gt6_bages_fish$ang_op_id)
str(gt6_bages_fish) # 166 obs. of 12 variables

sqldf("drop table if exists sudoang.gt6_bages_fish")
sqldf("create table sudoang.gt6_bages_fish as select * from gt6_bages_fish")


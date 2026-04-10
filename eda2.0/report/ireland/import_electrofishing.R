######################################
# SCRIPT for including files into the database
# Author: cedricbriandgithub
###############################################################################

if(!require(openxlsx)){install.packages("openxlsx"); require(openxlsx)}
if(!require(RPostgreSQL)){install.packages("RPostgreSQL"); require(RPostgreSQL)}
if(!require(sqldf)){install.packages("sqldf"); require(sqldf)}
if(!require(DBI)){install.packages("DBI"); require(DBI)}
if(!require(stringr)){install.packages("stringr"); require(stringr)}
if(!require(rgeos)){install.packages("rgeos"); require(rgeos)}
if(!require(getPass)){install.packages("getPass"); require(getPass)}

# read electrofishing survey data ====


# C?dric
datawd <- "F:/eda/data/eda2.0/ireland_2021"
#Colm
#datawd <- "C:/Users/cfitzgerald/workspace/EDAdata/yellow_eel_surveys"

# ifi yellow eel data ####
eel_ifi_stations <- read.xlsx(paste0(datawd,"/EDA Template - EMP e-fishing data.xlsx"), sheet = "1. GIS data ")
eel_ifi_stations$source <- "IFI"
eel_ifi_survey <- read.xlsx(paste0(datawd, "/EDA Template - EMP e-fishing data.xlsx"), sheet = "2. Survey data")
eel_ifi_length <- read.xlsx(paste0(datawd, "/EDA Template - EMP e-fishing data.xlsx"), sheet = "3. Length data")

# fix date in "Survey" and "Stations" tables
eel_ifi_survey$Date <- as.Date(as.numeric(eel_ifi_survey$Date), origin = "1899-12-30")
eel_ifi_stations$Date <- as.Date(as.numeric(eel_ifi_stations$Date), origin = "1899-12-30")
# change date
table(eel_ifi_survey$Date)
table(eel_ifi_stations$Date)

str(eel_ifi_stations)


# ifi WFD data ####
eel_wfd_stations <- read.xlsx(paste0(datawd, "/Rivers_collated_2012-2019_final.xlsx"), sheet = "GIS data")
eel_wfd_stations$source <- "WFD"
eel_wfd_survey <- read.xlsx(paste0(datawd, "/Rivers_collated_2012-2019_final.xlsx"), sheet = "Survey data")
eel_wfd_length <- read.xlsx(paste0(datawd, "/Rivers_collated_2012-2019_final.xlsx"), sheet = "Length Data")

# fix date in "Survey" and "Stations" tables
eel_wfd_survey$Date <- as.Date(as.numeric(eel_wfd_survey$Date), origin = "1899-12-30")
eel_wfd_stations$Date <- as.Date(as.numeric(eel_wfd_stations$Date), origin = "1899-12-30")
# check dates
table(eel_wfd_survey$Date)
table(eel_wfd_stations$Date)

# mi yellow eel data ####
eel_mi_stations <- read.xlsx(paste0(datawd, "/EDA_2021_Burrishoole.xlsx"), sheet = "1. GIS data ")
eel_mi_stations$source <- "MI"
eel_mi_survey <- read.xlsx(paste0(datawd, "/EDA_2021_Burrishoole.xlsx"), sheet = "2. Survey data")
eel_mi_length <- read.xlsx(paste0(datawd, "/EDA_2021_Burrishoole.xlsx"), sheet = "3. Length data")

# fix date
eel_mi_survey$Date <- as.Date(as.numeric(eel_mi_survey$Date), origin = "1899-12-30")
# check dates
table(eel_mi_survey$Date)



 ireland_2021_stations <- rbind(eel_ifi_stations,
                                eel_wfd_stations,
                                eel_mi_stations)
 

 


# ireland_2021_survey <- rbind(eel_ifi_survey,
#                              eel_wfd_survey,
#                              eel_mi_survey)
# 

# ireland_2021_length <- rbind(eel_ifi_length,
#                              eel_wfd_length,
#                              eel_mi_length)
# 
colnames(ireland_2021_stations) <- tolower(colnames(ireland_2021_stations))
ireland_2021_stations$SiteCode[duplicated(ireland_2021_stations$E.N)]
colnames(ireland_2021_stations)
ireland_2021_stations[duplicated(ireland_2021_stations$E.N),]




pwd <- getPass("password")
host <-  getPass("host")
con=dbConnect(RPostgres::Postgres(), 		
		dbname="eda2.0", 		
		host=host,
		port=5432, 		
		user= "postgres", 		
		password= pwd)

DBI::dbExecute(con, "ALTER TABLE ireland.stationdbeel ADD COLUMN sitecode_original text;")
DBI::dbExecute(con, "COMMENT ON COLUMN ireland.stationdbeel.sitecode_original IS 'original sitecode as entered in EDA 2008 implementation,
this is not to loose any information, the original site code has a structure like WFD10R_30O020070_a and we extracted the middle string';")
stations <- dbGetQuery(con,"SELECT * FROM ireland.stationdbeel where op_placename ILIKE 'WFD%'")
DBI::dbExecute(con, "UPDATE ireland.stationdbeel SET sitecode_original=sitecode;")# 889

stations$sitecodecorrected <- unlist(lapply(str_split(stations$sitecode,"_"),"[",2))
stationcor <- stations[,c("op_id","sitecodecorrected")]
DBI::dbWriteTable(con, "sitecodecorr",stationcor)
DBI::dbExecute(con, "ALTER TABLE public.sitecodecorr SET SCHEMA ireland;")
# dbGetQuery(con,"SELECT * FROM ireland.sitecodecorr")
DBI::dbExecute(con, "UPDATE ireland.stationdbeel SET sitecode=sitecodecorr.sitecodecorrected FROM ireland.sitecodecorr WHERE
sitecodecorr.op_id=stationdbeel.op_id::text;") # 154

dbWriteTable(con,"eel_ifi_survey",eel_ifi_survey)
dbWriteTable(con,"eel_mi_survey",eel_mi_survey)
dbWriteTable(con,"eel_wfd_survey",eel_wfd_survey)
DBI::dbExecute(con, "ALTER TABLE eel_ifi_survey set SCHEMA ireland;")
DBI::dbExecute(con, "ALTER TABLE eel_mi_survey set SCHEMA ireland;")
DBI::dbExecute(con, "ALTER TABLE eel_wfd_survey set SCHEMA ireland;")

dbWriteTable(con,"eel_ifi_length",eel_ifi_length)
dbWriteTable(con,"eel_wfd_length",eel_wfd_length)
dbWriteTable(con,"eel_mi_length",eel_mi_length)
DBI::dbExecute(con, "ALTER TABLE eel_ifi_length set SCHEMA ireland;")
DBI::dbExecute(con, "ALTER TABLE eel_wfd_length set SCHEMA ireland;")
DBI::dbExecute(con, "ALTER TABLE eel_mi_length set SCHEMA ireland;")


# adjust to your local case
# this is for cedric (some strings already stored in Rprofile.site
pass <- getPass(msg="Main password")
host <- decrypt_string(hostpostgres,pass)
user <- decrypt_string(userdistant,pass)
password <- decrypt_string(passworddistant,pass)
# colm adjust to your need, you don't put the password in plain there
host <- "localhost"
user <- "postgres"
password <- getPass(msg="postgres password")

options(sqldf.RPostgreSQL.user = user, 
		sqldf.RPostgreSQL.password = password,
		sqldf.RPostgreSQL.dbname = "eda2.0",
		sqldf.RPostgreSQL.host = host,
		sqldf.RPostgreSQL.port = 5432)

con=dbConnect(RPostgres::Postgres(), 		
		dbname="eda2.0", 		
		host= host,
		port=5432, 		
		user= user, 		
		password= "postgres")

dbExecute(con, "DROP table if exists ireland_2021_stations;")
dbExecute(con, "DROP table if exists ireland.ireland_2021_stations;")
dbWriteTable(con, "ireland_2021_stations", ireland_2021_stations)
dbExecute(con, "ALTER TABLE ireland_2021_stations SET schema ireland")

dbDisconnect(con)
# from there shift to sql db_feeding_ireland2021.sql
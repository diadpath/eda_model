# analyse_1.R
# Handling the data  
#
# EDA2.3 
# EPTB, AZTI
# Author: Cédric Briand and María Mateo
###############################################################################

#**********************************************************#
#     Downloading init (library & codes necessary)         #
#**********************************************************#
setwd("C:/workspace/EDA/")
require("RPostgreSQL")
require("sqldf")
library("sp")
library("rgdal")
library("sf")
source("EDACCM/init.r")

# soussecteur<-c("Adour","Artois-Picardie","Bretagne","Corse","Garonne","Loire","Meuse","Rhin","Rhone-Mediterranee","Seine-Normandie")
# secteur<-select.list(c("France",soussecteur),multiple=FALSE)

#**********************************************************#
#     Create BaseEdaRios and load         				   #
#**********************************************************#

#envir_stacomi = new.env()
# SPAIN
#rios <- new('BaseEdaRios', baseODBC = "baseODBCrios", schema = 'spain', 
#    joinschema='spain',jointable="downstream_points",
#    table = 'rivers', prkey = 'gid', zonegeo = 'Spain')
#rios <- loaddb(rios)
## PORTUGAL
#rios <- new('BaseEdaRios', baseODBC = "baseODBCrios", schema = 'portugal', 
#		joinschema='portugal',jointable="downstream_points",
#		table = 'rivers', prkey = 'gid', zonegeo = 'Portugal')
## table(is.na(rios@data$nextdownid))


#********************************************************************#
#     Calculate the distances from the sea for downstream points     #
#********************************************************************#
# SPAIN
# test with a subset of emu
rios_dist <- new('BaseEdaRiosRiversegments',
    baseODBC = "baseODBCrios",
    schema = "dbeel_rivers", 		
	table = "rn",
    prkey = "idsegment", 
    zonegeo = 'Spain',
    emu=c("ES_Cant","ES_Basq"))

rios_dist <- new('BaseEdaRiosRiversegments', 
    baseODBC = "baseODBCrios", 
    schema = "dbeel_rivers", 		
	table = "rn", 
    prkey = "idsegment", 
    zonegeo = 'Spain', 
    basin=c("DUERO"))
# loading all emus    
rios_dist <- new('BaseEdaRiosRiversegments', 
    baseODBC = "baseODBCrios", 
    schema = "dbeel_rivers", 		
	table = "rn", 
    prkey = "idsegment",
    zonegeo = 'Spain')
# object <- rios_dist    
# PORTUGAL
rios_dist <- new('BaseEdaRiosRiversegments',
    baseODBC = "baseODBCrios", 
    schema = 'portugal', 
	table = 'rn', 
    prkey = 'idsegment',
    zonegeo = 'Portugal')

rios_dist  <- loaddb(rios_dist)
rios_dist <- distance_sea(rios_dist)
# rios_dist@data[which(rios_dist@data$gid=='160565'),] # Looking the gid of Guadiana that did not connected to gid "160585" (handmade with Qgis)
head(rios_dist@data$path)
datarios <- rios_dist@data
# SPAIN
sqldf("drop table spain.temp_rios ")
sqldf("create table spain.temp_rios as select * from datarios")
# PORTUGAL
sqldf("create table portugal.temp_rios as select * from datarios")

#*****************************************************************#
#    Calculate the distances from the sea for frontier points     #
#*****************************************************************#
# SPAIN
rios_dist <- new('BaseEdaRiosRiversegments', 
    baseODBC = "baseODBCrios", 
    schema = 'spain', 
	table = 'rn', 
    prkey = 'idsegment', 
    zonegeo = 'Spain')
rios_dist  <- loaddb(rios_dist)
#datafrontier <- sqldf("select sj.gid, r.dmer, sj.gid_spain from spain.join_portugal_spain_segments sj 
#join portugal.rivers r on sj.gid=r.gid")
datafrontier <- sqldf("select * from spain.join_spain_france")
datafrontier<-dplyr::rename(datafrontier,"idsegment"="idsegment_node")
rios_dist <- distance_sea(rios_dist,datafrontier=datafrontier)
datarios <- rios_dist@data

sqldf("drop table spain.temp_rios_frontier")
sqldf("create table spain.temp_rios_frontier as select * from datarios")

datarioscomplement <-  rios_dist@data[rios_dist@data$idsegment %in%rios_dist@traveled_segments,c("idsegment","distanceseam","path")]

sqldf("drop table spain.temp_rios_frontier_france")
sqldf("create table spain.temp_rios_frontier_france as select * from datarioscomplement")

# additional run for bidassoa, I've had to rechain in several places

datafrontier<-datafrontier[datafrontier$idsegment_downstream=="FR120033",]
datafrontier$idsegment="SP234058" # move to other branch
rios_dist <- distance_sea(rios_dist,datafrontier=datafrontier)
datarioscomplement <-  rios_dist@data[rios_dist@data$idsegment %in%rios_dist@traveled_segments,c("idsegment","distanceseam","path")]

sqldf("drop table spain.temp_rios_frontier_france")
sqldf("create table spain.temp_rios_frontier_france as select * from datarioscomplement")

datafrontier <- sqldf("select * from spain.join_spain_france")

datafrontier<-datafrontier[datafrontier$idsegment_downstream=="FR120033",]


# 17/05/2019 MARIA RUN HERE
# I just need to pass a vector of idsegments where recalculation is needed
setwd("C:/workspace/EDA/")
require("RPostgreSQL")
require("sqldf")
source("EDACCM/init.r")
segmentfrontier <- c('SP217285','SP153204','SP320306','SP320306','SP293610')

rios_dist <- new('BaseEdaRiosRiversegments', 
    baseODBC = "baseODBCrios", 
    schema = 'spain', 
	table = 'rn', 
    prkey = 'idsegment', 
    zonegeo = 'Spain')
rios_dist  <- loaddb(rios_dist) # 1.5 min
idxfrontier <- with(rios_dist@data,idsegment%in%segmentfrontier)
datafrontier <- rios_dist@data[idxfrontier,] # 4 lignes
rios_dist <- distance_sea(rios_dist,datafrontier=datafrontier)
# object <-rios_dist
datarioscomplement <-  rios_dist@data[rios_dist@data$idsegment %in%rios_dist@traveled_segments,c("idsegment","distanceseam","path")]

sqldf("drop table if exists spain.temp_missing_rios_frontier_portugal")
sqldf("create table spain.temp_missing_rios_frontier_portugal as select idsegment, distanceseam from datarioscomplement")

# dump for MARIA here


#*************************************#
#    Generation of sampling points    #
#*************************************#
# To estimate the width of the rivers:
#	- 1º We firstly tried to sample points within the EMU. The found functions took time to run all the river segments for 
#	only one basin. Moreover, the samples are made for each river segment (because of its geometry), beeing too accurate.
#	- 2º The probability that a point will be sampled depends on the distance to the sea
#	(no need to work with the geometries)
#	- 3º We add the link to google maps
#	- 4º Write in csv file to send to each associate

#  SPAIN

# In the method "loaddb" (line 113 from BaseEdaRios): "rn.geom" was add in the query
## DOESN'T WORK: "Error: cannot allocate vector of size 7 Kb\n"
# rios <- new("BaseEdaRios", 
# 		baseODBC = "baseODBCrios", 
# 		schema = "dbeel_rivers", 
# 		table = "rn", 
# 		prkey = "idsegment", 
# 		zonegeo = "Spain",
# 		emu=c("ES_Basq"))
# rn_basq  <- loaddb(rios)
# str(rn_basq)
# basq_emu <- rn_basq@data

con <- DBI::dbConnect(drv = dbDriver("PostgreSQL"),
		host = "localhost",
		dbname= "eda2.3",
		user= "postgres",
		password= "postgres")

# rn_basq <- dbGetQuery(con, "SELECT 
#				rn.idsegment,				
#				rna.emu,
#				rna.basin,
#				rna.distanceseam,
#				rna.riverwidthm             
#				FROM dbeel_rivers.rn JOIN dbeel_rivers.rna
#		on rna.idsegment =  rn.idsegment
# where rna.basin = 'CUENCAS INTERNAS PAIS VASCO'") 

rn <- dbGetQuery(con, "SELECT 
				rn.idsegment,				
				rna.emu,
				rna.basin,
				rna.distanceseam ,
				rna.riverwidthm,
				rna.surfacebvm2,
                st_y(st_transform(ST_StartPoint(ST_LineMerge(rn.geom)),4326)) as y,
                st_x(st_transform(ST_StartPoint(ST_LineMerge(rn.geom)),4326)) as x
				FROM dbeel_rivers.rn JOIN dbeel_rivers.rna
				on rna.idsegment =  rn.idsegment
				where country='SP' and riverwidthm > 20 limit 100") 

rn <- dbGetQuery(con, "SELECT 
				rn.idsegment,				
				rna.emu,
				rna.basin,
				rna.distanceseam ,
				rna.riverwidthm,
				rna.surfacebvm2,
				st_y(st_transform(ST_StartPoint(ST_LineMerge(rn.geom)),4326)) as y,
				st_x(st_transform(ST_StartPoint(ST_LineMerge(rn.geom)),4326)) as x
				FROM dbeel_rivers.rn JOIN dbeel_rivers.rna
				on rna.idsegment =  rn.idsegment
				where country='SP'")


################################################################
# 1º Working with the geom of the river segments
# Trial with the GEOMETRY
################################################################
str(rn_basq) 	# Warning: ltree and geom columns in character!
# Converting "geom" into geometry or WKB (well-know binary) class and converting into as sf object (st_as_sfc)
rn_basq$geom <- st_as_sfc(structure(rn_basq$geom, class = "WKB"), EWKB=TRUE) 
plot(rn_basq$geom)
plot(rn_basq$geom[rn_basq$idsegment%in%segments],add=TRUE,col="red")
# Simplifying geometry (multilinestring -> linestring)
test <- st_cast(rn_basq$geom, "LINESTRING")
# Sampling points on a linear geometry, but it returns MULTIPOINT???
sampled_points <- st_line_sample(test, density = 1/50000)	# One point sampled per 50km


################################################################
# # 2º The probability that a point will be sampled depends on:
# the DISTANCE TO THE SEA
################################################################
rn_basq <- rn_basq[rn_basq$distanceseam < 2e+05,]
d <- seq(1,10^6,by=100)
p <- exp(-3.09-0.004*d/1000)
plot(d,p)
p <- exp(-3.09-0.004*rn_basq$distanceseam/1000)
p <- 1/(rn_basq$distanceseam)^(1/3) 					# Greater power to be less sloping
p[is.na(p)|is.infinite(p)]<-min(p,na.rm=TRUE)
p <- (p-min(p))/max(p)
plot(rn_basq$distanceseam,p)
segments <- sample(rn_basq$idsegment, size=50, prob=p)


################################################################
# # 2º The probability that a point will be sampled depends on:
# the WIDTH
################################################################

hist(rn$riverwidthm)
rn$clriverwidth <- cut(rn$riverwidthm, breaks = c(0,5,10,15,20,50,100,150,200,250))
#rn$clriverwidth <- cut(rn$riverwidthm, breaks = c(20,30,40))
table(rn$clriverwidth)
p <- 1/(table(rn$clriverwidth)/dim(rn)[1])
p <- p/max(p)
p <- data.frame(p)
colnames(p)<-c("clriverwidth","p")
rn1 <- dplyr::inner_join(rn,p) 
set.seed(666666)
segment <- sample(rn1$idsegment, size=50, prob=rn$p)
rnsample <-rn[rn1$idsegment%in%segment,]
rnsample$googlecoord <- str_c("https://maps.google.com/?q=",rnsample$y,",",rnsample$x)
ex(rnsample)


################################################################
# # 3º The probability that a point will be sampled depends on:
# the SURFACE BV m2
################################################################

summary(rn$surfacebvm2)
rn <- rn[complete.cases(rn$surfacebvm2), ]
hist(log(rn$surfacebvm2))

rn$clsurfacebvm2<-cut(log(rn$surfacebvm2),breaks=quantile(log(rn$surfacebvm2)))
table(rn$clsurfacebvm2)

p <- 1/(table(rn$clsurfacebvm2)/dim(rn)[1])
p <- p/max(p)
p <- data.frame(p)
colnames(p)<-c("clsurfacebvm2","p")
rn1 <- dplyr::inner_join(rn,p) 
set.seed(666666)
segment <- sample(rn1$idsegment, size=200, prob=rn$p)
rnsample <-rn[rn1$idsegment%in%segment,]
rnsample$googlecoord <- str_c("https://maps.google.com/?q=",rnsample$y,",",rnsample$x)
#stacomirtools::ex(rnsample)
write.csv(rnsample, file = "rnsample_SP.csv")


#*******************************************#
#    Looking for WIDTH in ELECTROFISHING    #
#*******************************************#
# Reading the view of electrofishing to check what we have
electro <- dbGetQuery(con, "SELECT * FROM dbeel.view_electrofishing") 	# Warnings: "id", "ob_id" and "the_geom" are characters!

summary(electro$ef_fished_width)
unique(sort(round(electro$ef_fished_width[order(electro$ef_fished_width, na.last = NA)],3)))

electro2 <- electro[electro$ef_fished_width < 2775.000,]
plot(table(electro2$ef_fished_width))

unique(sort(round(electro$ef_fished_length[order(electro$ef_fished_length, na.last = NA)],3)))

plot(electro$ef_fished_length, electro$ef_fished_width, ylim = c (0, 200))

hist(electro2$ef_fished_width)
summary(electro$ef_fished_length)
summary(electro$ef_wetted_area)

# Example:
coord_7589 <- dbGetQuery(con, "select st_y(st_transform(the_geom, 4326)) as y,
				st_x(st_transform(the_geom, 4326)) as x
				from dbeel.view_electrofishing where id = 7589")
str_c("https://maps.google.com/?q=",43.3299999946573,",",-3.96277777777778)

# Selecting the width in electrofishing operations (without 10, 20, 30, 40 and 50m)
width_electro <- new('BaseEdaRios',
		baseODBC = "baseODBCrios", 
		schema = c('dbeel_rivers','sudoang'), 
		table = c('dbeel_station', 'dbeel_electrofishing', 'rn', 'rna'), 
		prkey = 'idsegment',
		zonegeo = 'Spain')

width_electro  <- loaddb_width(width_electro)
datawidth <- width_electro@data
str(datawidth) # 10862 obs. of  24 variables: uuid and geometry as characters!
summary(datawidth$ef_fished_width) # 0, 2775
width_electro2 <- subset(datawidth, ef_fished_width > 0 & ef_fished_width < 2775)
str(width_electro2) # 10820 obs. of  24 variables

# Converting "geom_reproj" into geometry or WKB (well-know binary) class and converting into as sf object (st_as_sfc)
width_electro2$geom_reproj <- st_as_sfc(structure(width_electro2$geom_reproj, class = "WKB"), EWKB=TRUE) 
# Have a look in QGis
st_write(width_electro2, dsn = con, layer = "width_electro2", overwrite = TRUE, append = FALSE)


#*******************************************#
#    Importing WIDTH data in ANDALUCIA      #
#*******************************************#
# "Achuras MMateo TRAMOS ACCESIBLES ANGUILA ANDALUCIA_2012.xls"
# The measurements of widths ex situ (if it could be measured from orthophoto) and 
#	in situ (because it cannot be measured by orthophoto) of the sections downstream of the obstacles
path <- "C://workspace//EDAdata//sudoang//Achuras MMateo TRAMOS ACCESIBLES ANGUILA ANDALUCIA_2012.csv"
width_andalucia <- read.csv2(path,header=TRUE, sep=";",na.strings=c(""," ","NA","n/a"), quote = "",check.names=FALSE,
		stringsAsFactors=FALSE)

colnames(width_andalucia)[1] <- "cod"
colnames(width_andalucia)[2] <- "watercourse"
colnames(width_andalucia)[3] <- "x0"
colnames(width_andalucia)[4] <- "y0"
colnames(width_andalucia)[5] <- "width0"
colnames(width_andalucia)[6] <- "x25"
colnames(width_andalucia)[7] <- "y25"
colnames(width_andalucia)[8] <- "width25"
colnames(width_andalucia)[9] <- "x50"
colnames(width_andalucia)[10] <- "y50"
colnames(width_andalucia)[11] <- "width50"
colnames(width_andalucia)[12] <- "x75"
colnames(width_andalucia)[13] <- "y75"
colnames(width_andalucia)[14] <- "width75"
colnames(width_andalucia)[15] <- "x100"
colnames(width_andalucia)[16] <- "y100"
colnames(width_andalucia)[17] <- "width100"
colnames(width_andalucia)[18] <- "mean_width"

width_andalucia$x0 <- as.numeric(gsub(",", ".", width_andalucia$x0))
width_andalucia$y0 <- as.numeric(gsub(",", ".", width_andalucia$y0))
width_andalucia$x25 <- as.numeric(gsub(",", ".", width_andalucia$x25))
width_andalucia$y25 <- as.numeric(gsub(",", ".", width_andalucia$y25))
width_andalucia$x50 <- as.numeric(gsub(",", ".", width_andalucia$x50))
width_andalucia$y50 <- as.numeric(gsub(",", ".", width_andalucia$y50))
width_andalucia$x75 <- as.numeric(gsub(",", ".", width_andalucia$x75))
width_andalucia$y75 <- as.numeric(gsub(",", ".", width_andalucia$y75))
width_andalucia$x100 <- as.numeric(gsub(",", ".", width_andalucia$x100))
width_andalucia$y100 <- as.numeric(gsub(",", ".", width_andalucia$y100))

str(width_andalucia) # 123 obs. of  18 variables

width_and <- data.frame("cod" = c(width_andalucia$cod, width_andalucia$cod, width_andalucia$cod, width_andalucia$cod, width_andalucia$cod),
						"watercourse" = c(width_andalucia$watercourse, width_andalucia$watercourse, width_andalucia$watercourse, width_andalucia$watercourse, width_andalucia$watercourse),
						"xx" = c(width_andalucia$x0, width_andalucia$x25, width_andalucia$x50, width_andalucia$x75, width_andalucia$x100), 
						"yy" = c(width_andalucia$y0, width_andalucia$y25, width_andalucia$y50, width_andalucia$y75, width_andalucia$y100), 
						"width" = c (width_andalucia$width0, width_andalucia$width25, width_andalucia$width50, width_andalucia$width75, width_andalucia$width100))
width_and <- width_and%>%
		mutate(sta_id = 1:n())
summary(width_and) # 122 NAs in xx and yy
width_and <- na.omit(width_and) # 493 obs. of  5 variables
str(width_and) # 493 obs. of  7 variables

# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
width_and <- st_as_sf(width_and, coords = c("xx", "yy"), crs = 25830)
width_and <- st_transform(x = width_and, crs = 3035)

con <- sp_get_postgres_connection(	host = "localhost", 
									dbname = "eda2.3", 
									port = 5432, 
									user = "postgres", 
									password = passwordlocal,
									seconds_to_test = 30, 
									connection_tab = TRUE)
st_write(width_and, dsn = con, layer = "width_andalucia", overwrite = TRUE, append = FALSE)

# Move the table to spain schema from public
sqldf("ALTER TABLE public.width_andalucia SET SCHEMA spain;")
sqldf("ALTER TABLE spain.width_andalucia RENAME COLUMN geometry TO geom;")
sqldf("CREATE INDEX ON spain.width_andalucia USING gist (geom);")


#********************************************************************#
#    Calculate the strahler, shreeve and cumulated surface           #
#********************************************************************#
# SPAIN
# test with a subset of emu
rios_surf <- new('BaseEdaRiosRiversegments',
		baseODBC = "baseODBCrios",
		schema = "dbeel_rivers", 		
		table = "rn",
		prkey = "idsegment", 
		zonegeo = 'Spain',
		basin='CUENCAS INTERNAS PAIS VASCO',
		emu=as.character(NULL))
rios_surf  <- loaddb_all(rios_surf)

# small subset in the basque country to see how it goes
rios_surf_sub <- rios_surf
rios_surf_sub@data<-rios_surf_sub@data[rios_surf_sub@data$seaidsegment=='SP225814'&!is.na(rios_surf_sub@data$seaidsegment),]
# trial to understand pb in basque country
rios_surf_sub@data<-rios_surf_sub@data[rios_surf_sub@data$seaidsegment=='SP224731'&!is.na(rios_surf_sub@data$seaidsegment),]


rios_surf_sub<-stream_order(rios_surf_sub,silent=FALSE) # graphs are displayed
# All basque country
rios_surf<-stream_order(rios_surf,silent=FALSE)

# test with a subset of emu other
rios_surf <- new('BaseEdaRiosRiversegments',
		baseODBC = "baseODBCrios",
		schema = "dbeel_rivers", 		
		table = "rn",
		prkey = "idsegment", 
		zonegeo = 'Spain',
		basin='CUENCAS ATLANTICAS DE ANDALUCIA',
		emu=as.character(NULL))
rios_surf  <- loaddb_all(rios_surf)


rios_surf<-stream_order(rios_surf,silent=FALSE)


###########################""
# Function for Spain
###########################

# Creates a class for all rivers in Spain (no basins selected- no emu selected)
rios_surf <- new('BaseEdaRiosRiversegments',
		baseODBC = "baseODBCrios",
		schema = "dbeel_rivers", 		
		table = "rn",
		prkey = "idsegment", 
		zonegeo = 'Spain',
		basin=as.character(NULL),
		emu=as.character(NULL))
# Loads all the riversegments from spain including attributes
rios_surf  <- loaddb_all(rios_surf)#2.3 min
#  run the stream order method
rios_surf<-stream_order(rios_surf,silent=TRUE)
# extract a dataset with the columns idsegment, shreeve, strahler, surfacebvm2 (the cumulated surface upstream), and maximum distance source
export <- rios_surf@data[,c("idsegment","shreeve","strahler","surfacebvm2","distancesourcem")]
# save in a temporary table and update the database
sqldf("drop table if exists spain.c_temp")
sqldf("create table spain.c_temp as select * from export")
sqldf("update spain.rna set (shreeve,strahler, surfacebvm2,distancesourcem)= (c_temp.shreeve,c_temp.strahler,c_temp.surfacebvm2,c_temp.distancesourcem) from spain.c_temp
				where c_temp.idsegment=rna.idsegment")
#sqldf("update spain.rna set (shreeve,strahler, surfacebvm2)= (NULL,NULL,NULL)")

# See queries in dbeel.rivers to update segments

rios_surf <- new('BaseEdaRiosRiversegments',
		baseODBC = "baseODBCrios",
		schema = "dbeel_rivers", 		
		table = "rn",
		prkey = "idsegment", 
		zonegeo = 'Portugal',
		basin=as.character(NULL),
		emu=as.character(NULL))
rios_surf  <- loaddb_all(rios_surf)#1.2 min
rios_surf<-stream_order(rios_surf,silent=TRUE)
export <- rios_surf@data[,c("idsegment","shreeve","strahler","surfacebvm2","distancesourcem")]
sqldf("drop table if exists portugal.c_temp")
sqldf("create table portugal.c_temp as select * from export")
sqldf("update portugal.rna set (shreeve,strahler, surfacebvm2,distancesourcem)= (c_temp.shreeve,c_temp.strahler,c_temp.surfacebvm2,c_temp.distancesourcem) from portugal.c_temp
				where c_temp.idsegment=rna.idsegment")

# -----------debug------ there was a problem with frontier segments stepping in
# at several places along the river course, while correcting I made a mistake that
# I had a hard time to understand hence the code below which allowed to check
# to test why some idsegments are not working
# after loading to Qgis the downstream run stops, hard to know why
# the display is only done when immediately upstream from one of the segments
# loading only the basin of this idsegment, use silent = TRUE
# use c to continue the expression to the second upstream segment when browser() is called
# OK found the bug I had removed the line nonna.
rios_surf<-stream_order(rios_surf,checksegment='PT11784',silent=FALSE)

rios_surf <- new('BaseEdaRiosRiversegments',
		baseODBC = "baseODBCrios",
		schema = "dbeel_rivers", 		
		table = "rn",
		prkey = "idsegment", 
		zonegeo = 'Portugal',
		basin="Guadiana",
		emu=as.character(NULL))
rios_surf  <- loaddb_all(rios_surf)#1.2 min
rios_surf<-stream_order(rios_surf,silent=FALSE)

# function trial for france


rios_surf <- new('BaseEdaRiosRiversegments',
		baseODBC = "baseODBCrios",
		schema = "dbeel_rivers", 		
		table = "rn",
		prkey = "idsegment", 
		zonegeo = 'France',
		basin=as.character(NULL),
		emu=as.character(NULL))
rios_surf  <- loaddb_all(rios_surf)#1.4 min
rios_surf<-stream_order(rios_surf,silent=TRUE) # silent=TRUE to avoid the graphs
export <- rios_surf@data[,c("idsegment","shreeve","strahler","surfacebvm2","distancesourcem")]
sqldf("drop table if exists france.c_temp")
sqldf("create table france.c_temp as select * from export")
sqldf("update france.rna set (shreeve,strahler, surfacebvm2,distancesourcem)= (c_temp.shreeve,c_temp.strahler,c_temp.surfacebvm2,c_temp.distancesourcem) from france.c_temp
				where c_temp.idsegment=rna.idsegment")



#  correcting problems with river width and chaining.... running all again

rios_surf <- new('BaseEdaRiosRiversegments',
		baseODBC = "baseODBCrios",
		schema = "dbeel_rivers", 		
		table = "rn",
		prkey = "idsegment", 
		zonegeo = 'all',
		basin=as.character(NULL),
		emu=as.character(NULL)) 

rios_surf  <- loaddb_all(rios_surf)#1.3 min
rios_surf <- stream_order(rios_surf,silent=TRUE) # silent=TRUE to avoid the graphs










export <- rios_surf@data[,c("idsegment","shreeve","strahler","surfacebvm2","distancesourcem")]
sqldf("drop table if exists dbeel_rivers.c_temp")
sqldf("create table dbeel_rivers.c_temp as select * from export")
sqldf("SELECT addgeometrycolumn('dbeel_rivers','c_temp','geom',3035,'MultiLineString',2);")
sqldf("UPDATE dbeel_rivers.c_temp set geom=rn.geom from dbeel_rivers.rn where rn.idsegment=c_temp.idsegment;")

# voir script downstream_routing_correction.sql pour fin
sqldf("update france.rna set (shreeve,strahler,surfacebvm2,distancesourcem)=
 (c_temp.shreeve,c_temp.strahler,c_temp.surfacebvm2,c_temp.distancesourcem) from dbeel_rivers.c_temp
				where c_temp.idsegment=rna.idsegment")

sqldf("update spain.rna set (shreeve,strahler,surfacebvm2,distancesourcem)=
				(c_temp.shreeve,c_temp.strahler,c_temp.surfacebvm2,c_temp.distancesourcem) from dbeel_rivers.c_temp
				where c_temp.idsegment=rna.idsegment")

sqldf("update portugal.rna set (shreeve,strahler,surfacebvm2,distancesourcem)=
				(c_temp.shreeve,c_temp.strahler,c_temp.surfacebvm2,c_temp.distancesourcem) from dbeel_rivers.c_temp
				where c_temp.idsegment=rna.idsegment")



##################
# RECALCUL path et distance mer
##################

datafrontier <- sqldf("
WITH frontiersegments AS (
		SELECT idsegment FROM france.polygon_frontier_de_be_it po JOIN france.rn 
ON st_intersects(po.geom, rn.geom)
WHERE isfrontier)
SELECT DISTINCT ON (rn.idsegment) rn.idsegment, wso1_id, cum_len_sea as distanceseam, rn.idsegment as path FROM frontiersegments 
JOIN france.rn ON (rn.idsegment=frontiersegments.idsegment)
JOIN ccm21.riversegments ON ST_DWITHIN(riversegments.the_geom, rn.geom,1000)
ORDER BY idsegment, riversegments.the_geom<-> rn.geom")

rios_surf <- new('BaseEdaRiosRiversegments',
		baseODBC = "baseODBCrios",
		schema = "dbeel_rivers", 		
		table = "rn",
		prkey = "idsegment", 
		zonegeo = 'all',
		basin=as.character(NULL),
		emu=as.character(NULL)) 

rios_surf  <- loaddb_all(rios_surf)#1.3 min

rios_surf  <- distance_sea(rios_surf,datafrontier=datafrontier)
# rios_dist@data[which(rios_dist@data$gid=='160565'),] # Looking the gid of Guadiana that did not connected to gid "160585" (handmade with Qgis)
head(rios_surf@data$path)
datarios <- rios_surf@data[,c("idsegment","path","distanceseam")]


sqldf("drop table if exists dbeel_rivers.c_temp2")
sqldf("create table dbeel_rivers.c_temp2 as select * from datarios")
sqldf("SELECT addgeometrycolumn('dbeel_rivers','c_temp2','geom',3035,'MultiLineString',2);")
sqldf("UPDATE dbeel_rivers.c_temp2 set geom=rn.geom from dbeel_rivers.rn where rn.idsegment=c_temp2.idsegment;")

#problems with some path  (VERY LONG QUERY !!!)
sqldf("alter table dbeel_rivers.c_temp2 add column path2 ltree;
WITH problemlast as (select idsegment FROM dbeel_rivers.c_temp2
WHERE substring(path,length(path),length(path))='.')
UPDATE dbeel_rivers.c_temp2 set path=substring(path,1,length(path)-1) 
FROM problemlast WHERE problemlast.idsegment=c_temp2.idsegment; --120
UPDATE dbeel_rivers.c_temp2 set path2=text2ltree(path);")

sqldf("update france.rn set path=path2 from dbeel_rivers.c_temp2 	where c_temp2.idsegment=rn.idsegment")
sqldf("update spain.rn set path=path2 from dbeel_rivers.c_temp2 where c_temp2.idsegment=rn.idsegment")
sqldf("update portugal.rn set path=				path2 from dbeel_rivers.c_temp2 where c_temp2.idsegment=rn.idsegment")

sqldf("update france.rna set distanceseam=c_temp2.distanceseam from dbeel_rivers.c_temp2
				where c_temp2.idsegment=rna.idsegment")
sqldf("update spain.rna set distanceseam=	c_temp2.distanceseam from dbeel_rivers.c_temp2
				where c_temp2.idsegment=rna.idsegment")
sqldf("update portugal.rna set distanceseam=c_temp2.distanceseam from dbeel_rivers.c_temp2
				where c_temp2.idsegment=rna.idsegment")









# Name : analyseRiosDams.R
# Date : Date
# Author: cedric.briand
###############################################################################


#**********************************************************#
#     Downloading init (library & codes necessary)         #
#**********************************************************#

require("RPostgreSQL")
require("sqldf")
setwd("C:/workspace/EDA")
rivernetwork <- "RIOS"
source("EDACCM/init.r")


#**********************************************************#
#     Run this if you have worked on the dams !!!!! 
#     it will update the table joining riversegments and dams
#     necessary for the joining in the class below
#**********************************************************#
# Spain

sqldf("DROP TABLE IF EXISTS spain.join_obstruction_rn;
				CREATE TABLE spain.join_obstruction_rn as(				
				with projection as (	
				SELECT r.idsegment, 
				op_id,               						
				geom,
				st_distance(r.geom,d.the_geom) as distance ,
				1-ST_LineLocatePoint(ST_GeometryN(r.geom,1),ST_ClosestPoint(r.geom,d. the_geom)) AS position_ouvrage_segment
				
				FROM spain.rn r
				JOIn sudoang.dbeel_obstruction_place  d
				ON st_dwithin(r.geom, d.the_geom,0.01)
				order by idsegment, distance desc)
				SELECT distinct on (op_id) op_id, idsegment, position_ouvrage_segment  from projection
				);")
#Portugal
sqldf("
				DROP TABLE IF EXISTS portugal.join_obstruction_rn;
				CREATE TABLE portugal.join_obstruction_rn as(
				
				with projection as (	
				SELECT r.idsegment, 
				op_id,               						
				geom,
				st_distance(r.geom,d.the_geom) as distance,
				1-ST_LineLocatePoint(ST_GeometryN(r.geom,1),ST_ClosestPoint(r.geom,d. the_geom)) AS position_ouvrage_segment
				FROM portugal.rn r
				JOIN sudoang.dbeel_obstruction_place  d
				ON st_dwithin(r.geom, d.the_geom,0.01)
				order by idsegment, distance desc)
				SELECT distinct on (op_id) op_id, idsegment, position_ouvrage_segment from projection
				);")

# this should take --19649 18s
#**********************************************************#
#     Create class for dams to export to shiny             #
#**********************************************************#
DamsSpain <- new("BaseEdaDams", 
		baseODBC="baseODBCrios",
		zonegeo="Spain",
		joinschema="spain",
		jointable="join_obstruction_rn")
DamSpain <- loaddb(DamsSpain) 
save_to_maria(object=DamSpain, file="c:/temp/DamSpain.Rdata")

DamsPortugal <- new("BaseEdaDams", 
		baseODBC="baseODBCrios",
		zonegeo= 'Portugal',
		joinschema="portugal",
		jointable="join_obstruction_rn")
DamsPortugal <- loaddb(DamsPortugal)
save_to_maria(object=DamsPortugal, file="c:/temp/DamsPortugal.Rdata")

DamsPortugal <- new("BaseEdaDams", 
		baseODBC="baseODBCrios",
		zonegeo= 'Portugal',
		joinschema="portugal",
		jointable="join_obstruction_rn")
DamsPortugal <- loaddb(DamsPortugal) 
save_to_maria(object=DamsPortugal, file="c:/temp/DamsPortugal.Rdata")

DamsFrance <- new("BaseEdaDams", 
		baseODBC="baseODBCrios",
		zonegeo= 'France',
		joinschema="france",
		jointable="join_obstruction_rn")
DamsFrance <- loaddb(DamsFrance) 
save_to_maria(object=DamsFrance, file="c:/temp/DamsFrance.Rdata")


DamsAll <- new("BaseEdaDams", 
		baseODBC="baseODBCrios",
		zonegeo= 'all',
		joinschema="dbeel_rivers",
		jointable="join_obstruction_rn")
DamsAll <- loaddb(DamsAll) 
save_to_maria(object=DamsAll, file="c:/temp/DamsAll.Rdata")
save(DamsAll,file=c("c:/temp/DamsAll.Rdata"))

# comments
#load(file="c:/temp/DamSpain.Rdata")
#str(dams)
#load(file="c:/temp/DamsAll.Rdata")
#str(dams)

## Save dams Portugal to Teresa Portela
load(file="c:/temp/DamsPortugal.Rdata")
str(dams)
# make the UTM cols spatial (X/Easting/lon, Y/Northing/lat)
damsPortugal <- st_as_sf(dams, coords = c("X", "Y"), crs = 3035)
str(damsPortugal) ## 57 obs. of  13 variables
# Fish way type from code to name
# unique(as.factor(damsPortugal$fishway_type)) 		# 271  <NA> 280  274 
damsPortugal$fishway_type_name[damsPortugal$fishway_type=="271"] <-"Pool type"
damsPortugal$fishway_type_name[damsPortugal$fishway_type=="274"] <-"Fish lift"
damsPortugal$fishway_type_name[damsPortugal$fishway_type=="280"] <-"Sluice"
damsPortugal$fishway_type <- NULL
# Obstacle type from code to name
levels(as.factor(damsPortugal$ot_no_obstruction_type)) # "219" "291" "292"
damsPortugal$ot_no_obstruction_type <- as.factor(damsPortugal$ot_no_obstruction_type)
damsPortugal$ot_type<-NA
damsPortugal$ot_type[damsPortugal$ot_no_obstruction_type =="219"] <- "Physical obstruction (unkown)"
damsPortugal$ot_type[damsPortugal$ot_no_obstruction_type =="291"] <- "Dam"
damsPortugal$ot_type[damsPortugal$ot_no_obstruction_type =="292"] <- "Weir"
damsPortugal$ot_no_obstruction_type <- NULL
# Saving the shapefile -> be careful: getwd() = "C:/eclipse"
st_write(damsPortugal, "damsPortugal.shp", driver="ESRI Shapefile")


#**********************************************************#
#     Create class for dams  and rivers                    #
#**********************************************************#
# for emu either comment line (and ignore the argument) or put as.character(NULL)


dam_rios <- new("BaseEdaRiosRiversegmentsDam", 
		baseODBC = "baseODBCrios", # must be set in init length 1
		schema = "dbeel_rivers",
		table="rn",
		joinschema="spain",
		jointable="join_obstruction_rn",
		zonegeo="Spain", 
		emu=as.character(NULL),
		basin="ISLAS BALEARES", 
		prkey="idsegment")

dam_rios <- new("BaseEdaRiosRiversegmentsDam", 
		baseODBC = "baseODBCrios", # must be set in init length 1
		schema = "dbeel_rivers",
		table = "rn",
		joinschema = "spain",
		jointable = "join_obstruction_rn",
		zonegeo = "Spain", 
		emu = c("ES_Basq"),
		basin='CUENCAS INTERNAS PAIS VASCO',
		prkey = "idsegment")

dam_rios <- new("BaseEdaRiosRiversegmentsDam", 
		baseODBC = "baseODBCrios", # must be set in init length 1
		schema = "dbeel_rivers",
		table = "rn",
		joinschema = "spain",
		jointable = "join_obstruction_rn",
		zonegeo = "Spain", 
		emu = as.character(NULL),
		basin='CUENCAS ATLANTICAS DE ANDALUCIA',
		prkey = "idsegment")

dam_rios <- new("BaseEdaRiosRiversegmentsDam", 
		baseODBC = "baseODBCrios", # must be set in init length 1
		schema = "dbeel_rivers",
		table = "rn",
		joinschema = "spain",
		jointable = "join_obstruction_rn",
		zonegeo = "Spain", 
		emu = as.character(NULL),
		basin='DUERO',
		prkey = "idsegment")

dam_rios <- new("BaseEdaRiosRiversegmentsDam", 
		baseODBC = "baseODBCrios", # must be set in init length 1
		schema = "dbeel_rivers",
		table = "rn",
		joinschema = "portugal",
		jointable = "join_obstruction_rn",
		zonegeo = "Portugal", 
		emu = as.character(NULL),
		basin="Ribeiras do Oeste",
		prkey = "idsegment")

# object <- dam_rios # pour débug
dam_rios <- loaddb(dam_rios) 
dam_rios <-loadshp(dam_rios)
dam_rios <- cumulated_dam_impact(dam_rios, plot=TRUE, nstep=70, sleep=0.06)
map(dam_rios) # will plot in standard plot and using leaflet
# the following method asks for a validation in gwindows
# if you don't want to use it type ask=FALSE
import_column(dam_rios, columns=c("cs_height", "cs_nbdams"),columnsbase=c("cumheightdam","cumnbdam"))
import_column(dam_rios, columns=c("cs_height", "cs_nbdams"),
		columnsbase=c("cumheightdam","cumnbdam"),
		ask=FALSE) # 13s


### Portuguese and SPANISH basins:
#"Ancora e Ribeiras Costeiras", 
#"Arade", 
#"Ave", 
#"Cávado e Ribeiras Costeiras",
#"CEUTA", 
#"CUENCAS ATLANTICAS DE ANDALUCIA",
#"CUENCAS INTERNAS DE CATALUNA", 
#"CUENCAS INTERNAS PAIS VASCO",
#"CUENCAS MEDITERRANEAS DE ANDALUCIA", 
#"Douro", 
#"DUERO", 
#"EBRO", 
#"GALICIA-COSTA", 
#"GUADALQUIVIR", 
#"Guadiana", 
#"GUADIANA", 
#"ISLAS BALEARES", 
#"JUCAR", 
#"Leça e Ribeiras Costeiras",
#"Lima", "Lis e Ribeiras Costeiras", 
#"MELILLA",
#"MIAO-LIMIA", 
#"Minho",
#"Mira",
#"Mondego",
#"Neiva e Ribeiras Costeiras", 
#"NORTE",
#"Ribeiras do Alentejo", 
# "Ribeiras do Algarve", 
# "Ribeiras do Oeste", 
# "Sado",
# "SEGURA", 
# "TAJO",
# "Tejo",
# "Vouga e Ribeiras Costeiras"

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Ancora e Ribeiras Costeiras',
		mapleaflet=FALSE) # 0dams

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Arade') 

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Ave') 

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin=iconv("Cávado e Ribeiras Costeiras", "UTF8"))

# CEUTA in Morocco

doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin=iconv("CUENCAS ATLANTICAS DE ANDALUCIA", "UTF8")) # Warning messages (riversegments, RColorBrewer)

doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin="CUENCAS INTERNAS DE CATALUNA",
		nstep=200,
		frontier =FALSE,
		mapleaflet=FALSE,
		sleep=0) # Warning messages (All riversegments were not traveled check map)

doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin=c(iconv('CUENCAS INTERNAS PAIS VASCO', "UTF8"),"NORTE"),
		sleep=0,
		nstep=500,
		mapleaflet=FALSE)


doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin="CUENCAS MEDITERRANEAS DE ANDALUCIA", nstep=150,
		mapleaflet=FALSE) 
## Warning messages (riversegments, RColorBrewer)
## Message:
#) RS-DBI driver: (could not Retrieve the result : ERROR:  la sintaxis de entrada no es válida para el tipo numeric: «NULL»
#			LINE 1: ...beel_rivers.rna SET ("cumheightdam", "cumnbdam")=('NULL', 'N...
## In SQL: 2476 empty rows for cumnbdams and cumheightdam

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Douro', 
		mapleaflet=FALSE,
		nstep=500) 
# Warning messages (All riversegments were not traveled check map)
## Message:
# ) RS-DBI driver: (could not Retrieve the result : ERROR:  la sintaxis de entrada no es válida para el tipo numeric: «NULL»
# LINE 1: ...beel_rivers.rna SET ("cumheightdam", "cumnbdam")=('NULL', 'N...
## In SQL: 1056 empty rows for cumnbdams and cumheightdam


doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin="DUERO", 
		nstep=500,
		frontier =TRUE,
		mapleaflet=FALSE,
		sleep=0) #-- done


doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin='EBRO',
		nstep=800,
		frontier=FALSE, 
		mapleaflet=FALSE) 						# Warning messages (All riversegments were not traveled check map)

doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin='GALICIA-COSTA',
		mapleaflet=FALSE
)

doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin='GUADALQUIVIR',
		nstep=1000,
		sleep=0,
		mapleaflet=FALSE) 			
# Warning messages (All riversegments were not traveled check map)	
# Guadiana run first portugal then spain then portugal 	


# Guadiana run first portugal then spain then portugal 	

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Guadiana',
		sleep=0,
		nstep=300, 
		frontier=TRUE,
)
# too much sea idsegment

doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin='GUADIANA',
		frontier=TRUE,
		nstep=1000,
		sleep=0,
		mapleaflet=FALSE)    


doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin='ISLAS BALEARES')

#doall(zonegeo="Spain",
#	emu = as.character(NULL),
#	basin='JUCAR')

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin=iconv('Leça e Ribeiras Costeiras',"UTF8"))

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Lima')

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Lis e Ribeiras Costeiras', 
		map=FALSE)


# In Morocco: "MELILLA"

doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin='MIAO-LIMIA',
		sleep=0,
		nstep=500,
		mapleaflet=FALSE, 
		frontier=TRUE) # this is Minho

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Minho')

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Mira')

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Mondego')

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Neiva e Ribeiras Costeiras')


# done with pays vasco
#doall(zonegeo="Spain",
#		emu = as.character(NULL),
#		basin='NORTE',
#        sleep=0,
#        nstep=500,
#        map=FALSE)

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Ribeiras do Alentejo')

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Ribeiras do Algarve')

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Ribeiras do Oeste')

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Sado')

# no clear limit between JUCAR and SEGURA
doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin=c('SEGURA','JUCAR'),
		mapleaflet=FALSE)

doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin='TAJO',
		sleep=0,
		nstep=1000,
		frontier=TRUE, 
		mapleaflet=FALSE)

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Tejo',
		sleep=0,
		nstep=420,
		mapleaflet=FALSE)

doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin='TEST')

doall(zonegeo="Portugal",
		emu = as.character(NULL),
		basin='Vouga e Ribeiras Costeiras')

doall(zonegeo="Spain",
		emu = as.character(NULL),
		basin='NA')


# Test des cumuls aval

########################"
# chunk from FRANCE see Dams.Rmd
########################
# to debug the BaseEdaRiosRiversegmentDam method

dam_rios <- new("BaseEdaRiosRiversegmentsDam", 
		baseODBC = "baseODBCrios", # must be set in init length 1
		schema = "dbeel_rivers",
		table = "rn",
		join_obstruction_rn_downstream= "france.join_obstruction_rn_downstream",
		joinschema = "sudoang",
		jointable = "view_obstruction",
		zonegeo = "France",
		basin=as.character(NULL),
		prkey = "idsegment")
ddatawd <- paste0(datawd,"/report2.3/data/")
load(file=str_c(ddatawd,"rrp.Rdata")) # gg glm model
load(file=str_c(ddatawd,"dam_rios.Rdata"))
dam_rios<-cumulated_dam_impact2(dam_rios,predicted_height=rrp,columns=NULL, columnsbase=NULL)
dam_rios_p <- dam_rios
dam_rios_p <- save(dam_rios_p, file = str_c(ddatawd,"dam_rios_p.Rdata"))
#TODO how to deal with the frontier....
load(file=str_c(ddatawd,"dam_rios_p.Rdata"))

test = tidyr::pivot_longer(dam_rios_p@data, 
		cols=tidyr::ends_with("pps"),
		names_to = c("cs_heightpps"),
		values_to = "h",
		values_drop_na = TRUE)
x11()
ggplot(test)+geom_point(aes(x=distanceseam,y=h,color=cs_heightpps))


# sea idsegments for Gave de Pau, FR118671

x11()
ggplot(test[test$seaidsegment=="FR118671",])+geom_point(aes(x=distanceseam,y=h,color=cs_heightpps))

test = tidyr::pivot_longer(dam_rios_p@data, 
		cols=c("cs_height_10_n","cs_height_10_p","cs_height_10_pp","cs_height_10_pps"),
		names_to = c("cs_height10"),
		values_to = "h",
		values_drop_na = TRUE)

x11()
ggplot(test[test$seaidsegment=="FR118671",])+
		geom_point(aes(x=distanceseam/1000,y=h,color=cs_height10),size=0.5, alpha=0.5)

datadam <- dam_rios_p@data
datadam <- subset(datadam, 
		select=c("gid", "idsegment", "cumnbdam.y", "cs_height_10_n", "cs_height_08_n", "cs_height_12_n",
				"cs_height_15_n", "cumnbdamp", "cs_height_10_p", "cs_height_08_p", "cs_height_12_p", "cs_height_15_p",
				"cs_height_10_pp", "cs_height_08_pp", "cs_height_12_pp", "cs_height_15_pp", "cs_height_10_pps",
				"cs_height_08_pps", "cs_height_12_pps", "cs_height_15_pps" ))
datadam <- rename(datadam,"cumnbdam"="cumnbdam.y")

sqldf("DROP TABLE IF EXISTS france.rnadam")
sqldf("CREATE TABLE france.rnadam as select * from datadam")
sqldf("SELECT addgeometrycolumn('france','rnadam','geom',3035,'MultiLineString',2);
				ALTER TABLE france.rnadam add constraint c_pk_idsegment primary key (idsegment);
				CREATE index idxgeomrnadam on france.rnadam using GIST(geom);
				UPDATE france.rnadam set geom = rn.geom FROM france.rn WHERE rn.idsegment=rnadam.idsegment;") -- 114564

#  cumulated height transformed spain and portugal -----------------------------------


dam_rios <- new("BaseEdaRiosRiversegmentsDam", 
		baseODBC = "baseODBCrios", # must be set in init length 1
		schema = "dbeel_rivers",
		table = "rn",
		join_obstruction_rn_downstream= "spain.join_obstruction_rn_downstream",
		joinschema = "sudoang",
		jointable = "view_obstruction",
		zonegeo = "Spain",
		basin=as.character(NULL),
		prkey = "idsegment")
ddatawd <- paste0(datawd,"/report2.3/data/")
load(file=str_c(ddatawd,"rrp.Rdata")) # gg glm model
load(file=str_c(ddatawd,"dam_rios.Rdata"))
dam_rios<-cumulated_dam_impact2(dam_rios,predicted_height=rrp,columns=NULL, columnsbase=NULL)
dam_rios_p <- dam_rios
dam_rios_p <- save(dam_rios_p, file = str_c(ddatawd,"dam_rios_p.Rdata"))
#TODO how to deal with the frontier....
load(file=str_c(ddatawd,"dam_rios_p.Rdata"))



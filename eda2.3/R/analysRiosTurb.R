# @deprecated This script is also reproduced in Mortalite_turbine.Rmd
# 
# Author: cedricbriandgithub
###############################################################################


#**********************************************************#
#     Downloading init (library & codes necessary)         #
#**********************************************************#

require("RPostgreSQL")
require("sqldf")
setwd("C:/workspace/EDA")
source("EDACCM/init.r")
#options(warn =  -1)
options(sqldf.RPostgreSQL.user = "postgres", 
		sqldf.RPostgreSQL.password = passwordlocal,
		sqldf.RPostgreSQL.dbname = "eda2.3",
		sqldf.RPostgreSQL.host = "localhost",#  1.100.1.6
		sqldf.RPostgreSQL.port = 5432)
ddatawd <- paste0(datawd,"/report2.3/data/")


#**********************************************************#
# Projection for the whole dataset (FR+ SP + PT)           #
#**********************************************************#

# ONLY RUN THIS QUERY IF THE DATABASE HAS BEEN UPDATED
# see script dbeel_view_obstruction !!!!!!!!!!!!!!!!!!!!!!!!!!!
# sqldf("
# 				DROP TABLE IF EXISTS dbeel_rivers.join_obstruction_rn;
# 				CREATE TABLE dbeel_rivers.join_obstruction_rn as(
# 				with projection as (	
# 				SELECT r.idsegment, 
# 				op_id,               						
# 				geom,
# 				st_distance(r.geom,d.the_geom) as distance 
# 				FROM dbeel_rivers.rn r
# 				JOIN sudoang.dbeel_obstruction_place  d
# 				ON st_dwithin(r.geom, d.the_geom,0.01)
# 				order by idsegment, distance desc)
# 				SELECT distinct on (op_id) op_id, idsegment from projection
# 				)")
#**********************************************************#
# script to test the BaseEdaRiosRiversegmentsDamTurb Class                 #
#**********************************************************#

# loaddb method -------------------------------------------


#TODO  bug arguments join_obstruction_rn_downstream, joinschema, jointable cannot be passed down by initialize...
turb_rios <- new("BaseEdaRiosRiversegmentsDamTurb", 
		join_obstruction_rn_downstream = "france.join_obstruction_rn_downstream",
		joinschema = "sudoang",
		jointable = "view_obstruction",
		baseODBC = "baseODBCrios",
		schema= "dbeel_rivers",
		table = "rn",
		zonegeo = "France",
		prkey="idsegment")

# TODO recalculate proper middle class, the mean of a class is not in the middle #c(375,525,675,825)
turb_rios <- loaddb(turb_rios)




# extract dams on segments, the joining of dams and segment
# correspond to the segments where the dams have a projection (position_ouvrage_segment)

datadamjoinrn <- turb_rios@dam_rn_dwn[turb_rios@dam_rn_dwn$vecteurchemin==turb_rios@dam_rn_dwn$idsegmentsource,] # 84272
idsegment <- as.numeric(gsub('FR','',datadamjoinrn$idsegmentsource))
con <- DBI::dbConnect(drv = dbDriver("PostgreSQL"),
		host = options("sqldf.RPostgreSQL.host")[[1]],
		dbname= options("sqldf.RPostgreSQL.dbname")[[1]],
		user= options("sqldf.RPostgreSQL.user")[[1]],
		password= passwordlocal)
query <- glue::glue_sql('SELECT id_drain, "300_450","450_600","600_750", "750", total
				FROM rht.silver_production where id_drain in ({idsegment*})',.con=con)
dbDisconnect(con)
options(sqldf.RPostgreSQL.user = "postgres", 
		sqldf.RPostgreSQL.password = passwordlocal,
		sqldf.RPostgreSQL.dbname = "eda2.2",
		sqldf.RPostgreSQL.host = "localhost",#  1.100.1.6
		sqldf.RPostgreSQL.port = 5432)
upstream_productions <- sqldf(query)
upstream_productions$idsegment <- str_c("FR",upstream_productions$id_drain)
upstream_productions_dam<-merge(datadamjoinrn[,c("op_id","idsegmentsource")], upstream_productions,
		by.x="idsegmentsource",by.y="idsegment")
nrow(turb_rios@tablehppdbeel) # 5257
upstream_productions_dam$op_id <-toupper(upstream_productions_dam$op_id)
turb_rios@tablehppdbeel <- left_join(turb_rios@tablehppdbeel,upstream_productions_dam, by="op_id") # 4253
# those that do not join are in Spain
# calculate tablemortalitydam, tablemortalityturbine

# I have to reproduce what is done in the method to get the size structures
hpp_turb <- inner_join(turb_rios@tablehppdbeel, turb_rios@tableturbinedbeel, by=c("hpp_id"="turb_hpp_id"))
turb_rios <- turbine_mortality (	turb_rios,					
		size_table_eel= hpp_turb[,c("300_450","450_600","600_750","750")]/
				rowSums(hpp_turb[,c("300_450","450_600","600_750","750")]),
		middle_class_eel = c(0.375,0.525,0.675,0.825)
)

tablemortalitydam <-	turb_rios@tablemortalitydam
tablemortalityturbine <-	turb_rios@tablemortalityturbine
save(tablemortalitydam,tablemortalityturbine,file=str_c(ddatawd, "temp_table_mortalite.Rdata"))
write.table(tablemortalityturbine, file= str_c(ddatawd,"tablemortalityturbine.csv"),sep=";",row.names = FALSE)
save(hpp_turb,turb_rios, file=str_c(ddatawd,"turb_rios.Rdata"))
# TODO recalculate proper middle class, the mean of a class is not in the middle #c(375,525,675,825)
# TODO Once this is done adapt the parcours method to calculate mortalities for a set of Dams
# TODO Adapt the method to only load one class of dams and create outputs accordingly
# these along with the basin selection should come later on in the script (better to load everything and filter after=
# TODO Adapt plot method to produce graphs for outputs
# TODO Create a method to provide summary tables per dams
# TODO Find a way to deal with joined dams 



# --------------- Examples for presentation -------------------------
load(file=str_c(ddatawd, "temp_table_mortalite.Rdata"))

# ouvrages selectionnés


tablemortalityturbine[tablemortalityturbine$idsegment=='FR122044',] # ROE46186 VIDALOS

tablemortalityturbine[tablemortalityturbine$idsegment=='FR119203',] # ROE6827 Barrage EDF de CASTETARBES 

t1 <- tablemortalityturbine[tablemortalityturbine$idsegment=='FR122044',]
t1[,		
		c("diameter_mc",
		"turb_hpp_height",
		"turb_rotation_speed",
		"q_max_q_equipement",
		"q_vit_dia",
		"typ_turbine_calcul"),]
hpp_turb[hpp_turb$id_drain==122044,c("300_450","450_600","600_750","750")]


(res <- eel_mortality_allsize(
					size_table= hpp_turb[hpp_turb$id_drain==122044,c("300_450","450_600","600_750","750")]/
							rowSums(hpp_turb[hpp_turb$id_drain==122044,c("300_450","450_600","600_750","750")]),
					middle_class = c(0.375,0.525,0.675,0.825)	,
					Dr =  t1$diameter_mc,
					H = t1$turb_hpp_height,
					N = t1$turb_rotation_speed,
					Q = t1$q_max_q_equipement,
					QND=t1$q_vit_dia,
					typ = t1$typ_turbine_calcul,
					return_type="matrix"))

(res <- eel_mortality_allsize(
					size_table= hpp_turb[hpp_turb$id_drain==122044,c("300_450","450_600","600_750","750")]/
							rowSums(hpp_turb[hpp_turb$id_drain==122044,c("300_450","450_600","600_750","750")]),
					middle_class = c(0.375,0.525,0.675,0.825)	,
		Dr =  t1$diameter_mc,
		H = t1$turb_hpp_height,
		N = t1$turb_rotation_speed,
		Q = t1$q_max_q_equipement,
		QND=t1$q_vit_dia,
		typ = t1$typ_turbine_calcul,
		return_type="vector"))

# degradation


(res <- eel_mortality_allsize(
					size_table= hpp_turb[hpp_turb$id_drain==122044,c("300_450","450_600","600_750","750")]/
							rowSums(hpp_turb[hpp_turb$id_drain==122044,c("300_450","450_600","600_750","750")]),
					middle_class = c(0.375,0.525,0.675,0.825)	,
					Dr =  t1$diameter_mc,
					H = t1$turb_hpp_height,
					N = t1$turb_rotation_speed,
					Q = t1$q_max_q_equipement,
					QND="ND",
					typ = t1$typ_turbine_calcul,
					return_type="vector"))



(res <- eel_mortality_allsize(
					size_table= hpp_turb[hpp_turb$id_drain==122044,c("300_450","450_600","600_750","750")]/
							rowSums(hpp_turb[hpp_turb$id_drain==122044,c("300_450","450_600","600_750","750")]),
					middle_class = c(0.375,0.525,0.675,0.825)	,
					Dr =  t1$diameter_mc,
					H = t1$turb_hpp_height,
					N = t1$turb_rotation_speed,
					Q = t1$q_max_q_equipement,
					QND="QN",
					typ = t1$typ_turbine_calcul,
					return_type="vector"))

oldturb<-turb_rios
turb_rios<-oldturb
turb_rios@tableturbinedbeel <- turb_rios@tableturbinedbeel[
		turb_rios@tableturbinedbeel$turb_hpp_id%in%c('EC0AB364-4805-4877-9C16-BB61D1B56CF7','9051AE7B-E02C-45BE-AF9F-EE45120E727F'),]
turb_rios@tablehppdbeel <- turb_rios@tablehppdbeel[turb_rios@tablehppdbeel$turb_hpp_id%in% c('EC0AB364-4805-4877-9C16-BB61D1B56CF7','9051AE7B-E02C-45BE-AF9F-EE45120E727F'),]
turb_rios@tableturbinedbeel[,c("turb_diameter","turb_rotation_speed")]<-c(NA,NA)


turbine_mortality (	turb_rios,					
		size_table_eel= hpp_turb[hpp_turb$id_drain%in%c(122044,119203),c("300_450","450_600","600_750","750")]/
				rowSums(hpp_turb[hpp_turb$id_drain%in%c(122044,119203),c("300_450","450_600","600_750","750")]),
		middle_class_eel = c(0.375,0.525,0.675,0.825)	
)


# TODO Graphe des mortalités FRANCIS et KAPLAN en fonction des paramètres

############################"
# Récupération des débits classes
##############################
load(str_c(ddatawd,"turb_rios.Rdata")) # hpp_turb,turb_rios
turb_rios <- loaddbflow(turb_rios) # flow data loaded: 5257 lines


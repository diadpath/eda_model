# 
# Author: cedricbriandgithub
# script to calculate cumulated upstream dams height and compare to colonisation data
###############################################################################

#**********************************************************#
#     Downloading init (library & codes necessary)         #
#**********************************************************#

require("RPostgreSQL")
require("sqldf")
setwd("C:/workspace/EDA")
source("EDACCM/init.r")


#**********************************************************#
#     Run this if you have worked on the dams !!!!! 
#     it will update the table joining riversegments and dams
#     necessary for the joining in the class below
#**********************************************************#
# france : jointable
sqldf("DROP TABLE IF EXISTS france.join_geobs_rn;
CREATE TABLE france.join_geobs_rn as(
		with projection as (	
				SELECT r.idsegment, 
				cdobstecou as op_id,               						
				ref_position as the_geom,
				st_distance(r.geom,st_transform(d.ref_position,3035)) as distance 
FROM france.rn r
JOIn hauteur.haut_fr_4326  d
ON st_dwithin(r.geom, st_transform(d.ref_position,3035),300)
order by idsegment, distance desc)
SELECT distinct on (op_id) op_id, idsegment from projection);") # 66222



dam_rios <- new("BaseEdaRiosriversegmentsgeobs", 
		baseODBC = "baseODBCrios", # must be set in init length 1
		schema = "dbeel_rivers",
		table="rn",
		joinschema="france",
		jointable="join_geobs_rn",
		zonegeo="France", 
		emu=as.character(NULL),
		basin=as.character(NULL), 
		prkey="idsegment")
dam_rios <-loaddb2(dam_rios)
dam_rios <- cumulated_dam_impact(dam_rios)
datadam <-dam_rios@datadam 
sqldf("DROP TABLE IF EXISTS hauteur.resultat;")
sqldf("CREATE TABLE hauteur.resultat as select * from datadam;")

sqldf("CREATE table hauteur.resultatgeom as select 
rn_rna.*, nbdams,c_heightb,c_heightb08,c_heightb12,c_heightb15,c_heightb2,
c_heightp,c_heightp08,c_heightp12,c_heightp15,c_heightp2,
c_heightc,c_heightc08,c_heightc12,c_heightc15,c_heightc2,
cs_heightb,cs_heightb08,cs_heightb12,cs_heightb15,cs_heightb2,
cs_heightp,cs_heightp08,cs_heightp12,cs_heightp15,cs_heightp2,
cs_heightc,cs_heightc08,cs_heightc12,cs_heightc15,cs_heightc2,
cs_nbdams
 from hauteur.resultat
 JOIN france.rn_rna on resultat.idsegment=rn_rna.idsegment;")

sqldf("CREATE INDEX resultatgeomindex
  ON hauteur.resultatgeom
  USING gist
  (geom)");


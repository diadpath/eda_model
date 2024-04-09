-- Load excel-file with hydropower information
drop table if exists rawdata.hydropower;
create table rawdata.hydropower(
Namn VARCHAR,	
Ägare VARCHAR,	
NormalprodMWh DOUBLE PRECISION,	
EffektkW DOUBLE PRECISION,	
Omrid VARCHAR(3),
Byggt VARCHAR,
Nedlagt INT,
Aggregat INT,
Turbinlev VARCHAR,
Genlev VARCHAR,
Turbintyp VARCHAR,
Stationstyp VARCHAR,
Ombyggt VARCHAR,
Fallhm VARCHAR,
Reglerampm VARCHAR,
Vattenfm3s DOUBLE PRECISION,
Medelvm3s DOUBLE PRECISION,
Magasinmm3 DOUBLE PRECISION,
Vattendrag VARCHAR,
Ort VARCHAR,
Kommun VARCHAR,
Län VARCHAR,
"Lat" NUMERIC,
"Long" NUMERIC
);

copy rawdata.hydropower from 'C:\hydrografi_i_natverk\Vattenkraft\vattenkraft 2024-03-06.csv' (FORMAT 'csv', HEADER, delimiter ";", ENCODING 'WIN1252');


UPDATE svar_2016.flow_temp 
SET "Datum"=TO_DATE("Datum",'YYYY-MM')

ALTER TABLE svar_2016.flow_temp 
ALTER COLUMN "Datum" TYPE date using("Datum"::date);

DROP TABLE IF EXISTS svar_2016.omr_info;
CREATE TABLE svar_2016.omr_info(
Delavrinningsområdets INT,
AROID VARCHAR,
DARO_namn VARCHAR, 
HARO VARCHAR,
UtloppspunktSWEREF99 VARCHAR, 	
Area_km² DOUBLE PRECISION,
Regleringsamplitud_m DOUBLE PRECISION,	
Antal_dammanläggningar INT, 
Markanvändning_Sjö_och_vattendrag DOUBLE PRECISION,	
Markanvändning_Skog DOUBLE PRECISION,	
Markanvändning_Övrig_öppen_mark DOUBLE PRECISION,
Markanvändning_Fjäll DOUBLE PRECISION,
Markanvändning_Hygge DOUBLE PRECISION,
Markanvändning_Myrmark DOUBLE PRECISION,
Markanvändning_Jordbruksmark DOUBLE PRECISION,
Markanvändning_Urbant_inkl_dagvatten DOUBLE PRECISION,
Jordarter_Morän DOUBLE PRECISION,
Jordarter_Tunn_jord_och_kalt_berg DOUBLE PRECISION,
Jordarter_Torv DOUBLE PRECISION,	
Jordarter_Isälvsmaterial DOUBLE PRECISION,
Jordarter_Grovjord DOUBLE PRECISION,	
Jordarter_Silt DOUBLE PRECISION,
Jordarter_Finjord DOUBLE PRECISION,
Jordarter_Impermeabel DOUBLE PRECISION,
Jordarter_Sand_FAO_klass DOUBLE PRECISION,
Jordarter_Loamy_sand_FAO_klass DOUBLE PRECISION,	
Jordarter_Sandy_loam_FAO_klass DOUBLE PRECISION,	
Jordarter_Loam_FAO_klass DOUBLE PRECISION,	
Jordarter_Silt_loam_FAO_klass DOUBLE PRECISION,
Jordarter_Sandy_clay_loam_FAO_klass DOUBLE PRECISION,
Jordarter_Clay_loam_FAO_klass DOUBLE PRECISION,
Jordarter_Silty_clay_loam_FAO_klass DOUBLE PRECISION,
Jordarter_Silty_clay_FAO_klass DOUBLE PRECISION,
Jordarter_Clay DOUBLE PRECISION,
Jordarter_Sjö_och_vattendrag DOUBLE PRECISION,
Belastning_Enskilda_avlopp_Kväve_kg_år DOUBLE PRECISION,
Belastning_Enskilda_avlopp_Fosfor_kg_år DOUBLE PRECISION,
Belastning_Större_avloppsreningsverk_Kväve_kg_år VARCHAR,
Belastning_Större_avloppsreningsverk_Fosfor_kg_år VARCHAR,
Belastning_Mindre_avloppsreningsverk_Kväve_kg_år VARCHAR,
Belastning_Mindre_avloppsreningsverk_Fosfor_kg_år VARCHAR,
Belastning_Industri_Kväve_kg_år VARCHAR,
Belastning_Industri_Fosfor_kg_år VARCHAR,
Belastning_Fiskodling_Kväve_kg_år VARCHAR,
Belastning_Fiskodling_Fosfor_kg_år VARCHAR,
Belastning_Utanför_Sverige_Kväve_kg_år VARCHAR,
Belastning_Utanför_Sverige_Fosfor_kg_år VARCHAR
);

copy svar_2016.Omr_info from 'C:\hydrografi_i_natverk\DARO\Omr_info.csv' (FORMAT 'csv', HEADER, delimiter ";", ENCODING 'WIN1252');


-- Add geometry to table (these points are locations of hydropower buildings)
ALTER TABLE rawdata.hydropower 
  ADD geom geography(POINT,4326);

update rawdata.hydropower 
set 
geom = ST_SetSRID(ST_MakePoint("Long","Lat"),4326);



-- sweden.rna definition

-- Drop table

-- DROP TABLE sweden.rna;

/*
 Creation of the sweden.rna table 
 */

drop table if exists sweden.rna;
CREATE TABLE sweden.rna (
	CONSTRAINT c_pk_rnaidsegment PRIMARY KEY (idsegment)
)
INHERITS (dbeel_rivers.rna);
CREATE INDEX indexidsegmentrna ON sweden.rna USING btree (idsegment);
ALTER TABLE sweden.rna ADD CONSTRAINT c_fk_idsegment FOREIGN KEY (idsegment)
REFERENCES sweden.rn(idsegment) ON UPDATE CASCADE ON DELETE CASCADE;
/* TODO CREATE INDEXES ON TABLE rna
CREATE INDEX indexcountry ON sweden.rn USING btree (country);
CREATE INDEX indexidsegmentrrn ON sweden.rn USING btree (idsegment);
CREATE INDEX indexnextdownidsegmentrrn ON sweden.rn USING btree (nextdownidsegment);
CREATE INDEX indexsourcern ON sweden.rn USING btree (source);
CREATE INDEX indextargetrn ON sweden.rn USING btree (target);
CREATE INDEX rn_geom_ix ON sweden.rn USING gist (geom);
*/
-- Insert values of idsegments from table rn to table rna


INSERT INTO sweden.rna(idsegment) SELECT idsegment FROM sweden.rn;
-- Updated Rows 1458830

UPDATE sweden.rn SET seaidsegment = NULL;
UPDATE sweden.rn SET seaidsegment = idsegment WHERE issea ; --4957
UPDATE sweden.rn SET path= text2ltree(idsegment) WHERE issea ; --4957
SELECT path FROM  sweden.rn WHERE path  IS NOT NULL;
SELECT path FROM  sweden.rn WHERE issea;



-- update from the table created in R for path and distancesea
CREATE INDEX ON sweden.temp_rna_distance USING btree(idsegment);
UPDATE sweden.rn set path=temp_rna_distance.path::ltree FROM
sweden.temp_rna_distance WHERE temp_rna_distance.idsegment=rn.idsegment; --Updated Rows 1353007

UPDATE sweden.rna set distanceseam=temp_rna_distance.distanceseam::numeric FROM 
sweden.temp_rna_distance WHERE temp_rna_distance.idsegment=rna.idsegment; --Updated Rows  1353007

UPDATE sweden.rna set shreeve=temp_stream_order.shreeve FROM 
sweden.temp_stream_order WHERE temp_stream_order.idsegment=rna.idsegment; --Updated Rows  1353007

---------------------------
-- Obtain strahler order --
---------------------------
-- 
-- strahler order is found using BaseEdaRiosRiversegmentNondendritic method (temporary table div)

UPDATE sweden.rna set strahler=div.strahler FROM 
div WHERE rna.idsegment=div.id; --Updated Rows  1356492

-------------------------------
-- Obtain shreve river order --
-------------------------------
UPDATE sweden.rna set shreeve=s.shreve FROM 
shreve s WHERE rna.idsegment=s.idsegment; --Updated Rows  1356492

--------------------------------------------------------------------------------------------------
-- Obtain s.medianflowm3p, dis_m3_pmn_riveratlas, dis_m3_pmx_riveratlas, dis_m3_pyr_riveratlas, --
-- temperature, temperaturejan, temperaturejul, name=s.name                                     --
--------------------------------------------------------------------------------------------------
--
-- Here we add modelled data from SMHI(SHYPE-model) based on the SVAR_2016_8. These data
-- can be downloaded from SMHI and connected to a GIS layer representing Swedish sub basins. The GIS
-- layers are projected on the rivernetwork and data from each subbasin is integrated to the rna table 
--

CREATE TEMPORARY TABLE SMHI_data AS
WITH overlap AS ( -- find spatial overlap between rn and sub basins
SELECT r.idsegment, ST_Length(ST_Intersection(r.geom,st_transform(df.the_geom,3035))) overlap, df.aroid 
FROM sweden.rn r 
JOIN svar_2016."smhi_vatten:delavrinningsomraden_2016" df
ON ST_Intersects(r.geom,st_transform(df.the_geom,3035))
),
segmentid AS ( -- assign aroid to segments with largest spatial overlap between segment and sub basin
SELECT DISTINCT ON(idsegment) idsegment, o.aroid
FROM overlap o
ORDER BY o.idsegment, o.overlap DESC
),
medianflow AS ( -- median flow from SMHI data
SELECT "Aroid", PERCENTILE_CONT(0.5) WITHIN GROUP(ORDER BY "Total.stationskorrigerad.vattenföring") medianflowm3p 
FROM svar_2016.flow_temp ft 
GROUP BY "Aroid"
),
minflow AS ( -- minimum flow from SMHI data
SELECT "Aroid", min("Total.stationskorrigerad.vattenföring") dis_m3_pmn_riveratlas
FROM svar_2016.flow_temp ft 
GROUP BY "Aroid" 
),
maxflow AS ( -- maximum flow from SMHI data
SELECT "Aroid", max("Total.stationskorrigerad.vattenföring") dis_m3_pmx_riveratlas
FROM svar_2016.flow_temp ft 
GROUP BY "Aroid" 
),
avgflow AS ( -- mean flow from SMHI data
SELECT "Aroid", AVG("Total.stationskorrigerad.vattenföring") dis_m3_pyr_riveratlas
FROM svar_2016.flow_temp ft 
GROUP BY "Aroid" 
),
temperature AS ( -- average temperature from SMHI data
SELECT "Aroid", AVG("Vattendragstemperatur") temperature
FROM svar_2016.flow_temp ft 
GROUP BY "Aroid"
), 
temperaturejan AS ( -- average january temperature from SMHI data
SELECT "Aroid", AVG("Vattendragstemperatur") temperaturejan
FROM svar_2016.flow_temp ft 
WHERE EXTRACT('MONTH' FROM "Datum")=1
GROUP BY "Aroid"
),
temperaturejul AS ( -- average july temperature from SMHI data
SELECT "Aroid", AVG("Vattendragstemperatur") temperaturejul
FROM svar_2016.flow_temp ft 
WHERE EXTRACT('MONTH' FROM "Datum")=7
GROUP BY "Aroid"
)
SELECT s.idsegment, svd."name", svd.areal, svd.medhojd, svd.the_geom geom, medianflow.medianflowm3p, 
	   minflow.dis_m3_pmn_riveratlas, maxflow.dis_m3_pmx_riveratlas,
       avgflow.dis_m3_pyr_riveratlas, temperature.temperature, temperaturejan.temperaturejan,
       temperaturejul.temperaturejul, oi.*
FROM 
segmentid s
LEFT JOIN
svar_2016."smhi_vatten:delavrinningsomraden_2016" svd
ON s.aroid=svd.aroid
JOIN medianflow 
ON medianflow."Aroid"=svd.aroid
JOIN minflow
ON minflow."Aroid"=svd.aroid
JOIN maxflow
ON maxflow."Aroid"=svd.aroid
JOIN avgflow 
ON avgflow."Aroid"=svd.aroid
JOIN temperature
ON temperature."Aroid"=svd.aroid
JOIN temperaturejan
On temperaturejan."Aroid"=svd.aroid
JOIN temperaturejul
ON temperaturejul."Aroid"=svd.aroid
JOIN svar_2016.omr_info oi -- additional information on sub-basins from SMHI 
ON oi.aroid=svd.aroid;

UPDATE sweden.rna rna 
SET medianflowm3ps=s.medianflowm3p,
	dis_m3_pmn_riveratlas=s.dis_m3_pmn_riveratlas,
	dis_m3_pmx_riveratlas=s.dis_m3_pmx_riveratlas,
	dis_m3_pyr_riveratlas=s.dis_m3_pyr_riveratlas,
	temperature=s.temperature,
	temperaturejan=s.temperaturejan,
	temperaturejul=s.temperaturejul,
	name=s.name
FROM SMHI_data s
WHERE rna.idsegment =s.idsegment;

------------------
-- Obtain slope --
------------------

WITH srn AS(
SELECT *, st_endpoint(st_subdivide(st_transform(geom,3006))) geomend,  
st_startpoint(st_subdivide(st_transform(geom,3006))) geomstart
  FROM sweden.rn
  ),
slope AS(  
SELECT srn.idsegment, ST_Value(h1.rast, srn.geomstart) elevstart,
	   ST_Value(h2.rast, srn.geomend) elevend,
	   srn.lengthm,
	   CASE 
	   	WHEN 
	   	ST_Value(h1.rast, srn.geomstart) IS NOT NULL
	   	AND ST_Value(h2.rast, srn.geomend) IS NOT NULL
	   	AND srn.lengthm <> 0
	    THEN  
	    (ST_Value(h1.rast, srn.geomstart)-ST_Value(h2.rast, srn.geomend)) / srn.lengthm
	   END
	   slope
    FROM srn
   LEFT JOIN
  height h1
  ON 
  h1.rast && srn.geomstart
  INNER JOIN 
  height h2
  ON
  h2.rast && srn.geomend)
 UPDATE sweden.rna rna
SET slope=s.slope
FROM slope s
WHERE rna.idsegment=s.idsegment;

---------------------------------------
-- CReaate view with both rn and rna --
---------------------------------------

CREATE OR REPLACE VIEW sweden.rn_rna
AS SELECT rn.idsegment,
    rn.source,
    rn.target,
    rn.lengthm,
    rn.nextdownidsegment,
    rn.path,
    rn.isfrontier,
    rn.issource,
    rn.seaidsegment,
    rn.issea,
    rn.geom,
    rn.isendoreic,
    rn.isinternational,
    rn.country,
    rna.altitudem,
    rna.distanceseam,
    rna.distancesourcem,
    rna.cumnbdam,
    rna.medianflowm3ps,
    rna.surfaceunitbvm2,
    rna.surfacebvm2,
    rna.strahler,
    rna.shreeve,
    rna.codesea,
    rna.name,
    rna.pfafriver,
    rna.pfafsegment,
    rna.basin,
    rna.riverwidthm,
    rna.riverwidthmsource,
    rna.temperature,
    rna.temperaturejan,
    rna.temperaturejul,
    rna.wettedsurfacem2,
    rna.wettedsurfaceotherm2,
    rna.lengthriverm,
    rna.emu,
    rna.cumheightdam,
    rna.slope,
    rna.dis_m3_pyr_riveratlas,
    rna.dis_m3_pmn_riveratlas,
    rna.dis_m3_pmx_riveratlas,
    rna.drought,
    rna.drought_type_calc
   FROM sweden.rn
     JOIN sweden.rna ON rna.idsegment = rn.idsegment;


----------------------------------------
-- Assign basin to each river segment --
----------------------------------------


--- end of river basin update ------
------------------------------------
------------------------------------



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

-----------------------
-- Obtain river flow --
-----------------------
WITH overlap AS (
SELECT r.idsegment, ST_Length(ST_Intersection(r.geom,st_transform(df.the_geom,3035))) overlap, df.aroid 
FROM sweden.rn r 
JOIN svar_2016.daro_flow df
ON ST_Intersects(r.geom,st_transform(df.the_geom,3035))
)
SELECT DISTINCT ON(idsegment) idsegment
FROM overlap o
ORDER BY o.idsegment, overlap DESC;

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

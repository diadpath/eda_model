--------------------------------------
-- Load Swedish electrofishing data --
--------------------------------------
--
-- This script is used to load electrofishing data from SERS.
--
-- @ Torbjörn Säterberg(torbjorn.saterberg@slu.se) 221219 
--


-- Define table

-- make a table with rawdata retrieved from Joel Jansson Lst Jönköping
drop table if exists rawdata.SERS;
CREATE TABLE rawdata.SERS(
Län varchar(20),
Länskod smallint,
HARO_NR bigint,
Huvudavrinningsområde varchar(50),
Hflodomr bigint,
Biflnr varchar(20),
Vattendrag varchar(50),
xkoorvdr bigint,
ykoorvdr bigint,
Lokal varchar(50),
Lokalnr varchar(50),
RT90_X bigint,
RT90_Y bigint,
SWEREF99_TM_N bigint,
SWEREF99_TM_E bigint,
Fiskedatum date,
Syfte varchar(50),
artantal smallint,
Ål real,
Ålmax smallint,
Ålmin smallint,
Sanst real,
Lerst real,
Smsmörb real,
Ansvarig varchar(50),
Fabrikat varchar(50),
Aggregat varchar(10),
Volt smallint,
Strstyrk real,
Pulsfrek real,
Antutfis smallint,
Metod varchar(12),
Bredd real,
Langd real,
Lokalbre real,
"Area" real,
Avfiskbr char,
Medbredd real,
Medyta real,
Grumligh smallint,
Vtnfarg	smallint,
Maxdjup real,
Medeldju real,
Bottento smallint,
Substr1 varchar(10),
Substr2 varchar(10),
Substr3	varchar(10),
Vattenni char(3),
Vattenha char(4),
Vattente real,
Lufttemp real,
Ovegmang char(4),
Uvegmang char(4),
Uvegtyp char(4),
Narmiljo varchar(6),
Domtra1 varchar(8),
Domtra2	varchar(8),
Beskuggn smallint,
Vedivant real,
Vedivpar real,
Vandhind varchar(10),
Typavpop varchar(6),
Lokalvar smallint,
Kalkpave varchar(3),
Kalkdatu bigint,
Kalkntyp char(3),
Paverkt1 char(5),
Paverkt2 varchar(6),
Paverkt3 varchar(6),
Pastyrk1 smallint,
Pastyrk2 smallint,
Pastyrk3 smallint,
Elfiske_anmarkni varchar(500),
xkoorlok bigint,
ykoorlok bigint,
WGS84_Dec_N	real,
WGS84_Dec_E real,
ProvplatsID bigint,
StationsID	bigint,
EU_CD varchar(20),
MS_CD varchar(20),
SVAR_Ver varchar(10),
Kommunnr smallint,
Kommun varchar(20),
ÅR smallint,
MÅNAD smallint,
Hoh smallint,
Avriomrk varchar(10),
Andsjopr varchar(10),
Avstupp	real,
Avstner real,
mindistsj real,	
LUTNING_PROM real,
medtempar smallint,
MEDT_JULI real,
p_1	real,
p_2	real,
p_3 real,
p_4	real,
p_5 real,
p23_diff real
);

-- add data to table
COPY rawdata.SERS
FROM 'C:\hydrografi_i_natverk\Electrofishing_data\Elfiskeresultat_VIX_VIXmorf_20220121.csv'
(FORMAT CSV, HEADER TRUE, DELIMITER ';', ENCODING 'iso-8859-1')
;

-- add geometry 
alter table rawdata.sers 
add column geom geometry;

-- add an unique index
alter table rawdata.sers
add column 	id SERIAL PRIMARY key;

-- create geometry from numbers
with point_geometry as(
select id, ST_SetSRID(ST_MakePoint(rs.SWEREF99_TM_E, rs.SWEREF99_TM_N),3006) geom
from rawdata.sers rs)
update rawdata.sers rs2
set 
geom = point_geometry.geom
from point_geometry
where rs2.id=point_geometry.id;

-- add spatial index
CREATE INDEX sers_geom_ix ON rawdata.sers USING gist (geom);

-- Add columns idsegment(from sweden.rn) and snapped_geom(geometries snapped to the rivernetwork) to rawdata.sers table
alter table rawdata.sers 
add column snapped_geom geometry,
add column idsegment varchar(12);

-- find closest point in rivernetwork
with snapped_geom as ( 
select id, shortest_dist_point.idsegment, ST_Closestpoint(shortest_dist_point.geom, st_transform(rs.geom,3035)) snapped_geom
from rawdata.sers rs  
cross join lateral (
select 
geom, 
idsegment
from sweden.rn srn
order by st_transform(rs.geom,3035) <-> srn.geom
limit 1) shortest_dist_point)
update rawdata.sers rs2 
set 
snapped_geom = snapped_geom.snapped_geom, 
idsegment = snapped_geom.idsegment
from snapped_geom
where 
rs2.id = snapped_geom.id;  

select lokalbre=-9, bredd=-9, count(*)
from rawdata.sers s
group by lokalbre =-9, bredd=-9;



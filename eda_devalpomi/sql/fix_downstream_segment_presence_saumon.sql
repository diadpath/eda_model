SELECT presencesaumon, idsegment FROM france.rn_rna_rns WHERE idsegment IN (
SELECT dbeel_rivers.downstream_segments_rn('FR210139'));

BEGIN;
update  france.rns SET presencesaumon = 0 WHERE idsegment = 'FR210139' AND assessment_year = '2026'; --1
update  france.rns SET presencesaumon = 0 
WHERE idsegment IN (SELECT dbeel_rivers.downstream_segments_rn('FR210139'))
AND assessment_year = '2026'; --27
COMMIT; 

-- fix arroux
-- Les smolts de sont plus produits lors des repeuplement depuis plusieurs années.....
-- je mets à jour la dernière année


UPDATE france.rns SET presencesaumon = 2 WHERE idsegment IN (
SELECT idsegment FROM france.rn_rna_rne_rns WHERE name ILIKE '%arroux%' AND presencesaumon = 1)
AND assessment_year = '2026'; --26

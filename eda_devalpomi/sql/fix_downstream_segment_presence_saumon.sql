SELECT presencesaumon, idsegment FROM france.rn_rna_rns WHERE idsegment IN (
SELECT dbeel_rivers.downstream_segments_rn('FR210139'));

BEGIN;
update  france.rns SET presencesaumon = 0 WHERE idsegment = 'FR210139' AND assessment_year = '2026'; --1
update  france.rns SET presencesaumon = 0 
WHERE idsegment IN (SELECT dbeel_rivers.downstream_segments_rn('FR210139'))
AND assessment_year = '2026'; --27
COMMIT; 




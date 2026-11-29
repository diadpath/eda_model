SELECT * FROM montepomi.dbeel_obstruction_place o JOIN
montepomi.dbeel_physical_obstruction p 
ON    o.op_id=p.ob_op_id WHERE op_placename LIKE '%Arzal%'


SELECT * FROM sudoang.dbeel_physical_obstruction p 


select *
from montepomi.dbeel_obstruction_place
WHERE id_original in ('ROE106058','ROE88566')
DELETE FROM montepomi.dbeel_obstruction_place WHERE id_original in ('ROE106058','ROE88566');

select *
from montepomi.dbeel_obstruction_place
JOIN montepomi.dbeel_physical_obstruction ON ob_op_id = op_id 
JOIN montepomi.dbeel_hpp ON hpp_ob_id = ob_id 
JOIN montepomi.dbeel_turbine ON turb_hpp_id= hpp_id
WHERE id_original in ('ROE39720')
WHERE id_original in ('ROE39720')
WHERE id_original in ('ROE7547')


SELECT * FROM rnsnew
SELECT sum(prod_mod_pristine)*0.4 FROM rnsnew WHERE assessment_year = '2026'; --5 326 038
SELECT sum(prod_mod_actu)*0.4 FROM rnsnew WHERE assessment_year = '2026'; -- 1 839 652 
SELECT sum(prod_mod_hist)*0.4 FROM rnsnew WHERE assessment_year = '2026'; --326 239

SELECT DISTINCT assessment_year FROM france.rns # 2010 AND 2026

SELECT sum(prod_mod_hist) FROM france.rns WHERE assessment_year = '2026'; --1 331 753
SELECT sum(prod_mod_actu) FROM france.rns WHERE assessment_year = '2026'; -- 312 884


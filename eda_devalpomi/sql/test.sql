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

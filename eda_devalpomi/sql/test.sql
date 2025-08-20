SELECT * FROM montepomi.dbeel_obstruction_place o JOIN
montepomi.dbeel_physical_obstruction p 
ON    o.op_id=p.ob_op_id WHERE op_placename LIKE '%Arzal%'


SELECT * FROM sudoang.dbeel_physical_obstruction p 


select *
from montepomi.dbeel_obstruction_place
WHERE id_original in ('ROE106058','ROE88566')
DELETE FROM montepomi.dbeel_obstruction_place WHERE id_original in ('ROE106058','ROE88566');
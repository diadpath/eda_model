# Response curves for the delta-gamma model for BRITTANY river basin expressed in silver eel numbers
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

x11()
graph_silver_eel("elev_mean", "Altitude (m)", factor_yellow=1000, factor_silver=1)
x11()
graph_silver_eel("distance_sea", "Distance à la mer (km)", factor_yellow=1000, factor_silver=1)
x11()
graph_silver_eel("tjuil_moy", "Température maximale moyenne en juillet", factor_yellow=1000, factor_silver=1)
x11()
graph_silver_eel("cs_nbdams", "Nombre de barrages cumulés", factor_yellow=1000, factor_silver=1)
x11()
graph_silver_eel("p_up_urban", , "p_up_urban (%)",factor_yellow=1000, factor_silver=1)
x11()
graph_silver_eel("p_up_agricultural", "p_up_agricultural (%)", factor_yellow=1000, factor_silver=1)
x11()
graph_silver_eel("tjan_moy", "Température maximale moyenne en janvier", factor_yellow=1000, factor_silver=1)
x11()
graph_silver_eel("p_up_no_impact", "p_up_no_impact (%)", factor_yellow=1000, factor_silver=1, graph_side="left")

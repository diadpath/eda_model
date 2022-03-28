# Response curves for the delta-gamma model for BASQUE river basin expressed in silver eel numbers
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

# TTODO: fignoler les graph
# to display interval correctly
#graph_silver_eel est dans EDACCM\prediction_functions.R


x11()
graph_silver_eel(var_to_be_tested="cs_nbdams",name_to_display="Cumulative number of dams",factor_yellow=1000,factor_silver=1)
x11()
graph_silver_eel("distance_sea","Distance to the sea (km)",factor_yellow=1000,factor_silver=1)
x11()
graph_silver_eel("distance_source","Distance to the source (km)", factor_yellow=1000,factor_silver=1)

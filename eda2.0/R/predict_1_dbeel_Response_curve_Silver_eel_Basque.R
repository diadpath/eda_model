# Response curves for the delta-gamma model for BASQUE river basin expressed in silver eel numbers
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Laurent Beaulaton
###############################################################################


# TTODO: fignoler les graph
# to display interval correctly
#graph_silver_eel est dans prediction_functions.R


x11()
graph_silver_eel("cs_score", "cs_score", factor_yellow=1000, factor_silver=1)
x11()
graph_silver_eel("distance_sea", "Distance to the sea (km)", factor_yellow=1000, factor_silver=1)
x11()
graph_silver_eel("elev_mean", "Elevation (m)", factor_yellow=1000, factor_silver=1)
x11()
graph_silver_eel("p_up_no_impact", "p_up_no_impact (%)", factor_yellow=1000, factor_silver=1, graph_side="left")
x11()
graph_silver_eel("p_urban", factor_yellow=1000, factor_silver=1)
x11()
graph_silver_eel("rain_mean", factor_yellow=1000, factor_silver=1, graph_side="left")
x11()
graph_silver_eel("relative_distance", factor_yellow=1000, factor_silver=1)
x11()
graph_silver_eel("p_up_agricultural", factor_yellow=1000, factor_silver=1)

# Response curves for the delta-gamma model for BASQUE river basin expressed in silver eel numbers
#
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Laura
###############################################################################

# to display interval correctly
#graph_silver_eel est dans prediction_functions.R
source("prediction_functions.R")
# x11()
# dev.off()
# colnames(ccm)

jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/silver_dist_sea_",secteur,".jpeg",sep=""), width = 480, height = 480,quality=100)
graph_silver_eel("c_area", "Distance sea (Km)",  factor_yellow=1000, factor_silver=1)
dev.off()

jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/silver_dist_sea_",secteur,".jpeg",sep=""), width = 480, height = 480,quality=100)
graph_silver_eel("distance_sea", "Distance sea (Km)",  factor_yellow=1000, factor_silver=1)
dev.off()

jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/silver_dist_sea_",secteur,".jpeg",sep=""), width = 480, height = 480,quality=100)
graph_silver_eel("distance_sea", "Distance sea (Km)",  factor_yellow=1000, factor_silver=1)
dev.off()

jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/silver_d_source_",secteur,".jpeg",sep=""), width = 480, height = 480,quality=100)
graph_silver_eel("distance_source", "Distance from the source (Km)",  factor_yellow=1000, factor_silver=1)
dev.off()

jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/silver_rain_mean_",secteur,".jpeg",sep=""), width = 480, height = 480,quality=100)
graph_silver_eel("rain_mean", "Rain mean (mm)", factor_yellow=1000, factor_silver=1, graph_side="left")
dev.off()

jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/silver_elev_mean_",secteur,".jpeg",sep=""), width = 480, height = 480,quality=100)
graph_silver_eel("elev_mean", "Elevation (m)", factor_yellow=1000, factor_silver=1)
dev.off()

jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/silver_elev_mean_",secteur,".jpeg",sep=""), width = 480, height = 480,quality=100)
graph_silver_eel("temp_mean", "Temperature (°C)", factor_yellow=1000, factor_silver=1)
dev.off()

jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/silver_cs_height_",secteur,".jpeg",sep=""), width = 480, height = 480,quality=100)
graph_silver_eel("cs_height", "cumulate dams height (m)", factor_yellow=1000, factor_silver=1)
dev.off()

length(ccm$nb_eel_per_segment) 

# x11()
# dev.off()

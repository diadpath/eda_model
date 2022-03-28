# I'm continuing this but I'm happy a trial version was already developped.
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################
# lancer au moins jusqu'à deux .... analyse1...
# the method is in BaseEdaCCMriversegmentsdbeel class
bd_map<-new("BaseEdaCCMriversegmentsbdmap",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="France",
		joinschema="bd_map",
		jointable="bdmap_ccm_final",
		traveled_segments=vector())
bd_map@databdmap<-ers_full 
#Il not using loadb as at this step of the program, analyse8... some calculations have already been done, 
# and the calculation of stations  was done differently in the ccm and in the bd_map. 
# In the ccm it takes account of the projection problem etc...
bd_map@data<-ccm # at this step of the program, ccm corresponds to ccm@data
dubs<-distance_upstream_between_stations(bd_map,silent=FALSE)
save(dubs, file=str_c(datawd,"/dataEDAccm/dubs.Rdata"))
#list with "listdist"=listdist,"no station upstream"=length(listdist2),"distances upstream"=vecteurdist
dist<-abs(dubs$"distances upstream")
hist(dist,breaks=300)
median(dist) # 163.25 # 5% 6.33 
quantile(dist)
#		0%     25%     50%     75%    100% 
#		0.000  53.600 163.250 329.405 900.590 
#		5% 
#		6.33 
min(dist[dist>0])# 0.01
length(dist[dist>0&dist<1]) # 277 3% des stations à moins de 1 km
dubs$"no station upstream" # 3572/8164 # 44% stations with no distance upstream
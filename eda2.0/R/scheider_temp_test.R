# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################



source("EDACCM/init.r")
#########################"
# chargement des données
############################
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments_bretagne",
		prkey="gid",
		zonegeo="Bretagne")
ccm<-loaddb(ccm)
ccm1<-stream_order(ccm,silent=FALSE) # calculates shreeve stream order
import_column(ccm1,newcolumn="shree",newcolumntype="numeric",display=FALSE)

ex(ccm1@data[,c("wso1_id","wso_id","nextdownid","gid","pfafstette","strahler","shree","flowingshree")])
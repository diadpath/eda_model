# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################


data<-ccm@data
data<-data[order(data$wso_id,data$pfafstette),]
head(data)

Ndata<-dim(data)[1]
shreve<-rep(0,Ndata)
data$shreve<-shreve

for(j in as.numeric(levels(as.factor(data$wso_id)))){
	for(i in 1:length(data$wso_id[data$wso_id==j])){
		if(data$pfafstette[data$wso_id==j][i]<max(data$pfafstette[data$wso_id==j])){
			data$shreve[data$wso_id==j][i]<-sum(data$strahler[data$wso_id==j][i:length(data$wso_id[data$wso_id==j])]==1)
		}
		if(data$strahler[data$wso_id==j][i]==1){
			data$shreve[data$wso_id==j][i]<-1
		}
	}
}
data

select * from ccm21.upstream_segments


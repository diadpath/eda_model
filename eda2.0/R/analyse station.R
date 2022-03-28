# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#Etude des stations
#..............................................................................

Ndata<-dim(ers)[1]
Num1<-max(ers$gid)
for(i in 1:Ndata){
	Num1[i]<-which(ers$gid[i]==ers$gid[!(duplicated(ers$gid))])
}
ers$Num1<-Num1


SI2<-rep(0,Ndata)
for(i in 1:Ndata){
	SI2[i]<-table(ers$Num1)[[ers$Num1[i]]]
}	
ers$SI2<-SI2

OK<-rep(0,Ndata)
for(i in 1:Ndata){
	if(ers$SI[i]==ers$SI2[i]){
		OK[i]<-1
	}
}
ers$OK<-OK

for(i in levels(as.factor(ers$st_codecsp))){
	if(ers$SI[i]>=2)
		if(max(ers$op_cs_largeurlameeau[ers$st_codecsp==i],na.rm=T)-min(ers$op_cs_largeurlameeau[ers$st_codecsp==i],na.rm=T)>=20)
	print(max(ers$op_cs_largeurlameeau[ers$st_codecsp==i],na.rm=T)-min(ers$op_cs_largeurlameeau[ers$st_codecsp==i],na.rm=T))
		print(ers$st_codecsp)
	x11()
	boxplot(ers$op_cs_largeurlameeau[ers$st_codecsp==i],main=i)
}


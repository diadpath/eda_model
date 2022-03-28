# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

Ndata<-dim(simple)[1]
Suivi<-rep(0,Ndata)

CompteSuivi<-rep(0,max(simple$st_codecsp))

for(i in 1:Ndata){
	CompteSuivi[simple$st_codecsp[i]]<-CompteSuivi[simple$st_codecsp[i]]+1
}
for(i in 1:Ndata){
	Suivi[i]<-CompteSuivi[simple$st_codecsp[i]]
}

simple$Suivi<-Suivi

AnneeSuivi<-matrix(0,max(simple$st_codecspN.Placette),Nyear)

for(i in 1:Ndata){
	if(DataTot$Année[i]==2001) j<-1
	if(DataTot$Année[i]==2002) j<-2
	if(DataTot$Année[i]==2003) j<-3
	if(DataTot$Année[i]==2004) j<-4
	if(DataTot$Année[i]==2005) j<-5
	if(DataTot$Année[i]==2006) j<-6
	if(DataTot$Année[i]==2007) j<-7
	if(DataTot$Année[i]==2008) j<-8
	AnneeSuivi[DataTot$N.Placette[i],j]<-AnneeSuivi[DataTot$N.Placette[i],j]+1
}

summary(as.factor(DataTot$Suivi))


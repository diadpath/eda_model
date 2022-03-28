# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################


upcatchclas<-rep(1,dim(ers)[1])
for(in 1:dim(ers)[1]){
	if(ers$up_catchment_area[i]>=20) 
	upcatchclas[i]<-1
if(ers$up_catchment_area[i]>=40) 
	upcatchclas[i]<-2
if(ers$up_catchment_area[i]>=60) 
	upcatchclas[i]<-3
if(ers$up_catchment_area[i]>=80) 
	upcatchclas[i]<-4
if(ers$up_catchment_area[i]>=100) 
	upcatchclas[i]<-5
if(ers$up_catchment_area[i]>=150) 
	upcatchclas[i]<-6
if(ers$up_catchment_area[i]>=200) 
	upcatchclas[i]<-7
if(ers$up_catchment_area[i]>=250) 
	upcatchclas[i]<-7
if(ers$up_catchment_area[i]>=300) 
	upcatchclas[i]<-8
if(ers$up_catchment_area[i]>=400) 
	upcatchclas[i]<-9
if(ers$up_catchment_area[i]>=500) 
	upcatchclas[i]<-10
if(ers$up_catchment_area[i]>=600) 
	upcatchclas[i]<-11
if(ers$up_catchment_area[i]>=700) 
	upcatchclas[i]<-12
if(ers$up_catchment_area[i]>=800) 
	upcatchclas[i]<-13
if(ers$up_catchment_area[i]>=900) 
	upcatchclas[i]<-14
if(ers$up_catchment_area[i]>=1000) 
	upcatchclas[i]<-15
}


ers$upcatchclass<-levesl(cut(ers$up_catchment_area,breaks=c(0,1,20,40,60,80,100,200,300,400,500,600,700,800,900,1000,2000,3000,40000)))


tapply(ers_full$op_cs_largeurlameeau,list(ers_full$uga,ers_full$strahler),sd,na.rm=T)
tapply(ers_full$up_area,list(ers_full$uga,ers_full$strahler),sd,na.rm=T)
tapply(ers_full$up_area,list(ers_full$uga,ers_full$strahler),mean,na.rm=T)
table(ers0$uga,ers0$strahler)

/tapply(ers_full$op_cs_largeurlameeau,ers_full$st_codecsp,mean,na.rm=T)

tapply(ers_full$op_cs_largeurlameeau,ers_full$uga&ers_full$strahler,sd,na.rm=T)/tapply(ers_full$op_cs_largeurlameeau,ers_full$st_codecsp,mean,na.rm=T)



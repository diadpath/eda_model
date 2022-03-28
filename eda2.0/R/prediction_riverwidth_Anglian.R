# River width for Anglian EMU based on a raster layer
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#Data extracted from a raster file are in the ccm in anglian_width

summary(ccm$anglian_width)  #80 wso1_id without a river width
dim(ccm)
dim(ers)

#ccmWidth<-ccm[,c("wso1_id","anglian_width")]
#
#ers1<-merge(ers,ccmWidth,by.x="wso1_id",all.y=F,all.x=T)
#
#ers[ers$wso1_id=="115487",c("d","annee")]
#ers1[ers1$wso1_id=="115487",c("d","annee","anglian_width")]
#
#library(sqldf)
#ers1<-sqldf('select e.*, anglian_width, cw.wso1_id  from ers e left join ccmWidth cw on e.wso1_id=cw.wso1_id')
#ers1<-sqldf('select e.*, anglian_width from ers e, ccmWidth cw where cw.wso1_id=e.wso1_id')


Ndata<-dim(ers)[1]
a_width<-rep(0,Ndata)
for (i in 1:Ndata){
	if(ers$wso1_id[i]%in%ccm$wso1_id)
	a_width[i]<-as.numeric(ccm[which(ccm$wso1_id%in%ers$wso1_id[i]),"anglian_width"])
}

ers$a_width<-a_width

#lm(ers1$a_width~ers1$ef_wetted_area+ers1$up_area)
#plot(lm(ers1$anglian_width~ers1$ef_wetted_area+ers1$up_area))


lm1<-lm(log(anglian_width)~shree+elev_mean+up_area+wso_id, data=ccm[!is.na(ccm$anglian_width),])
pred.lm1<-exp(predict.lm(lm1,newdata=ccm[!is.na(ccm$anglian_width),],type="response"))
plot(pred.lm1~ccm[!is.na(ccm$anglian_width),"anglian_width"])
pred.ers<-exp(predict.lm(lm1,newdata=ers[is.na(ers$a_width),],type="response"))

ers$a_width[is.na(ers$a_width)]<-pred.ers

pred.ccm<-exp(predict.lm(lm1,newdata=ccm[is.na(ccm$anglian_width),],type="response"))
ccm$anglian_width[is.na(ccm$anglian_width)]<-pred.ccm

ccm$riverarea<-ccm$anglian_width*ccm$shape_leng #-->m²
ccm$riverareakm<-(ccm$anglian_width*ccm$shape_leng)/10^6   #(riverwidth (m) * shape_leng (m))/10^6 -->km²
#Nb of eel per segment for 100m². oui dans analyse21 data extraction....;
ccm$nb_eel_per_segment<-ccm$pred_d/100*ccm$riverarea # c'est des nombres eel.m-2*m2 * =>eel
#ccm$nb_eel_per_segment<-ccm$pred_d*ccm$pred_mpa*ccm$riverareakm/(100/10^6) #-->100m²
print("total number of yellow eel")
print(sum(ccm$nb_eel_per_segment,na.rm=T)) # 317903

#Total number of silver eel= total number of yellow eel * 
print("total number of silver eel")
N0<-sum(ccm$nb_eel_per_segment,na.rm=T)*0.05
print(N0) # 4 848 196
N0*wsilver
print("total water surface (km²)")
#print(sum(ccm$riverarea)/10^6) # water surface area in km2
print(sum(ccm$riverareakm)) #déjà en km²
print("number of silver eel per 100 m²")
print(100*sum(ccm$nb_eel_per_segment)*0.05/sum(ccm$riverarea)) # 0.33 anguille argentée pour 100 m²
print("number of yellow eel per 100 m²")
print(100*sum(ccm$nb_eel_per_segment)/sum(ccm$riverarea))  # 6.6 anguille jaune / 100 m² densite moyenne predite

(B0<-N0*wsilver)

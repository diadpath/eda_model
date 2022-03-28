#River width for Basque EMU based on Adour river width model
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################


##############################################
# LARGEURS DE COURS D'EAU
##############################################

# see analyse_92_river_width_computation_emu_model.R line 31 for basque country
# loading prediction model for france  (width km)
load(file=str_c(datawd,"/dataEDAccm/predictions/riverwidthmodel",".Rdata")) # 
# loads lm_rw linear model for river width and ers_station
ccm1<-ccm
ccm1$uga<-"Adour" 

# They didn't have the width of the Oria river, so they assume 
# that the Adour is really close and it could be similar and they use these data
# river with ~ upstream area (Adour) + shreve order (Adour) for each river segment. 
# El código para seleccionar el mejor modelo lineal para el adour está en analyse_92_river_width...R
# Podemos intentar nosotros meter los datos reales del CCM para el Oria

ccm1<-ccm1[,c("up_area","uga","shree")]  #up_area km²
ccm1$uga<-as.factor(ccm1$uga)
levels(ccm1$uga)<-levels(ers_station$uga)
ccm$riverwidth<-exp(predict(lm_rw,newdata=ccm1,type="response"))  # riverwidth (m). 
# AS we have the lengths also from the CCM we can calculate the total area of each segment.
ccm$riverarea<-ccm$riverwidth*ccm$shape_leng #-->m²
ccm$riverareakm<-(ccm$riverwidth*ccm$shape_leng)/10^6   #(riverwidth (m) * shape_leng (m))/10^6 -->km²

#Nb of eel per segment for 100m² ??  This is not fixed for all the countries, 
# so perhaps we will need to change it depending on the requirements of the plans.
ccm$nb_eel_per_segment<-ccm$pred_d*ccm$pred_mpa*ccm$riverarea/100 #-->100m²
print("total number of yellow eel")
print(sum(ccm$nb_eel_per_segment,na.rm=T)) # 1195163
#Total number of silver eel= total number of yellow eel = Ncurrent
print("total number of silver eel")
print(sum(ccm$nb_eel_per_segment,na.rm=T)*0.05) # 59758.14
# 0.05 is the conversion factor to calcular the silver eel population based on the data we get for yellow eel. 
# We always assume that 5% of yellow eel will be transformed in silver eel.
print("total water surface (km²)") #11.56
print(sum(ccm$riverareakm)) # en km²
print("number of silver eel per 100 m²")
print(100*sum(ccm$nb_eel_per_segment)*0.05/sum(ccm$riverarea)) # 0.517 anguille argentée pour 100 m²
print("number of yellow eel per 100 m²")
print(100*sum(ccm$nb_eel_per_segment)/sum(ccm$riverarea))  # 10.34 anguille jaune / 100 m² densite moyenne predite


load(file=str_c(datawd,"/dataEDAccm/basquebasins",".Rdata"))
bb<-basquebasins@data
SEBasin<-array(0,c(length(levels(as.factor(bb$unidad_hid[bb$emp==1]))),5))
colnames(SEBasin)<-c("Basin","Nb_YE","Nb_SE","Water_surface","Nb_YE/100m2")
for(i in 1:length(levels(as.factor(bb$unidad_hid[bb$emp==1])))){
	SEBasin[i,1]<-levels(as.factor(bb$unidad_hid[bb$emp==1]))[i]
	SEBasin[i,2]<-round(sum(ccm$nb_eel_per_segment[ccm$wso1_id%in%bb$wso1_id[bb$unidad_hid==SEBasin[i,1]]],na.rm=T),0)
	SEBasin[i,3]<-round(sum(ccm$nb_eel_per_segment[ccm$wso1_id%in%bb$wso1_id[bb$unidad_hid==SEBasin[i,1]]],na.rm=T)*0.05,0)
	SEBasin[i,4]<-round(sum(ccm$riverareakm[ccm$wso1_id%in%bb$wso1_id[bb$unidad_hid==SEBasin[i,1]]]),3)
	SEBasin[i,5]<-round(100*sum(ccm$nb_eel_per_segment[ccm$wso1_id%in%bb$wso1_id[bb$unidad_hid==SEBasin[i,1]]])/sum(ccm$riverarea[ccm$wso1_id%in%bb$wso1_id[bb$unidad_hid==SEBasin[i,1]]]),3)
}
SEBasin<-as.data.frame(SEBasin)
SEBasin
write.table(SEBasin,file=paste(datawd,"/dataEDAccm/SEBasin.csv",sep=""),sep=";",row.names=F,col.names=T)


#Total number of silver eel= total number of yellow eel = Ncurrent for the river basin wso_id=291493
print(paste("total number of silver eel","for wso_id=291493",sep=" "))
print(sum(ccm$nb_eel_per_segment[ccm$wso_id=="421065"],na.rm=T)*0.05) # 4032.925
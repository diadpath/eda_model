# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################


#..................................................................................................
#Analyse en composante principales ACP

library(ade4)
library(MASS)


#Selection des stations (un code unique)
dim(ers)
ersd<-ers[!duplicated(ers$st_id),]

#ACP7 (select=7) Corine Land Cover
x11();par(mar=c(9,3,2,2));boxplot(ersd[,c("p_art_11_13","p_art_14","p_arable_21",
						"p_pasture_23","p_hetagr_24","p_forest_31","p_permcrop_22",
						"p_natural_32_33","p_wetlands_4","p_inwat_51",
						"p_up_arable_21","p_up_permcrop_22",
						"p_up_pasture_23","p_up_hetagr_24","p_up_forest_31",
						"p_up_natural_32_33","p_up_wetlands_4","p_up_inwat_51",
						"p_urban","p_up_urban","p_agricultural","p_up_no_impact","p_unimpact")],las=2)

x11();par(mar=c(9,3,2,2));boxplot(ersd[,c("p_urban","p_agricultural","p_no_impact","p_wet","p_up_urban","p_up_agricultural","p_up_no_impact","p_unimpact")],las=2)
summary(ersd[,c("p_urban","p_agricultural","p_no_impact","p_wet","p_up_urban","p_up_agricultural",
						"p_up_no_impact","p_unimpact")],digits=8)

#Calcul des rangs

Sui<-tapply(ersd$p_art_11_13,ersd$p_art_11_13,sum)
Sui<-data.frame(p_art_11_13=names(Sui),Sui=(1:length(Sui)))
p_art_11_131<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_art_11_13[i])){
	p_art_11_131[i]<-which(ersd$p_art_11_13[i]==Sui$p_art_11_13)
}}
ersd$p_art_11_13<-p_art_11_131

Sui<-tapply(ersd$p_up_art_11_13,ersd$p_up_art_11_13,sum)
Sui<-data.frame(p_up_art_11_13=names(Sui),Sui=(1:length(Sui)))
p_up_art_11_131<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_art_11_13[i])){
	p_up_art_11_131[i]<-which(ersd$p_up_art_11_13[i]==Sui$p_up_art_11_13)
}}
ersd$p_up_art_11_13<-p_up_art_11_131

Sui<-tapply(ersd$p_art_14,ersd$p_art_14,sum)
Sui<-data.frame(p_art_14=names(Sui),Sui=(1:length(Sui)))
p_art_141<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_art_14[i])){
	p_art_141[i]<-which(ersd$p_art_14[i]==Sui$p_art_14)
}}
ersd$p_art_14<-p_art_141

Sui<-tapply(ersd$p_up_art_14,ersd$p_up_art_14,sum)
Sui<-data.frame(p_up_art_14=names(Sui),Sui=(1:length(Sui)))
p_up_art_141<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_art_14[i])){
	p_up_art_141[i]<-which(ersd$p_up_art_14[i]==Sui$p_up_art_14)
}}
ersd$p_up_art_14<-p_up_art_141

Sui<-tapply(ersd$p_arable_21,ersd$p_arable_21,sum)
Sui<-data.frame(p_arable_21=names(Sui),Sui=(1:length(Sui)))
p_arable_211<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_arable_21[i])){
	p_arable_211[i]<-which(ersd$p_arable_21[i]==Sui$p_arable_21)
}}
ersd$p_arable_21<-p_arable_211

Sui<-tapply(ersd$p_up_arable_21,ersd$p_up_arable_21,sum)
Sui<-data.frame(p_up_arable_21=names(Sui),Sui=(1:length(Sui)))
p_up_arable_211<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_arable_21[i])){
	p_up_arable_211[i]<-which(ersd$p_up_arable_21[i]==Sui$p_up_arable_21)
}}
ersd$p_up_arable_21<-p_up_arable_211

Sui<-tapply(ersd$p_pasture_23,ersd$p_pasture_23,sum)
Sui<-data.frame(p_pasture_23=names(Sui),Sui=(1:length(Sui)))
p_pasture_231<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_pasture_23[i])){
	p_pasture_231[i]<-which(ersd$p_pasture_23[i]==Sui$p_pasture_23)
}}
ersd$p_pasture_23<-p_pasture_231

Sui<-tapply(ersd$p_up_pasture_23,ersd$p_up_pasture_23,sum)
Sui<-data.frame(p_up_pasture_23=names(Sui),Sui=(1:length(Sui)))
p_up_pasture_231<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_pasture_23[i])){
		p_up_pasture_231[i]<-which(ersd$p_up_pasture_23[i]==Sui$p_up_pasture_23)
}}
ersd$p_up_pasture_23<-p_up_pasture_231

Sui<-tapply(ersd$p_hetagr_24,ersd$p_hetagr_24,sum)
Sui<-data.frame(p_hetagr_24=names(Sui),Sui=(1:length(Sui)))
p_hetagr_241<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_hetagr_24[i])){
		p_hetagr_241[i]<-which(ersd$p_hetagr_24[i]==Sui$p_hetagr_24)
}}
ersd$p_hetagr_24<-p_hetagr_241

Sui<-tapply(ersd$p_up_hetagr_24,ersd$p_up_hetagr_24,sum)
Sui<-data.frame(p_up_hetagr_24=names(Sui),Sui=(1:length(Sui)))
p_up_hetagr_241<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_hetagr_24[i])){
		p_up_hetagr_241[i]<-which(ersd$p_up_hetagr_24[i]==Sui$p_up_hetagr_24)
}}
ersd$p_up_hetagr_24<-p_up_hetagr_241

Sui<-tapply(ersd$p_forest_31,ersd$p_forest_31,sum)
Sui<-data.frame(p_forest_31=names(Sui),Sui=(1:length(Sui)))
p_forest_311<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_forest_31[i])){
		p_forest_311[i]<-which(ersd$p_forest_31[i]==Sui$p_forest_31)
}}
ersd$p_forest_31<-p_forest_311

Sui<-tapply(ersd$p_up_forest_31,ersd$p_up_forest_31,sum)
Sui<-data.frame(p_up_forest_31=names(Sui),Sui=(1:length(Sui)))
p_up_forest_311<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_forest_31[i])){
		p_up_forest_311[i]<-which(ersd$p_up_forest_31[i]==Sui$p_up_forest_31)
}}
ersd$p_up_forest_31<-p_up_forest_311

Sui<-tapply(ersd$p_natural_32_33,ersd$p_natural_32_33,sum)
Sui<-data.frame(p_natural_32_33=names(Sui),Sui=(1:length(Sui)))
p_natural_32_331<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_natural_32_33[i])){
		p_natural_32_331[i]<-which(ersd$p_natural_32_33[i]==Sui$p_natural_32_33)
}}
ersd$p_natural_32_33<-p_natural_32_331

Sui<-tapply(ersd$p_up_natural_32_33,ersd$p_up_natural_32_33,sum)
Sui<-data.frame(p_up_natural_32_33=names(Sui),Sui=(1:length(Sui)))
p_up_natural_32_331<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_natural_32_33[i])){
		p_up_natural_32_331[i]<-which(ersd$p_up_natural_32_33[i]==Sui$p_up_natural_32_33)
}}
ersd$p_up_natural_32_33<-p_up_natural_32_331

Sui<-tapply(ersd$p_wetlands_4,ersd$p_wetlands_4,sum)
Sui<-data.frame(p_wetlands_4=names(Sui),Sui=(1:length(Sui)))
p_wetlands_41<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_wetlands_4[i])){
		p_wetlands_41[i]<-which(ersd$p_wetlands_4[i]==Sui$p_wetlands_4)
}}
ersd$p_wetlands_4<-p_wetlands_41

Sui<-tapply(ersd$p_up_wetlands_4,ersd$p_up_wetlands_4,sum)
Sui<-data.frame(p_up_wetlands_4=names(Sui),Sui=(1:length(Sui)))
p_up_wetlands_41<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_wetlands_4[i])){
		p_up_wetlands_41[i]<-which(ersd$p_up_wetlands_4[i]==Sui$p_up_wetlands_4)
}}
ersd$p_up_wetlands_4<-p_up_wetlands_41

Sui<-tapply(ersd$p_inwat_51,ersd$p_inwat_51,sum)
Sui<-data.frame(p_inwat_51=names(Sui),Sui=(1:length(Sui)))
p_inwat_511<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_inwat_51[i])){
		p_inwat_511[i]<-which(ersd$p_inwat_51[i]==Sui$p_inwat_51)
}}
ersd$p_inwat_51<-p_inwat_511

Sui<-tapply(ersd$p_up_inwat_51,ersd$p_up_inwat_51,sum)
Sui<-data.frame(p_up_inwat_51=names(Sui),Sui=(1:length(Sui)))
p_up_inwat_511<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_inwat_51[i])){
		p_up_inwat_511[i]<-which(ersd$p_up_inwat_51[i]==Sui$p_up_inwat_51)
}}
ersd$p_up_inwat_51<-p_up_inwat_511

Sui<-tapply(ersd$p_permcrop_22,ersd$p_permcrop_22,sum)
Sui<-data.frame(p_permcrop_22=names(Sui),Sui=(1:length(Sui)))
p_permcrop_221<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_permcrop_22[i])){
		p_permcrop_221[i]<-which(ersd$p_permcrop_22[i]==Sui$p_permcrop_22)
}}
ersd$p_permcrop_22<-p_permcrop_221

Sui<-tapply(ersd$p_up_permcrop_22,ersd$p_up_permcrop_22,sum)
Sui<-data.frame(p_up_permcrop_22=names(Sui),Sui=(1:length(Sui)))
p_up_permcrop_221<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_permcrop_22[i])){
		p_up_permcrop_221[i]<-which(ersd$p_up_permcrop_22[i]==Sui$p_up_permcrop_22)
}}
ersd$p_up_permcrop_22<-p_up_permcrop_221

Sui<-tapply(ersd$p_urban,ersd$p_urban,sum)
Sui<-data.frame(p_urban=names(Sui),Sui=(1:length(Sui)))
p_urban1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_urban[i])){
		p_urban1[i]<-which(ersd$p_urban[i]==Sui$p_urban)
	}}
ersd$p_urban<-p_urban1

Sui<-tapply(ersd$p_up_urban,ersd$p_up_urban,sum)
Sui<-data.frame(p_up_urban=names(Sui),Sui=(1:length(Sui)))
p_up_urban1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_urban[i])){
		p_up_urban1[i]<-which(ersd$p_up_urban[i]==Sui$p_up_urban)
	}}
ersd$p_up_urban<-p_urban1

Sui<-tapply(ersd$p_agricultural,ersd$p_agricultural,sum)
Sui<-data.frame(p_agricultural=names(Sui),Sui=(1:length(Sui)))
p_agricultural1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_agricultural[i])){
		p_agricultural1[i]<-which(ersd$p_agricultural[i]==Sui$p_agricultural)
	}}
ersd$p_agricultural<-p_agricultural1

Sui<-tapply(ersd$p_up_agricultural,ersd$p_up_agricultural,sum)
Sui<-data.frame(p_up_agricultural=names(Sui),Sui=(1:length(Sui)))
p_up_agricultural1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_agricultural[i])){
		p_up_agricultural1[i]<-which(ersd$p_up_agricultural[i]==Sui$p_up_agricultural)
	}}
ersd$p_up_agricultural<-p_up_agricultural1

Sui<-tapply(ersd$p_unimpact,ersd$p_unimpact,sum)
Sui<-data.frame(p_unimpact=names(Sui),Sui=(1:length(Sui)))
p_unimpact1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_unimpact[i])){
		p_unimpact1[i]<-which(ersd$p_unimpact[i]==Sui$p_unimpact)
	}}
ersd$p_unimpact<-p_unimpact1

Sui<-tapply(ersd$p_up_no_impact,ersd$p_up_no_impact,sum)
Sui<-data.frame(p_up_no_impact=names(Sui),Sui=(1:length(Sui)))
p_up_no_impact1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_up_no_impact[i])){
		p_up_no_impact1[i]<-which(ersd$p_up_no_impact[i]==Sui$p_up_no_impact)
	}}
ersd$p_up_no_impact<-p_up_no_impact1

Sui<-tapply(ersd$p_wet,ersd$p_wet,sum)
Sui<-data.frame(p_wet=names(Sui),Sui=(1:length(Sui)))
p_wet1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$p_wet[i])){
		p_wet1[i]<-which(ersd$p_wet[i]==Sui$p_wet)
	}}
ersd$p_wet<-p_wet1

Sui<-tapply(ersd$d,ersd$d,sum)
Sui<-data.frame(d=names(Sui),Sui=(1:length(Sui)))
d1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$d[i])){
		d1[i]<-which(ersd$d[i]==Sui$d)
}}
ersd$d<-d1

var<-ersd[,c("annee","p_art_11_13","p_art_14","p_arable_21",
				"p_pasture_23","p_hetagr_24","p_forest_31","p_permcrop_22",
				"p_natural_32_33","p_wetlands_4","p_inwat_51",
				"p_up_arable_21","p_up_permcrop_22",
				"p_up_pasture_23","p_up_hetagr_24","p_up_forest_31",
				"p_up_natural_32_33","p_up_wetlands_4","p_up_inwat_51")]


# Caractéristiques occupation du sol 3 groupes CLC
var<-ersd[,c("annee","d","p_urban","p_agricultural","p_no_impact","p_wet","p_up_urban","p_up_agricultural","p_up_no_impact")]

#ACP8 (select=4) Caractéristiques des bassins versants
x11();par(mar=c(8.5,4.5,2,2));boxplot(ersd[,c("distance_sea","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie",
				"up_catchment_area","up_area","catchment_area")],las=2)
#Calcul des rangs
Sui<-tapply(ersd$distance_sea,ersd$distance_sea,sum)
Sui<-data.frame(distance_sea=names(Sui),Sui=(1:length(Sui)))
distance_sea1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$distance_sea[i])){
	distance_sea1[i]<-which(ersd$distance_sea[i]==Sui$distance_sea)
}}
ersd$distance_sea<-distance_sea1

Sui<-tapply(ersd$work,ersd$work,sum)
Sui<-data.frame(work=names(Sui),Sui=(1:length(Sui)))
work1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$work[i])){
		work1[i]<-which(ersd$work[i]==Sui$work)
}}
ersd$work<-work1

Sui<-tapply(ersd$distance_source,ersd$distance_source,sum)
Sui<-data.frame(distance_source=names(Sui),Sui=(1:length(Sui)))
distance_source1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$distance_source[i])){
		distance_source1[i]<-which(ersd$distance_source[i]==Sui$distance_source)
}}
ersd$distance_source<-distance_source1

Sui<-tapply(ersd$relative_distance,ersd$relative_distance,sum)
Sui<-data.frame(relative_distance=names(Sui),Sui=(1:length(Sui)))
relative_distance1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$relative_distance[i])){
		relative_distance1[i]<-which(ersd$relative_distance[i]==Sui$relative_distance)
}}
ersd$relative_distance<-relative_distance1

Sui<-tapply(ersd$temp_mean,ersd$temp_mean,sum)
Sui<-data.frame(temp_mean=names(Sui),Sui=(1:length(Sui)))
temp_mean1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	temp_mean1[i]<-which(ersd$temp_mean[i]==Sui$temp_mean)
}
ersd$temp_mean<-temp_mean1

Sui<-tapply(ersd$rain_mean,ersd$rain_mean,sum)
Sui<-data.frame(rain_mean=names(Sui),Sui=(1:length(Sui)))
rain_mean1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	rain_mean1[i]<-which(ersd$rain_mean[i]==Sui$rain_mean)
}
ersd$rain_mean<-rain_mean1

Sui<-tapply(ersd$elev_mean,ersd$elev_mean,sum)
Sui<-data.frame(elev_mean=names(Sui),Sui=(1:length(Sui)))
elev_mean1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	elev_mean1[i]<-which(ersd$elev_mean[i]==Sui$elev_mean)
}
ersd$elev_mean<-elev_mean1

Sui<-tapply(ersd$slope_mean,ersd$slope_mean,sum)
Sui<-data.frame(slope_mean=names(Sui),Sui=(1:length(Sui)))
slope_mean1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	slope_mean1[i]<-which(ersd$slope_mean[i]==Sui$slope_mean)
}
ersd$slope_mean<-slope_mean1

Sui<-tapply(ersd$alt_gradie,ersd$alt_gradie,sum)
Sui<-data.frame(alt_gradie=names(Sui),Sui=(1:length(Sui)))
alt_gradie1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	alt_gradie1[i]<-which(ersd$alt_gradie[i]==Sui$alt_gradie)
}
ersd$alt_gradie<-alt_gradie1

Sui<-tapply(ersd$up_catchment_area,ersd$up_catchment_area,sum)
Sui<-data.frame(up_catchment_area=names(Sui),Sui=(1:length(Sui)))
up_catchment_area1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$up_catchment_area[i])){
		up_catchment_area1[i]<-which(ersd$up_catchment_area[i]==Sui$up_catchment_area)
}}
ersd$up_catchment_area<-up_catchment_area1

Sui<-tapply(ersd$up_area,ersd$up_area,sum)
Sui<-data.frame(up_area=names(Sui),Sui=(1:length(Sui)))
up_area1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	up_area1[i]<-which(ersd$up_area[i]==Sui$up_area)
}
ersd$up_area<-up_area1

Sui<-tapply(ersd$catchment_area,ersd$catchment_area,sum)
Sui<-data.frame(catchment_area=names(Sui),Sui=(1:length(Sui)))
catchment_area1<-rep(NA,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	if(!is.na(ersd$catchment_area[i])){
		catchment_area1[i]<-which(ersd$catchment_area[i]==Sui$catchment_area)
}}
ersd$catchment_area<-catchment_area1

var<-ersd[,c("annee","distance_sea","work","distance_source","relative_distance",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie",
				"up_catchment_area","up_area","catchment_area")]

#ACP9 (select=2) Barrages
x11();par(mar=c(5.5,3.2,2,2));boxplot(ersd[,c("nbdams","cs_nbdams","c_height","cs_height")],las=2)

#Calcul du rang des variables
#fonction rank qq problem
#ersd$nbdams<-rank(var$nbdams)
#ersd$cs_nbdams<-rank(ersd$cs_nbdams)
#ersd$c_height<-rank(ersd$c_height)
#ersd$cs_height<-rank(ersd$cs_height)

Sui<-tapply(ersd$nbdams,ersd$nbdams,sum)
Sui<-data.frame(nbdams=names(Sui),Sui=(1:length(Sui)))
nbdams1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	nbdams1[i]<-which(ersd$nbdams[i]==Sui$nbdams)
}
ersd$nbdams<-nbdams1

Sui<-tapply(ersd$cs_nbdams,ersd$cs_nbdams,sum)
Sui<-data.frame(cs_nbdams=names(Sui),Sui=(1:length(Sui)))
cs_nbdams1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	cs_nbdams1[i]<-which(ersd$cs_nbdams[i]==Sui$cs_nbdams)
}
ersd$cs_nbdams<-cs_nbdams1

Sui<-tapply(ersd$cs_height,ersd$cs_height,sum)
Sui<-data.frame(cs_height=names(Sui),Sui=(1:length(Sui)))
cs_height1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	cs_height1[i]<-which(ersd$cs_height[i]==Sui$cs_height)
}
ersd$cs_height<-cs_height1

Sui<-tapply(ersd$c_height,ersd$c_height,sum)
Sui<-data.frame(c_height=names(Sui),Sui=(1:length(Sui)))
c_height1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	c_height1[i]<-which(ersd$c_height[i]==Sui$c_height)
}
ersd$c_height<-c_height1

Sui<-tapply(ersd$c_score,ersd$c_score,sum)
Sui<-data.frame(c_score=names(Sui),Sui=(1:length(Sui)))
c_score1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	c_score1[i]<-which(ersd$c_score[i]==Sui$c_score)
}
ersd$c_score<-c_score1

Sui<-tapply(ersd$cs_score,ersd$cs_score,sum)
Sui<-data.frame(cs_score=names(Sui),Sui=(1:length(Sui)))
cs_score1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	cs_score1[i]<-which(ersd$cs_score[i]==Sui$cs_score)
}
ersd$cs_score<-cs_score1

Sui<-tapply(ersd$cnbdams_dsea,ersd$cnbdams_dsea,sum)
Sui<-data.frame(cnbdams_dsea=names(Sui),Sui=(1:length(Sui)))
cnbdams_dsea1<-rep(0,dim(ersd)[1])
for(i in 1:dim(ersd)[1]){
	cnbdams_dsea1[i]<-which(ersd$cnbdams_dsea[i]==Sui$cnbdams_dsea)
}
ersd$cnbdams_dsea<-cnbdams_dsea1

#ACP de l'ensemble des variables retenues
#var<-ersd[,c("annee","distance_sea","cs_nbdams","cs_height","c_score","cs_score",
#				"temp_mean","elev_mean",
#				"p_up_pasture_23",
#				"p_up_arable_21","p_up_natural_32_33","p_up_permcrop_22")]

mycol<-c("annee","distance_sea","distance_source","relative_distance","nbdams","cs_nbdams","cs_height","c_score","cs_score",
		"temp_mean","elev_mean","cnbdams_dsea",
		"p_up_urban","p_urban","p_agricultural","p_up_agricultural",
		"p_unimpact","p_no_impact")
if (secteur=="Western"){
mycol<-c("annee","distance_sea","distance_source","relative_distance",
		"temp_mean","elev_mean","slope_mean","alt_gradie","rain_mean",
		"p_up_urban","p_urban","p_agricultural","p_up_agricultural",
		"p_unimpact","p_no_impact")
}

if(secteur=="France") {
	mycol<-mycol[mycol!="c_score"&mycol!="cs_score"]
}

##################
names(ersd)[grep("elev_mean",names(ersd))]<-"elevation_mean"
names(ersd)[grep("alt_gradie",names(ersd))]<-"altitudinal_gradie"
names(ersd)[grep("temp_mean",names(ersd))]<-"temperature_mean"

mycol<-c("elevation_mean","altitudinal_gradie","slope_mean","temperature_mean","rain_mean",
		"relative_distance","distance_sea","distance_source",
		"nbdams","cs_nbdams","cs_score","p_up_agricultural","p_up_no_impact","p_up_urban",
		"p_urban","p_unimpact","p_agricultural")
mycol<-mycol[mycol%in%colnames(ersd)]   #Pb cs_score =0 pour france !!!
mycol<-c("elevation_mean","altitudinal_gradie","slope_mean","temperature_mean","rain_mean",
		"relative_distance","distance_sea","distance_source",
		"cs_nbdams","p_up_agricultural","p_up_no_impact","p_up_urban",
		"p_urban","p_unimpact","p_agricultural")
if (secteur=="Western"){
	mycol<-c("elevation_mean","altitudinal_gradie","slope_mean","temperature_mean","rain_mean",
			"relative_distance","distance_sea","distance_source",
			"p_up_agricultural","p_up_no_impact",
			"p_unimpact","p_agricultural")
}
mycol<-mycol[colSums(ersd[mycol])!=0]

#EMU
v<-as.formula(paste("~",mycol,collapse="+"))
vc<-varclus(v,data=ersd[,mycol],similarity="spearman")
x11();par(mar=c(0,4.5,3.5,1));plot.varclus(vc)
abline(h=0.5,col="red")
mtext(secteur,side=3,padj=-1.7,font=2)
#################################

var<-ersd[,mycol[mycol%in%colnames(ersd)]]
rm(mycol)
x11();par(mar=c(5.5,3,2,2));boxplot(var,las=2,scale=T)

var<-na.omit(var)
dim(var)
vari<-var[,-1]  #Année non prise en compte dans les analyses

#Pas utile de réduire les données en cas de transformation en rang mais pb pr le cercle des corrélations
acpvari<-dudi.pca(vari,center=TRUE,scale=T)
4

#Choix du nombre d'axe à conserver : avec cumsum ou le graphique des valeurs propres
#Le vecteur eig donne les valeurs propres (eigen values) dans le plus petit des deux espaces diagonalisés
acpvari$eig
sum(acpvari$eig)
#Les valeurs propres renseignent sur la fraction de l'inertie totale prise en compte par chaque axe
acpvari$eig/sum(acpvari$eig)
#Le premier axe factoriel extrait x% de l'inertie totale, 
#le deuxième axe factoriel y% de l'inertie totale.
pve<-100*acpvari$eig/sum(acpvari$eig)
#Le premier plan factoriel représente donc x+y% de l'inertie initiale.
cumsum(pve)
barplot(pve)
#nf : nombre de facteurs conservés dans l'analyse
acpvari$nf
#cent : vecteur donnant les moyennes des variables analysées
acpvari$cent
colMeans(vari)
#norm : donne les écarts types (sur  sqrt(n)) des variables analysées
acpvari$norm
sd.n<-function(x) sqrt(var(x))
apply(vari,2,sd.n)

sum(acpvari$eig)
sum(acpvari$sdev^2)



#Rank: entier donnant le rang de la matrice diagonalisée, dans notre cas le nombre de variables indépendantes
acpvari$rank

round(acpvari$co,dig=2)

x11()
score(acpvari)

#scatter : permet de représenter simultanément les individus et les variables.
x11()
scatter.dudi(acpvari,clab.row=0.5,clab.col=0.5,posieig="bottomright",boxes=F) 
#scatter avec des points représentant les individus (clab.row=0)
x11()
scatter.dudi(acpvari,clab.row=0,posieig="bottomright",cex=0.2)

#Affichage du cercle des corrélations
x11()
s.corcircle(acpvari$co,clab=1)
plot(ers$p_up_forest_31,ers$elev_mean)
x11()
#Représentation sur le plan 1 et ...
x11()
s.corcircle(acpvari$co[,c(1,3)])
x11()
s.corcircle(acpvari$co[,c(2,3)])

acpvari$eig
inertia.dudi(acpvari,row=T,col=T)
x11()
score(acpvari)
x11()
par(mfrow=c(2,2))
s.class(acpvari$li,as.factor(ers$annee[as.numeric(row.names(acpvari$li))]))
s.class(acpvari$li,as.factor(ers$month[as.numeric(row.names(acpvari$li))]))
s.class(acpvari$li,as.factor(ers$strahler[as.numeric(row.names(acpvari$li))]))
s.class(acpvari$li,as.factor(ers$op_cd_objectifpeche[as.numeric(row.names(acpvari$li))]))
x11()
s.class(acpvari$li,as.factor(ers$uga[as.numeric(row.names(acpvari$li))]),cpoint=0.1)
x11()
s.class(acpvari$li,as.factor(ers$shree[as.numeric(row.names(acpvari$li))]))

x11()
s.class(acpvari$li,as.factor(ers$uga[as.numeric(row.names(acpvari$li))]),cstar=0,cpoint=0,clabel=0.5)




x11()
s.class(acpvari$li,as.factor(ers$op_cd_typezone[as.numeric(row.names(acpvari$li))]))   #1087 se distingue des autres
s.class(acpvari$li,as.factor(ers$strahler[as.numeric(row.names(acpvari$li))]))
s.class(acpvari$li,as.factor(ers$shree[as.numeric(row.names(acpvari$li))]))
s.arrow(8*acpvari$c1,add.plot=T,clab=0.5)

#Projection des observations dans le plan factoriel
s.label(acpvari$li,boxes=F)
s.arrow(acpvari$co)
#affiche les observations
s.label(acpvari$li,box=F)
#supperpose les variables
s.arrow(acpvari$co,add.p=TRUE,clab=0.5)
#projeter les observations regroupées par classe d'une variable catégorique
#s.class(acpvari$l1,var_categ)
#s.value(acpvari$l1,var_continue)


#s.label : permet de reeprésenter les individus sur les différents plans factoriel s.label(acpvari$li,xax=1,yax=2)
#s.class : permet de porter en information supplémentaire une variable qualitative définissant des groupes d'individus
#s.corcircle : représente les variables initiales dans le nouvel espace (cercle des corrélations) s.corcircle(acpvari$co,xax=1,yax=3)
x11()
par(mfrow=c(2,2))
s.label(acpvari$li,boxes=F)
s.class(acpvari$li,as.factor(ers$month[as.numeric(row.names(acpvari$li))]),col=c("red","black","green","orange","brown","blue","purple","violet"))
s.arrow(6*acpvari$c1,add.plot=T)
s.traject(acpvari$li,as.factor(ers$month[as.numeric(row.names(acpvari$li))]))
s.corcircle(acpvari$co)

x11()
s.kde2d(acpvari$li,1,2)

s.chull(acpvari$li,as.factor(ers$month[as.numeric(row.names(acpvari$li))]),optchull=1,cpoint=1) 

#ACP inter-classes
#Par années 
bet1<-between(acpvari,as.factor(ers$strahler[as.numeric(row.names(acpvari$li))]),scannf=F)
#w<-randtest(bet1,nrepet=9999)
plot(bet1)


#AFC suivant les différents classes

var<-ers[,c("150","150_300","300_450","450_600","600_900",
				"annee","distance_sea","cs_nbdams","nbdams","cs_height",
				"temp_mean","elev_mean","rain_mean","slope_mean","art_11_13","art_14",
				"arable_21","permcrop_22","pasture_23","hetagr_24","forest_31","natural_32_33",
				"wetlands_4","inwat_51","totalnumber")]

var<-na.omit(var)
#AFC
vari<-var[,1:5]  #autres variables non prises en compte dans l'AFC (variables supplémentaires)
afcvari<-dudi.coa(vari)
2
scatter(afcvari)

#ACP
vari<-var[,-c(1:6)]
acpvari<-dudi.pca(vari)
4
scatter(acpvari)
as.factor(ers$month[as.numeric(row.names(acpvari$li))]
biplot(afcvari$l1[,1:2], row.names(afcvari$l1),var.axes=0)
biplot(afcvari$l1[,1:2], acpvari$li[,1:2],var.axes=0)


biplot(afcvari$c1[,2:3], afcvari$l1[,2:3],var.axes=0,cex=0)
s.label(afcvari$co)
s.label(afcvari$li)

par(mfrow = c(1, 2))
s.class(afcvari$l1,as.factor(acpvari$co[,1:2]), xax = 2, yax = 1, ylim = c(-2, 2))
s.class(afcvari$l1, straProv, xax = 3, yax = 1, ylim = c(-2, 2))




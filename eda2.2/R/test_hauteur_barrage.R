# 
# 
# 
###############################################################################


# Arrêter le script sweave au niveau du modèle de densité
####################################
#Modèle densité
######################################

seq_power<-seq(0.8,0.9,1,1.1,1.2,1.3) # puissance de la hauteur utilisée dans le modèle
seq_ratio_kh<-c(0,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1,1.1,1.2,1.3,1.4) # ratio entre km et distance
AICmat<-data.frame(ratio=NA,power=NA,AIC=NA)
# j=1


a=0 #lignes de la matrice

for (j in seq_power){
	for (i in seq_ratio_kh){
		a=a+1	
		ers$distance_sea_dam<-	ers$distance_sea+i*ers$cs_heightp^j
		form_md <-d ~  s(distance_sea_dam,k=3)
		md<-gam(form_md,data=ers[ers$d>0,],family=Gamma(link=log))	
		AICmat[a,]<-c(i,j,AIC(md))
		#cat(str_c("i=",i," j=",j,"\n"))
	}
}

image(seq_power,seq_ratio_kh,as.matrix(as.matrix(dcast(AICmat, ratio ~ power)[,-1])),
		col=terrain.colors(40))
persp(seq_power, seq_ratio_kh, as.matrix(-dcast(AICmat, ratio ~ power)[,-1]+max(dcast(AICmat, ratio ~ power)[,-1])),
		xlab="power",
		ylab="ratio",
		zlab="Delta(AIC)",
		theta=180, phi=45,
		ticktype="detailed",
		col="lightblue")
save(mat,file=str_c(datawd,"/dataEDArht/mat.Rdata"))


dcast(AICmat, ratio ~ power)[,-1]-min(dcast(AICmat, ratio ~ power)[,-1])
round(dcast(AICmat, ratio ~ power)[,-1]-min(dcast(AICmat, ratio ~ power)[,-1]))

i=0.1 #seq_ratio
j=1 #seq_power
ers$distance_sea_dam<-	ers$distance_sea+i*ers$cs_heightp^j
form_md <-d ~  s(distance_sea_dam,k=3)
md<-gam(form_md,data=ers[ers$d>0,],family=Gamma(link=log))	
plot(md)

####################################
#Modèle présence absence
######################################


seq_ratio_kh<-c(0.1,0.5,1,5,10) # ratio entre km et distance
AICmat<-data.frame(ratio=NA,power=NA,AIC=NA)
var<-c("cs_heightp","cs_heightp08","cs_heightp12","cs_heightp15","cs_heightp2")
densityplot(ers$cs_heightp2[ers$cs_heightp2<100000])
ers$cs_heightp2[ers$cs_heightp2>100000]<-100000
densityplot(ers$cs_heightp15[ers$cs_heightp15<10000])
ers$cs_heightp15[ers$cs_heightp15>1000]<-1000
densityplot(ers$cs_heightp12[ers$cs_heightp12<10000])
ers$cs_heightp15[ers$cs_heightp15>500]<-500
ers$cs_heightp[ers$cs_heightp>400]<-400
# j=1
a=0
#i<-0.01
for (j in 1:length(var)){
	for (i in seq_ratio_kh){
		a=a+1	
		ers$distance_sea_dam<-	ers$distance_sea+i*ers[,var[j]]
		form_mpa<-d != 0 ~ as.factor(annee)  +fUGA+ s(ef_wetted_area,k=4) + methodeprospection+
			 distance_sea_dam#+s(distance_sea_dam,k=3)
		mpa<-gam(form_mpa, data=ers,family=binomial()) #
		AICmat[a,]<-c(i,j,AIC(mpa))
		cat(str_c("i=",i," j=",j," AIC=",AIC(mpa),"\n"))
		
	}
}
plot(mpa,pages=1,all.terms=TRUE)
image(1:5,1:5,-as.matrix(dcast(AICmat, ratio ~ power)[,-1])+min(dcast(AICmat, ratio ~ power)[,-1]),
		col=heat.colors(20))
as.matrix(dcast(AICmat, ratio ~ power)[,-1])-min(dcast(AICmat, ratio ~ power)[,-1])
######################"
# Meilleur modèle
######################"

ers$distance_sea_dam<-	ers$distance_sea+1.7*ers[,"cs_heightp15"]
form_mpa<-d != 0 ~ as.factor(annee)  +fUGA+ s(ef_wetted_area,k=4) + methodeprospection+
		+distance_sea_dam
mpa<-gam(form_mpa, data=ers,family=binomial()) #
AIC(mpa)
plot(mpa,pages=1,all.terms=TRUE)
######################"
# second Meilleur modèle
######################"

ers$distance_sea_dam<-	ers$distance_sea+1*ers[,"cs_heightp"]
form_mpa<-d != 0 ~ as.factor(annee)  +fUGA+ s(ef_wetted_area,k=4) + methodeprospection+
		+s(distance_sea_dam,k=3)
mpa<-gam(form_mpa, data=ers,family=binomial()) #
AIC(mpa)
plot(mpa,pages=1,all.terms=TRUE)


##########################
# Recherche pour puissance 1.5
#########################
j=4
seq_ratio_kh<-seq(1,2,by=0.1)
	for (i in seq_ratio_kh){
		a=a+1	
		ers$distance_sea_dam<-	ers$distance_sea+i*ers[,var[j]]
		form_mpa<-d != 0 ~ as.factor(annee)  +fUGA+ s(ef_wetted_area,k=4) + methodeprospection+
				distance_sea_dam#+s(distance_sea_dam,k=3)
		mpa<-gam(form_mpa, data=ers,family=binomial()) #
		AICmat[a,]<-c(i,j,AIC(mpa))
		cat(str_c("i=",i," j=",j," AIC=",AIC(mpa),"\n"))
		
	}

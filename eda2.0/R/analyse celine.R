# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

################### A VOIR #############################"
########DONNEES CONSERVEES

boxplot(ers$ot_effectif[ers$ot_effectif>0])
par(mar=c(3,3,2,2))
boxplot(ers$ot_effectif[ers$ot_effectif>0]~ers$annee[ers$ot_effectif>0],las=2,cex=0.8,
		main=iconv("Evolution des densités non nulles","UTF8"))

#Après transformation logarythmique
x11()
par(mar=c(3,3,2,2),mfrow=c(1,2))
boxplot(ers$ot_effectif[ers$ot_effectif>0],main="ot_effectif>0")
boxplot(log(ers$ot_effectif[ers$ot_effectif>0]),main="log(ot_effectif>0)")
histogram(~log(ers$ot_effectif[ers$ot_effectif>0]))

boxplot(log(ers$ot_effectif[ers$ot_effectif>0])~ers$annee[ers$ot_effectif>0],las=2,cex=0.8,
		main=iconv("Evolution des densités non nulles","UTF8"))

#Moyenne par occurence
x11()
plot(tapply(ers$ot_effectif[ers$ot_effectif>0],ers$annee[ers$ot_effectif>0]))
#moyenne
year<-seq(min(ers$annee),max(ers$annee))
moy<-tapply(log(ers$ot_effectif[ers$ot_effectif>0]),ers$annee[ers$ot_effectif>0],mean)
moy150<-tapply(log(ers$n150[ers$n150>0]),ers$annee[ers$n150>0],mean)
moy150_300<-tapply(log(ers$n150_300[ers$n150_300>0]),ers$annee[ers$n150_300>0],mean)
moy300_450<-tapply(log(ers$n300_450[ers$n300_450>0]),ers$annee[ers$n300_450>0],mean)
moy450_600<-tapply(log(ers$n450_600[ers$n450_600>0]),ers$annee[ers$n450_600>0],mean)
moy600_750<-tapply(log(ers$n600_750[ers$n600_750>0]),ers$annee[ers$n600_750>0],mean)
moy750_900<-tapply(log(ers$n750_900[ers$n750_900>0]),ers$annee[ers$n750_900>0],mean)
moy900<-tapply(log(ers$n900[ers$n900>0]),ers$annee[ers$n900>0],mean)
moy600_900<-tapply(log(ers$n600[ers$n600>0]),ers$annee[ers$n600>0],mean)
#variance
va<-tapply(log(ers$ot_effectif[ers$ot_effectif>0]),ers$annee[ers$ot_effectif>0],var)
va150<-tapply(log(ers$n150[ers$n150>0]),ers$annee[ers$n150>0],var)
va150_300<-tapply(log(ers$n150_300[ers$n150_300>0]),ers$annee[ers$n150_300>0],var)
va300_450<-tapply(log(ers$n300_450[ers$n300_450>0]),ers$annee[ers$n300_450>0],var)
va450_600<-tapply(log(ers$n450_600[ers$n450_600>0]),ers$annee[ers$n450_600>0],var)
va600_750<-tapply(log(ers$n600_750[ers$n600_750>0]),ers$annee[ers$n600_750>0],var)
va750_900<-tapply(log(ers$n750_900[ers$n750_900>0]),ers$annee[ers$n750_900>0],var)
va900<-tapply(log(ers$n900[ers$n900>0]),ers$annee[ers$n900>0],var)
va600_900<-tapply(log(ers$n600[ers$n600>0]),ers$annee[ers$n600>0],var)

plot(moy,type="o",pch="+",xaxt="n",xlab="",ylim=c(0,4),col="black")
axis(1,1:length(year),year,las=2,cex=0.8)
lines(moy150,type="o",pch="+",col="blue")
lines(moy150_300,type="o",pch="+",col="cyan")
lines(moy300_450,type="o",pch="+",col="green")
lines(moy450_600,type="o",pch="+",col="orange")
lines(moy600_750,type="o",pch="+",col="brown")
lines(moy750_900,type="o",pch="+",col="purple")
lines(moy900,type="o",pch="+",col="violet")
lines(moy600_900,type="o",pch="+",col="red")

#Modèle pour les valeurs positives - utilisation de la loi gamma
glm_dens<-glm(ot_effectif>0~annee+nbdams+effort+elev_mean+as.factor(op_cd_objectifpeche)+cs_nbdams,data=ers[ers$ot_effectif>0,],family=Gamma)
summary(glm_dens)
anova(glm_dens,test="Chisq")
windows()
par(mfcol=c(2,2))
plot(glm_dens)

#Alternative avec un modèle Gaussien sur les données positives log-transformées
glm_dens<-glm(log(ot_effectif>0)~annee+nbdams+effort+elev_mean+as.factor(op_cd_objectifpeche)+cs_nbdams,data=ers[ers$ot_effectif>0,],family=poisson)
summary(glm_dens)
anova(glm_dens,test="Chisq")
windows()
par(mfcol=c(2,2))
plot(glm_dens)

#Modéle de densité (non nulles) gamma(link=log)
library(hier.part)
library(gam)
source("EDAcommun/prg/outils/effet.R") 
summary(ers[,c("annee","effort","slope_mean","cum_len_sea","op_cd_objectifpeche","nbdams",
						"c_height","cs_height","cs_nbdams")])
#Suppression des pêches avec cum_len_sea=NA

modele=f_modele_bis(effet1=c(
				"s(annee)","s(effort)","s(slope_mean)","s(elev_mean)","as.factor(op_cd_objectifpeche)","s(rain_mean)"),
		effet2=c("s(nbdams)","s(c_height)","s(cs_height)","s(cs_nbdams)"),
		y="ot_effectif")
select<-ers$ot_effectif>0  #sélection des effectifs non nuls
result=gamaic(modele,poids=NULL,data=ers[select,],family=Gamma(link=log)) 
print.aic.glm(resultat=result,nb_model=10,delta.aic=NULL,kappa=FALSE,
		nb_digit_aic=1)

mod1_densite<-gam(ot_effectif~s(annee)+effort+s(slope_mean)+s(elev_mean)+as.factor(op_cd_objectifpeche)+s(cs_nbdams),data=ers[ers$ot_effectif>0,],family=Gamma(link=log))
mod2_densite<-update(mod1_densite,.~.+s(rain_mean))

mod3_densite<-gam(ot_effectif~s(annee,2)+s(slope_mean,2)+s(elev_mean,2),data=ers[ers$ot_effectif>0,],family=poisson)
plot.gam(mod3_densite,se=T,ask=TRUE)

mod3_densite<-gam(ot_effectif~annee+effort+slope_mean,data=ers[ers$ot_effectif>0,],family=Gamma(link=log))
step(mod3_densite,direction="backward",trace=T)


summary(mod1_densite)

plot(mod1_densite,residuals=F,se=T,ask=T)

#AIC
aic=AIC(mod1_densite)
#Pourcentage de déviance
df=mod1_densite$df.residual
#DévianceExpliquée=1-DévianceRésiduelle/DévianceNulle
#Le degré de concordance entre les observations et les valeurs ajustées par le modèle (Pearce & Ferrier 2000) est mesuré
#Plus un modèle explique convenablement les variations de la réponse et plus la proportion de déviance expliquée est proche de 1.
pdev=1-(deviance(mod1_densite)/mod1_densite$null.deviance)

b <- gam(y~s(x1)+s(x2))
b1 <- gam(y~s(x1),sp=b$sp[1])
b2 <- gam(y~s(x2),sp=b$sp[2])
b0 <- gam(y~1)
## calculate proportions deviance explained...
(deviance(b1)-deviance(b))/deviance(b0) ## prop explained by s(x2)



#Modèle densité non nulles d'anguilles jaunes avec un lien logarithme et une distribution gamma
hist(ers$ot_effectif[ers$ot_effectif>0])
mod_dens1<-gam(ot_effectif~s(annee)+s(op_surfaceechantillon)+s(cum_len_sea)+s(winter)+s(alt_gradie)+s(effort),data=ers[ers$ot_effectif>0,],family=Gamma(link=log))
summary(mod_dens1)
x11()
plot(mod_dens1)



######################################################
# Modèle delta = regréssion logistique
######################################################
require(gam)
require(PresenceAbsence)
require(car)

head(ers)
summary(ers)
summary(as.factor(ers$d))

#densité moyenne par année
moyenned<-tapply(ers$d,ers$annee,mean)
summary(ers$d[ers_full$annee==1982])   #Problème NA dans les données de densités (à voir)

boxplot(ers$d)
boxplot(split(log(ers$d),ers$annee))  #a voir
plot(log(ers$d))
plot(tapply(ers$d,ers$annee,mean),type="b")
axis(1,c(min(ers$annee),max(ers$annee)))

hist(ers$nbtot,breaks=100)
hist(ers$d,breaks=100)
interaction.plot(ers$nbdams[!is.na(ers$d)],ers$annee[!is.na(ers$d)],ers$d[!is.na(ers$d)])



summary(ers)

table(ers$annee)  #seulement 5 pêches électriques pour 1981, 20 pour 1982 --> années de 1983-2008
tapply(ers$ot_effectif,ers$annee,sum)  #effectif de 162 en 1981 et 776 en 1982

#Etude des Effectifs d'anguilles en fonction de l'année et suivant la classe de taille
x11()
hist(ers$ot_effectif,breaks=100)
x11()
hist(ers$ot_effectif[ers$ot_effectif>0],breaks=100)
x11()
boxplot(ers$ot_effectif~ers$op_cd_moyenprospection)
x11()
boxplot(ers$ot_effectif~ers$objectifpeche,las=2,cex.axis=0.6)   #sauvetage à supprimer, à garder : RHP, 

x11()
boxplot(ers$ot_effectif~ers$annee)
x11()
boxplot(ers$n150~ers$annee)
x11()
boxplot(ers$n150_300~ers$annee)
x11()
boxplot(ers$n300_450~ers$annee)
x11()
boxplot(ers$n450_600~ers$annee)
x11()
boxplot(ers$n600_750~ers$annee)
x11()
boxplot(ers$n750_900~ers$annee)
x11()
boxplot(ers$n600)~ers$annee)

boxplot(ers$n150[ers$n150>0]~ers$annee[ers$n150>0])

x11()
plot(tapply(ers$ot_effectif,ers$annee,mean),type="b",pch="+",xaxt="n",ylim=c(0,40))
points(tapply(ers$n150,ers$annee,mean),type="b",pch="+",col="magenta")
points(tapply(ers$n150_300,ers$annee,mean),type="b",pch="+",col="red")
points(tapply(ers$n300_450,ers$annee,mean),type="b",pch="+",col="blue")
points(tapply(ers$n450_600,ers$annee,mean),type="b",pch="+",col="orange")
points(tapply(ers$n600_750,ers$annee,mean),type="b",pch="+",col="green")
points(tapply(ers$n750_900,ers$annee,mean),type="b",pch="+",col="violet")
points(tapply(ers$n900,ers$annee,mean),type="b",pch="+",col="cyan")
points(tapply(ers$n600,ers$annee,mean),type="b",pch="+",col="brown")
legend(locator(1),c("ot_effectif","n150","n150_300","n300_450","n450_600","n600_750","n750_900","n900","n600"),lty=c(1,1,1,1,1,1,1,1,1,1,1),
		col=c("black","magenta","orange","blue","red","green","violet","cyan","brown"),cex=0.68,merge=T,bty="n")
axis(1,at=1:length(min(ers$annee):max(ers$annee)),labels=min(ers$annee):max(ers$annee))

x11()
plot(tapply(ers$ot_effectif,ers$annee,median),type="b",pch="+",xaxt="n",ylim=c(0,5))
points(tapply(ers$n150,ers$annee,median),type="b",pch="+",col="magenta")
points(tapply(ers$n150_300,ers$annee,median),type="b",pch="+",col="red")
points(tapply(ers$n300_450,ers$annee,median),type="b",pch="+",col="blue")
points(tapply(ers$n450_600,ers$annee,median),type="b",pch="+",col="orange")
points(tapply(ers$n600_750,ers$annee,median),type="b",pch="+",col="green")
points(tapply(ers$n750_900,ers$annee,median),type="b",pch="+",col="violet")
points(tapply(ers$n900,ers$annee,median),type="b",pch="+",col="cyan")
points(tapply(ers$n600,ers$annee,median),type="b",pch="+",col="brown")
legend(locator(1),c("ot_effectif","n150","n150_300","n300_450","n450_600","n600_750","n750_900","n900","n600"),lty=c(1,1,1,1,1,1,1,1,1,1,1),
		col=c("black","magenta","orange","blue","red","green","violet","cyan","brown"),cex=0.68,merge=T,bty="n")
axis(1,at=1:length(min(ers$annee):max(ers$annee)),labels=min(ers$annee):max(ers$annee))




# 

m1<-gam(nbtot>0~s(cum_len_sea)+s(effort)+as.factor(annee)+s(nbdams),data=ers[ers$ntot>0,],family=binomial(link=logit))
summary(m1)

#Classe de taille 150
#Distribution des données
hist(ers$n150,breaks=100)
hist(ers$n150[ers$n150>0],breaks=100)

m1<-gam(n150>0~s(cum_len_sea)+s(effort)+as.factor(annee)+s(nbdams),data=ers[ers$n150>0,],family=binomial(link=logit))
summary(m1)
plot(ers$n150)
plot(ers$n150[ers$n150>0]~ers$annee[ers$n150>0])
par(mfrow=c(2,3))
plot(modele_densite_presence,se=T)
anova(m1,test = "Chisq")

#Modèle densite-présence
modele_densite_presence<-gam(d>0~s(cum_len_sea)+s(effort)+as.factor(annee)+s(nbdams),data=ers["d">0,],family=binomial(link=logit))
modele_densite_presence
summary(modele_densite_presence)
anova(modele_densite_presence,test="Chisq")


par(mfrow=c(2,3))
plot(modele_densite_presence,se=T)
x11()
plot(modele_densite_presence$residuals)
x11()
plot(ers$d[ers$d>0]~ers$annee[ers$d>0])

x11()
plot(ers$d[ers$d>0]~ers$cum_len_sea[ers$d>0])

summary(ers[,c("op_cd_methodeprospection","cum_len_sea","effort","annee","nbdams")])
summary(as.factor(ers$op_cd_methodeprospection))  #3 méthodes de prospection : peche complete, partielle sur berge,stratifie par points
par(mfrow=c(2,3))
plot(modele_densite_presence)
hist(modele_densite_presence$residuals)

names(modele_densite_presence)
m1<-gam(d>0~annee,data=ers["d">0,],family=binomial(link=logit))
plot(m1)
names(m1)
hist(m1$residuals)













#constitue un jeu final où les pêche complète ont à la fois le premier passage et l'effectif estimé (doublon des opérations donc)
levels(ers_full$methode_prospection)=c(levels(ers_full$methode_prospection),"complète.estime")
jeu_final=ajout_data(ers_full[jeu_complet,],a_reinserer)
#jeu_final=a_reinserer     #options que les pêche complètes estimées
plot(ers_full$effectif,ers_full$estime)


#calcul des densités (#/100m²)
jeu_final$nb_450=rowSums(jeu_final[,c("nb_450_600","nb_600_750","nb_750_900","nb_900")],na.rm=T)
jeu_final$d_450=rowSums(jeu_final[,c("d_450_600","d_600_750","d_750_900","d_900")],na.rm=T)

# soit on vire la station
#jeu_final=jeu_final[!jeu_final$code_operation%in%codes_ope_a_retirer,]
# soit on rajoute un facteur
jeu_final$transport=FALSE
jeu_final[jeu_final$code_operation%in%codes_ope_a_retirer,"transport"]=TRUE
#write.table(jeu_final,file="EDALB/data/extraction_parametre_Marion/jeu_final.txt",col.names = TRUE,sep=";")

jeu_final$coefftr=jeu_final$cumul_expertise0*1+jeu_final$cumul_expertise1*3+ jeu_final$cumul_expertise2*7+jeu_final$cumul_expertise3*20+jeu_final$cumul_expertise4*55+jeu_final$cumul_expertise5*150
jeu_final$coefftr4=jeu_final$cumul_expertise0*0+jeu_final$cumul_expertise1*0.1+ jeu_final$cumul_expertise2*0.4+jeu_final$cumul_expertise3*2+jeu_final$cumul_expertise4*10

jeu_final$coeff=jeu_final$cumul_expertise0+jeu_final$cumul_expertise1+ jeu_final$cumul_expertise2+jeu_final$cumul_expertise3+jeu_final$cumul_expertise4



jeu_final$zone=substr(jeu_final$cgenelin,1,2)

jeu_final$zone1=substr(jeu_final$zone,0,1)

jeu_final$zone[jeu_final$zone=="J-"|jeu_final$zone=="J7"|jeu_final$zone=="J8"|jeu_final$zone=="J9"]="4VIL"
jeu_final$zone[jeu_final$zone=="J4"|jeu_final$zone=="J5"|jeu_final$zone=="J6"]="3BRE_sud"

jeu_final$zone[jeu_final$zone=="J2"|jeu_final$zone=="J3"]="1BRE_ouest"
jeu_final$zone[jeu_final$zone=="J0"|jeu_final$zone=="J1"]="0BRE_Nord"
jeu_final$zone1[jeu_final$zone1=="J"]=jeu_final$zone[jeu_final$zone1=="J"]
jeu_final$zone1[jeu_final$zone1=="K"|jeu_final$zone1=="L"|jeu_final$zone1=="M"|jeu_final$zone1=="-"]="5LOIRE"
jeu_final$zone1[jeu_final$zone1=="N"]="6SEVRE"
#jeu_final$zone1[jeu_final$zone1=="Z"]="7Iles"
summary(as.factor(jeu_final$zone1))
jeu_final$zone1=as.factor(jeu_final$zone1)


#save(jeu_final,file="EDALB/data/extraction_parametre_Marion/jeu_donnee_complet_traite.RData")
load(file="EDALB/data/extraction_parametre_Marion/jeu_donnee_complet_traite.RData")

############################################################
# statistiques descriptives et graph
############################################################
corjeufinal=jeu_final[,c(
				"surface_station" ,
				"cumul_expertise",
				"cumul_expertise0" ,
				"cumul_expertise1",
				"cumul_expertise2",
				"cumul_expertise3",
				"cumul_expertise4",
				"cumul_expertise5",
				"nb_barrages",
				"cumul_score", 
				"bio01",
				"bio08",
				"bio09" ,                 
				"bio10",
				"bio11",           
				"altitude"  ,
				"pente",
				"amat_ligne",
				"amat_engin" ,            
				"distance_mer",
				"nb_barrages" , 
				"distance_source",   
				"pro_fluviaux" ,
				"civelle_pro"  ,
				"distance_relative")]
cor=symnum(clS <-cor(corjeufinal,use = "complete"))
print(cor)
#corrélation entre variables températures

# correlation barrages
corjeufinal=jeu_final[,c(
				"nb_barrages",
				"cumul_score",
				"cumul_expertise", 
				"bio01",
				"bio08",
				"bio09" ,                 
				"bio10",
				"bio11",                
				"distance_mer",
				"distance_relative")]
cor=symnum(clS <-cor(corjeufinal,use = "complete"))
print(cor)



#corrélation temp-altitude
plot(jeu_final$altitude, jeu_final$bio01)
cor.test(jeu_final$altitude, jeu_final$EXTRACT_BI,method="spearman")

plot(ers_full$altitude,ers_full$pente)
cor.test(ers_full$altitude,ers_full$pente,method="spearman")

plot(jeu_final$distance_relative,jeu_final$bio10)
cor.test(ers_full$dist_mer,ers_full$altitude,method="spearman")

plot(ers_full$distance_mer,ers_full$nb_barrages_aval)
cor.test(ers_full$distance_mer,ers_full$nb_barrages_aval,method="spearman")

plot(jeu_final$annee,jeu_final$altitude)
cor.test(ers_full$dist_mer,ers_full$nb_150,method="spearman")

plot(ers_full$altitude,log(ers_full$nb_150+1))
cor.test(ers_full$altitude,ers_full$nb_150,method="spearman")

plot(ers_full$nb_barrages_aval,log(ers_full$nb_150+1))
cor.test(ers_full$nb_barrages_aval,ers_full$densite,method="spearman")

(table(ers_full$surface_station))

#stat sur les NA par variable
apply(ers_full[,],2,function(x) sum(is.na(x)))

hist(jeu_final$distance_mer)
hist(jeu_final$distance_source_station)
hist(jeu_final$distance_relative)


plot(jeu_final$distance_mer,jeu_final$altitude,col=ifelse(jeu_final$nb_450==0,"black","blue"),pch="+")
plot(jeu_final$distance_mer,jeu_final$altitude,col=ifelse(jeu_final$nb_150_300==0,"black","blue"),pch="+")
points(jeu_final$distance_mer,jeu_final$altitude,col=ifelse(jeu_final$nb_150==0,NA,"red"))

plot(jeu_final$distance_mer,jeu_final$nb_barrages_aval,col=ifelse(jeu_final$nb_450==0,"black","blue"),pch="+")
plot(jeu_final$distance_mer,jeu_final$nb_barrages_aval,col=ifelse(jeu_final$nb_150_300==0,"black","blue"),pch="+")
points(jeu_final$distance_mer,jeu_final$nb_barrages_aval,col=ifelse(jeu_final$nb_150==0,NA,"red"))

par(mar=c(4,4,0,0)+.1,cex=2)
hist(jeu_final$annee,xlab="year",ylab="# of fishing operation",main="")
hist(ers_full$annee,xlab="year",ylab="# of fishing operation",main="")

table(jeu_final$bassin)

table(jeu_final$amat_ligne)

plot(a_reinserer$effectif,a_reinserer$estime)
cor.test(a_reinserer$effectif,a_reinserer$estime)
summary(lm(a_reinserer$estime~a_reinserer$effectif))

with(jeu_final[jeu_final$effectif>0,],hist(effectif/surface_station*100))

############################################################
# modèle
############################################################
summary(jeu_final)

### Stat sur expertise
#hist(jeu_final$pourc_NA_expertise)         
#plot((1:dim(jeu_final)[1])/dim(jeu_final)[1],sort(jeu_final$pourc_NA_score,decreasing=TRUE),ylab="%NA score",xlab="%opérations")
#matrix(c(seq(0,4500,500)[-1],sort(jeu_final$pourc_NA_expertise,decreasing=FALSE)[seq(0,4500,500)]),nrow=2,byrow=T)   
#donc en virant 79 à 85% de NA on vire 1000 à 1500 stations

### Stat sur score
#hist(jeu_final$pourc_NA_score)         
#plot(sort(jeu_final$pourc_NA_score,decreasing=TRUE),(1:dim(jeu_final)[1])/dim(jeu_final)[1],xlab="%NA score",ylab="%opérations")
#matrix(c(seq(0,4500,500)[-1],sort(jeu_final$pourc_NA_score,decreasing=FALSE)[seq(0,4500,500)]),nrow=2,byrow=T)  
#donc en virant 79 à 85% de NA on vire 1000 à 1500 stations
#sort(jeu_final£pourc_NA_score,decreasing=False)
# matrix(c(seq(0,4500,500)[-1],sort(jeu_final$pourc_NA_score,decreasing=FALSE)[seq(0,4500,500)]),nrow=2,byrow=T) 
### Stat sur dénivelé
#hist(jeu_final$pourc_NA_denivele)         
#plot(sort(jeu_final$pourc_NA_denivele,decreasing=TRUE),(1:dim(jeu_final)[1])/dim(jeu_final)[1],xlab="%NA denivele",ylab="%opérations")
#matrix(c(seq(0,4500,500)[-1],sort(jeu_final$pourc_NA_denivele,decreasing=TRUE)[seq(0,4500,500)]),nrow=2,byrow=T) 
#donc en virant 70 à 80% de NA on vire 1000 à 1500 stations

matrix(c(seq(0,4500,500)[-1],sort(jeu_final[,"pourc_NA_score"],decreasing=FALSE)[seq(0,4500,500)]),nrow=2,byrow=T)  
#On choisit de ne garder que 500 stations (NA=421%) 

#### Création d'un nouveau jeu de données jeu_final_bar qui ne prend en compte que les stations qui ont 50% de NA ou moins
station_score_na=(jeu_final$pourc_NA_score<0.5)#Qu'on prenne pourc_NA sur score ou expertise revient au mm -->très bonne corrélation

# modèle complet
#


#distribution densité et nb
hist(jeu_final[,"d_450_600"],breaks=1000)
hist(jeu_final[,"d_450_600"],xlim=c(0,10),breaks=1000)
hist(jeu_final[jeu_final$nb_450_600>0,"d_450_600"],xlim=c(0,10),1000)
plot(table(jeu_final[,"nb_450_600"]))
plot(table(jeu_final[jeu_final$nb_450_600>0,"nb_450_600"]))
# --> on choisit de modéliser densité avec modèle delta-gamma

source("EDAcommun/prg/outils/aide_modele.R")

runif(1) #pb initialisation de random.seed

plot(table(jeu_final[jeu_final$methode_prospection=="partielle sur berges","effort"]))
######################################################
# modèle delta = regréssion logistique
######################################################
require(gam)
require(PresenceAbsence)
require(car)
#as.factor(annee)+s(distance_mer)+presence_civelle+methode_prospection+s(effort)+coeff+cumul_expertise5+s(bio01)+s(cumul_expertise_pred)+s(nb_barragesppm)

#select=jeu_final$pourc_NA_score<0.5
select=rep(TRUE,nrow(jeu_final))
# 09 = température du trimestre le plus sec
# sur la proba de présence, le facteur qualité ROM n'explique presque rien    
modele_densite_presence=gam(d>0~methode_prospection+s(distance_mer)+s(effort)+s(bio10)+as.factor(annee)+s(cumul_expertise_pred),data=jeu_final[select,],family=binomial(link=logit))
#dfd=data.frame(drop1(modele_densite_presence))
#dfd[order(dfd$AIC,decreasing = T),]
summary(modele_densite_presence)
#x11()
#plot(modele_densite_presence,residuals=F,se=F,ask=F)

DATA=data.frame(jeu_final[select,"code_operation"],jeu_final[select,"effectif"]>0,predict(modele_densite_presence,type="response"))
(matrice_confusion=cmx(DATA,threshold = 0.6))
(aic=AIC(modele_densite_presence))
#coef(modele_densite_presence)
df=modele_densite_presence$df.residual
(pdev=(1-deviance(modele_densite_presence)/modele_densite_presence$null.deviance))
pbcl=sum(diag(matrice_confusion))/sum(matrice_confusion)
pcp=matrice_confusion[1,1]/sum (matrice_confusion[,1])
acp=matrice_confusion[2,2]/sum (matrice_confusion[,2])
(K=Kappa(matrice_confusion))
(a_afficher=c(round(df),round(aic),round(as.numeric(K[1]),3),round(100*c(pbcl,pcp,acp),0)))
ex(a_afficher)
presence.absence.summary(DATA)
#save(modele_densite_presence,file= "EDALB/modele/modele_densite_presence_cumul_exp_pred_tt_CORRIGEEBIO10.Rdata")

######################################################
#modele densité
######################################################
#select=jeu_final$pourc_NA_score<0.5&jeu_final$d>0
select=jeu_final$d_450>0 
# 10 = température du trimestre le plus chaud    
#
modele_densite=gam(d_450~as.factor(annee)+s(distance_mer)+methode_prospection+presence_civelle+as.factor(qualite_ROM_2002)+zone1+s(bio10)+s(cumul_expertise_pred),data=jeu_final[select,],family=Gamma(link=log))

#dfd=data.frame(drop1(modele_densite))
#dfd[order(dfd$AIC,decreasing = T),]
#summary(modele_densite)
plot(modele_densite,residuals=F,se=T,ask=F)
#AIC(modele_densite)
#Anova(modele_densite)
(aic=AIC(modele_densite))
#coef(modele_densite_presence)
df=modele_densite$df.residual
(pdev=(1-deviance(modele_densite)/modele_densite$null.deviance))
(a_afficher=c(round(df),round(aic)))
ex(a_afficher)


test_distribution(modele_densite,graph=1)
test_distribution(modele_densite,graph=2)
plot(modele_densite$y,modele_densite$y-modele_densite$fitted.value,xlim=c(0,20))
plot(modele_densite$y,modele_densite$fitted.value)
abline(a=0,b=1)
save(modele_densite,file= "EDALB/modele/modele_densite_cumul_exp_pred_450_tt.Rdata")

# modèle delta = regréssion logistique 
modele_150_presence=gam(nb_150>0 ~ s(distance_mer)+cumul_expertise0+s(cumul_expertise1)+s(cumul_expertise2)+s(cumul_expertise3)+s(cumul_expertise4)+(cumul_expertise5),data=jeu_final,family=binomial(link=logit))
summary(modele_150_presence)
plot(modele_150_presence,page=1,se=FALSE,scale=0)


plot(rep(seq(0,1000,10),3),predict(modele_150,newdata=expand.grid(distance_mer=seq(0,1000,10),surface_station=c(10,100,1000)),type="response"))

jeu_450=jeu_final[jeu_final$nb_450_600>0,]
modele_450_positive=gam(d_450_600 ~ s(distance_mer) +s(bio11)+s(cumul_expertise)+s(annee),data=jeu_450,family=Gamma(link=log))
summary(modele_150_positive)
plot(modele_150_positive,page=1,se=FALSE,residuals=FALSE,scale=0)
test_distribution(modele_150_positive,graph=1)
plot(modele_150_positive$y,modele_150_positive$y-modele_150_positive$fitted.value,xlim=c(0,20))
plot(modele_150_positive$y,modele_150_positive$fitted.value,xlim=c(0,20))

##################"
# analyse des modèles méthode laurent
#####################
source("EDAcommun/prg/outils/effet.R")  
f_modele_bis(effet1=c(
				"s(distance_mer)","s(effort)","methode_prospection","s(annee)","moyen_prospection","as.factor(objectif_peche)","s(bio01)","s(bio08)","s(bio09)","s(bio10)","s(bio11)","s(altitude)","s(pente)","as.factor(presence_civelle)","as.factor(qualite_ROM_2002)","s(distance_relative,k=4)","s(distance_mer)","s(distance_source)","as.factor(noeud_mer))"),
		effet2=c("s(nb_barrages)","s(cumul_score)","s(cumul_denivele)","s(cumul_expertise_pred)","s(nb_barragesppm)","s(cumul_expertise5)+s(coefftr4)","s(coefftr)","s(cumul_expertise)","s(nombre_barrages_expertisés)"),
		y="d")

modele=f_modele_bis(effet1=c(
				"s(distance_mer)","s(effort)","methode_prospection","as.factor(annee)","s(bio01)","s(bio08)","s(bio09)","s(bio10)","s(bio11)","s(altitude)","s(pente)","as.factor(presence_civelle)","as.factor(qualite_ROM_2002)","s(distance_relative,k=4)","s(distance_mer)","s(distance_source)","as.factor(noeud_mer))" ) ,
		effet2=c("s(nb_barrages)","s(cumul_score)","s(cumul_denivele)","s(cumul_expertise_pred)","s(nb_barragesppm)","s(coefftr)","s(cumul_expertise)","s(coefftr)"),
		y="d")

result=gamaic(modele,poids=NULL,data=jeu_final[select,],family=Gamma(link=log)) 
print.aic.glm(resultat=result,nb_model=10,delta.aic=NULL,kappa=FALSE,
		nb_digit_aic=1)
# On oublie moyen prospection
#   table(jeu_final[,"moyen_prospection"],jeu_final[,"methode_prospection"])
# On oublie objectif pêche   
#   table(jeu_final[,"methode_prospection"],jeu_final[,"objectif_peche"])





#Essai Céline
#Nb total d'anguilles jaunes
x11()
plot(ers$nbtotalclasstail~ers$annee)
x11()
plot(ers$nbtotalclasstail~ers$mois)
x11()
plot(ers$nbtotalclasstail~ers$semaine)
x11()
hist(ers$semaine,breaks=length(levels(as.factor(ers$semaine))))
x11()
boxplot(ers$nbtotalclasstail~ers$semaine)

#Densité d'anguilles jaunes
x11()
plot(ers$d~ers$annee)
x11()
plot(ers$d~ers$mois)
x11()
plot(ers$d~ers$semaine)
x11()
boxplot(ers$d~ers$semaine)

#Nbclasstail en fonction des différentes variables environnementale


#Densité
#c(d,d_150,d_150_300,d_300_450,d_450_600,d_600_750,d_750_900)

#######FIN DONNEES CONSERVEES

############################################################
# manipulation des données
############################################################
source("EDACCM/init.r")

#chargement des données
load(file=paste(datawd,"/dataEDAccm/simple.RData",sep=""))
# exploring the data
summary(simple)
nas=apply(simple,2,function(X)sum(is.na(X)))/nrow(simple)
nas=nas[nas>0]
# Pourcentage de valeurs NA
print(round(nas*100))

Ndata<-nrow(simple)

# variables
simple=simple[,!colnames(simple)%in%c("op_listeespecescibles",
				"op_longprospdroit",
				"op_longprospgauche",
				"op_longsdt",
				"op_largprospdroit",
				"op_largprospgauche",
				"op_nbrsondage",
				"op_nbrzones",
				"st_distancemer",
				"op_largsdt",
				"ta_code")]
nas=apply(simple,2,function(X)sum(is.na(X)))/nrow(simple)
nas=nas[nas>0]
nas

#Création d'un numéro pour chaque gid (commence à 1 ! et sans trous )
Num<-max(simpl$gid)
for(i in 1:Ndata){
	Num[i]<-which(simple$gid[i]==simple$gid[!(duplicated(simple$gid))])
}


# pour avoir toujours le même nb de données            
jeu_complet=apply(simple[,!(names(simple)%in% c("ot_estestime","largeur_station","op_cs_profmoyen","longueur_station","surface_station"))],1,function(x) sum(is.na(x)))==0  & (simple$effort < 2500) & (simple$annee>1980) & (simple$annee<=2008) #& (simple$bassin!=1) #& (simple$bassin!=6)
colnames(simple)
#nb de lignes complètes
sum(jeu_complet)
#extrait les pêches complètes où l'effectif a été estimé
possibilite_estime=!is.na(simple[jeu_complet,"estime"]) & simple[jeu_complet,"methodeprospection"]=="complete" 
a_reinserer=simple[jeu_complet,][possibilite_estime,]
a_reinserer$methode_prospection="complète.estime"
#hypo = efficacité idem sur chaque classe de taille
a_reinserer$nb_150=ifelse(a_reinserer$effectif==0,0,round(a_reinserer$nb_150 / a_reinserer$effectif * a_reinserer$estime))
a_reinserer$nb_150_300=ifelse(a_reinserer$effectif==0,0,round(a_reinserer$nb_150_300 / a_reinserer$effectif * a_reinserer$estime))
a_reinserer$nb_300_450=ifelse(a_reinserer$effectif==0,0,round(a_reinserer$nb_300_450 / a_reinserer$effectif * a_reinserer$estime))
a_reinserer$nb_450_600=ifelse(a_reinserer$effectif==0,0,round(a_reinserer$nb_450_600 / a_reinserer$effectif * a_reinserer$estime))
a_reinserer$nb_600_750=ifelse(a_reinserer$effectif==0,0,round(a_reinserer$nb_600_750 / a_reinserer$effectif * a_reinserer$estime))
a_reinserer$nb_750_900=ifelse(a_reinserer$effectif==0,0,round(a_reinserer$nb_750_900 / a_reinserer$effectif * a_reinserer$estime))
a_reinserer$nb_900=ifelse(a_reinserer$effectif==0,0,round(a_reinserer$nb_900 / a_reinserer$effectif * a_reinserer$estime))

#constitue un jeu final où les pêche complète ont à la fois le premier passage et l'effectif estimé (doublon des opérations donc)
levels(simple$methode_prospection)=c(levels(simple$methode_prospection),"complète.estime")
jeu_final=ajout_data(simple[jeu_complet,],a_reinserer)
#jeu_final=a_reinserer     #options que les pêche complètes estimées
plot(simple$effectif,simple$estime)

table(jeu_final$methode_prospection)

#calcul des densités (#/100m²)
jeu_final$d_150=jeu_final$nb_150/jeu_final$effort*100
jeu_final$d_150_300=jeu_final$nb_150_300/jeu_final$effort*100
jeu_final$d_300_450=jeu_final$nb_300_450/jeu_final$effort*100
jeu_final$d_450_600=jeu_final$nb_450_600/jeu_final$effort*100
jeu_final$d_600_750=jeu_final$nb_600_750/jeu_final$effort*100
jeu_final$d_750_900=jeu_final$nb_750_900/jeu_final$effort*100
jeu_final$d_900=jeu_final$nb_900/jeu_final$effort*100
jeu_final$d=jeu_final$effectif/jeu_final$effort*100
jeu_final$nb_450=rowSums(jeu_final[,c("nb_450_600","nb_600_750","nb_750_900","nb_900")],na.rm=T)
jeu_final$d_450=rowSums(jeu_final[,c("d_450_600","d_600_750","d_750_900","d_900")],na.rm=T)

# choix des stations ou le transport des civelles a été effectué

annee_transport=c(1997,1998,1998,1998,1999)
station=c('04410033','04180035','04180047','04450013','04030012')
 codes_ope_a_retirer=vector()
for (i in 1:length(station)){
codes_ope=jeu_final$code_operation[as.character(jeu_final$code_station)%in%station[i] ]

annees=jeu_final$annee[as.character(jeu_final$code_station)%in%station[i] ]>annee_transport[i]

 cat(paste("i=",i,"nbope=",length(codes_ope),"nbope>date=",sum(jeu_final$code_operation%in%codes_ope[annees]),"\n"))
 codes_ope_a_retirer=c(codes_ope_a_retirer,codes_ope[annees])

}
# soit on vire la station
#jeu_final=jeu_final[!jeu_final$code_operation%in%codes_ope_a_retirer,]
# soit on rajoute un facteur
jeu_final$transport=FALSE
jeu_final[jeu_final$code_operation%in%codes_ope_a_retirer,"transport"]=TRUE
#write.table(jeu_final,file="EDALB/data/extraction_parametre_Marion/jeu_final.txt",col.names = TRUE,sep=";")

jeu_final$coefftr=jeu_final$cumul_expertise0*1+jeu_final$cumul_expertise1*3+ jeu_final$cumul_expertise2*7+jeu_final$cumul_expertise3*20+jeu_final$cumul_expertise4*55+jeu_final$cumul_expertise5*150
jeu_final$coefftr4=jeu_final$cumul_expertise0*0+jeu_final$cumul_expertise1*0.1+ jeu_final$cumul_expertise2*0.4+jeu_final$cumul_expertise3*2+jeu_final$cumul_expertise4*10

jeu_final$coeff=jeu_final$cumul_expertise0+jeu_final$cumul_expertise1+ jeu_final$cumul_expertise2+jeu_final$cumul_expertise3+jeu_final$cumul_expertise4



jeu_final$zone=substr(jeu_final$cgenelin,1,2)

jeu_final$zone1=substr(jeu_final$zone,0,1)

jeu_final$zone[jeu_final$zone=="J-"|jeu_final$zone=="J7"|jeu_final$zone=="J8"|jeu_final$zone=="J9"]="4VIL"
jeu_final$zone[jeu_final$zone=="J4"|jeu_final$zone=="J5"|jeu_final$zone=="J6"]="3BRE_sud"

jeu_final$zone[jeu_final$zone=="J2"|jeu_final$zone=="J3"]="1BRE_ouest"
jeu_final$zone[jeu_final$zone=="J0"|jeu_final$zone=="J1"]="0BRE_Nord"
jeu_final$zone1[jeu_final$zone1=="J"]=jeu_final$zone[jeu_final$zone1=="J"]
jeu_final$zone1[jeu_final$zone1=="K"|jeu_final$zone1=="L"|jeu_final$zone1=="M"|jeu_final$zone1=="-"]="5LOIRE"
jeu_final$zone1[jeu_final$zone1=="N"]="6SEVRE"
#jeu_final$zone1[jeu_final$zone1=="Z"]="7Iles"
summary(as.factor(jeu_final$zone1))
jeu_final$zone1=as.factor(jeu_final$zone1)


#save(jeu_final,file="EDALB/data/extraction_parametre_Marion/jeu_donnee_complet_traite.RData")
load(file="EDALB/data/extraction_parametre_Marion/jeu_donnee_complet_traite.RData")
############################################################
# statistiques descriptives et graph
############################################################
corjeufinal=jeu_final[,c(
"surface_station" ,
"cumul_expertise",
"cumul_expertise0" ,
"cumul_expertise1",
"cumul_expertise2",
"cumul_expertise3",
"cumul_expertise4",
"cumul_expertise5",
"nb_barrages",
"cumul_score", 
"bio01",
"bio08",
"bio09" ,                 
"bio10",
"bio11",           
"altitude"  ,
 "pente",
 "amat_ligne",
 "amat_engin" ,            
"distance_mer",
 "nb_barrages" , 
"distance_source",   
"pro_fluviaux" ,
"civelle_pro"  ,
"distance_relative")]
 cor=symnum(clS <-cor(corjeufinal,use = "complete"))
print(cor)
#corrélation entre variables températures

# correlation barrages
corjeufinal=jeu_final[,c(
"nb_barrages",
"cumul_score",
"cumul_expertise", 
"bio01",
"bio08",
"bio09" ,                 
"bio10",
"bio11",                
"distance_mer",
"distance_relative")]
 cor=symnum(clS <-cor(corjeufinal,use = "complete"))
print(cor)



#corrélation temp-altitude
plot(jeu_final$altitude, jeu_final$bio01)
cor.test(jeu_final$altitude, jeu_final$EXTRACT_BI,method="spearman")

plot(simple$altitude,simple$pente)
cor.test(simple$altitude,simple$pente,method="spearman")

plot(jeu_final$distance_relative,jeu_final$bio10)
cor.test(simple$dist_mer,simple$altitude,method="spearman")

plot(simple$distance_mer,simple$nb_barrages_aval)
cor.test(simple$distance_mer,simple$nb_barrages_aval,method="spearman")

plot(jeu_final$annee,jeu_final$altitude)
cor.test(simple$dist_mer,simple$nb_150,method="spearman")

plot(simple$altitude,log(simple$nb_150+1))
cor.test(simple$altitude,simple$nb_150,method="spearman")

plot(simple$nb_barrages_aval,log(simple$nb_150+1))
cor.test(simple$nb_barrages_aval,simple$densite,method="spearman")

(table(simple$surface_station))

#stat sur les NA par variable
apply(simple[,],2,function(x) sum(is.na(x)))

hist(jeu_final$distance_mer)
hist(jeu_final$distance_source_station)
hist(jeu_final$distance_relative)


plot(jeu_final$distance_mer,jeu_final$altitude,col=ifelse(jeu_final$nb_450==0,"black","blue"),pch="+")
plot(jeu_final$distance_mer,jeu_final$altitude,col=ifelse(jeu_final$nb_150_300==0,"black","blue"),pch="+")
points(jeu_final$distance_mer,jeu_final$altitude,col=ifelse(jeu_final$nb_150==0,NA,"red"))

plot(jeu_final$distance_mer,jeu_final$nb_barrages_aval,col=ifelse(jeu_final$nb_450==0,"black","blue"),pch="+")
plot(jeu_final$distance_mer,jeu_final$nb_barrages_aval,col=ifelse(jeu_final$nb_150_300==0,"black","blue"),pch="+")
points(jeu_final$distance_mer,jeu_final$nb_barrages_aval,col=ifelse(jeu_final$nb_150==0,NA,"red"))

par(mar=c(4,4,0,0)+.1,cex=2)
hist(jeu_final$annee,xlab="year",ylab="# of fishing operation",main="")
hist(simple$annee,xlab="year",ylab="# of fishing operation",main="")

table(jeu_final$bassin)

table(jeu_final$amat_ligne)

plot(a_reinserer$effectif,a_reinserer$estime)
cor.test(a_reinserer$effectif,a_reinserer$estime)
summary(lm(a_reinserer$estime~a_reinserer$effectif))

with(jeu_final[jeu_final$effectif>0,],hist(effectif/surface_station*100))

############################################################
# modèle
############################################################
summary(jeu_final)

### Stat sur expertise
#hist(jeu_final$pourc_NA_expertise)         
#plot((1:dim(jeu_final)[1])/dim(jeu_final)[1],sort(jeu_final$pourc_NA_score,decreasing=TRUE),ylab="%NA score",xlab="%opérations")
#matrix(c(seq(0,4500,500)[-1],sort(jeu_final$pourc_NA_expertise,decreasing=FALSE)[seq(0,4500,500)]),nrow=2,byrow=T)   
#donc en virant 79 à 85% de NA on vire 1000 à 1500 stations

### Stat sur score
#hist(jeu_final$pourc_NA_score)         
#plot(sort(jeu_final$pourc_NA_score,decreasing=TRUE),(1:dim(jeu_final)[1])/dim(jeu_final)[1],xlab="%NA score",ylab="%opérations")
#matrix(c(seq(0,4500,500)[-1],sort(jeu_final$pourc_NA_score,decreasing=FALSE)[seq(0,4500,500)]),nrow=2,byrow=T)  
#donc en virant 79 à 85% de NA on vire 1000 à 1500 stations
#sort(jeu_final£pourc_NA_score,decreasing=False)
 # matrix(c(seq(0,4500,500)[-1],sort(jeu_final$pourc_NA_score,decreasing=FALSE)[seq(0,4500,500)]),nrow=2,byrow=T) 
### Stat sur dénivelé
#hist(jeu_final$pourc_NA_denivele)         
#plot(sort(jeu_final$pourc_NA_denivele,decreasing=TRUE),(1:dim(jeu_final)[1])/dim(jeu_final)[1],xlab="%NA denivele",ylab="%opérations")
#matrix(c(seq(0,4500,500)[-1],sort(jeu_final$pourc_NA_denivele,decreasing=TRUE)[seq(0,4500,500)]),nrow=2,byrow=T) 
#donc en virant 70 à 80% de NA on vire 1000 à 1500 stations

matrix(c(seq(0,4500,500)[-1],sort(jeu_final[,"pourc_NA_score"],decreasing=FALSE)[seq(0,4500,500)]),nrow=2,byrow=T)  
#On choisit de ne garder que 500 stations (NA=421%) 

#### Création d'un nouveau jeu de données jeu_final_bar qui ne prend en compte que les stations qui ont 50% de NA ou moins
station_score_na=(jeu_final$pourc_NA_score<0.5)#Qu'on prenne pourc_NA sur score ou expertise revient au mm -->très bonne corrélation

# modèle complet
#


#distribution densité et nb
hist(jeu_final[,"d_450_600"],breaks=1000)
hist(jeu_final[,"d_450_600"],xlim=c(0,10),breaks=1000)
hist(jeu_final[jeu_final$nb_450_600>0,"d_450_600"],xlim=c(0,10),1000)
plot(table(jeu_final[,"nb_450_600"]))
plot(table(jeu_final[jeu_final$nb_450_600>0,"nb_450_600"]))
# --> on choisit de modéliser densité avec modèle delta-gamma

source("EDAcommun/prg/outils/aide_modele.R")

runif(1) #pb initialisation de random.seed

plot(table(jeu_final[jeu_final$methode_prospection=="partielle sur berges","effort"]))
######################################################
# modèle delta = regréssion logistique
######################################################
require(gam)
require(PresenceAbsence)
require(car)
#as.factor(annee)+s(distance_mer)+presence_civelle+methode_prospection+s(effort)+coeff+cumul_expertise5+s(bio01)+s(cumul_expertise_pred)+s(nb_barragesppm)

#select=jeu_final$pourc_NA_score<0.5
select=rep(TRUE,nrow(jeu_final))
# 09 = température du trimestre le plus sec
# sur la proba de présence, le facteur qualité ROM n'explique presque rien    
modele_densite_presence=gam(d>0~methode_prospection+s(distance_mer)+s(effort)+s(bio10)+as.factor(annee)+s(cumul_expertise_pred),data=jeu_final[select,],family=binomial(link=logit))
#dfd=data.frame(drop1(modele_densite_presence))
#dfd[order(dfd$AIC,decreasing = T),]
summary(modele_densite_presence)
#x11()
#plot(modele_densite_presence,residuals=F,se=F,ask=F)

DATA=data.frame(jeu_final[select,"code_operation"],jeu_final[select,"effectif"]>0,predict(modele_densite_presence,type="response"))
(matrice_confusion=cmx(DATA,threshold = 0.6))
(aic=AIC(modele_densite_presence))
#coef(modele_densite_presence)
df=modele_densite_presence$df.residual
(pdev=(1-deviance(modele_densite_presence)/modele_densite_presence$null.deviance))
pbcl=sum(diag(matrice_confusion))/sum(matrice_confusion)
pcp=matrice_confusion[1,1]/sum (matrice_confusion[,1])
acp=matrice_confusion[2,2]/sum (matrice_confusion[,2])
(K=Kappa(matrice_confusion))
(a_afficher=c(round(df),round(aic),round(as.numeric(K[1]),3),round(100*c(pbcl,pcp,acp),0)))
ex(a_afficher)
presence.absence.summary(DATA)
#save(modele_densite_presence,file= "EDALB/modele/modele_densite_presence_cumul_exp_pred_tt_CORRIGEEBIO10.Rdata")

######################################################
#modele densité
######################################################
#select=jeu_final$pourc_NA_score<0.5&jeu_final$d>0
select=jeu_final$d_450>0 
# 10 = température du trimestre le plus chaud    
#
modele_densite=gam(d_450~as.factor(annee)+s(distance_mer)+methode_prospection+presence_civelle+as.factor(qualite_ROM_2002)+zone1+s(bio10)+s(cumul_expertise_pred),data=jeu_final[select,],family=Gamma(link=log))

#dfd=data.frame(drop1(modele_densite))
#dfd[order(dfd$AIC,decreasing = T),]
#summary(modele_densite)
plot(modele_densite,residuals=F,se=T,ask=F)
#AIC(modele_densite)
#Anova(modele_densite)
(aic=AIC(modele_densite))
#coef(modele_densite_presence)
df=modele_densite$df.residual
(pdev=(1-deviance(modele_densite)/modele_densite$null.deviance))
(a_afficher=c(round(df),round(aic)))
ex(a_afficher)


test_distribution(modele_densite,graph=1)
test_distribution(modele_densite,graph=2)
plot(modele_densite$y,modele_densite$y-modele_densite$fitted.value,xlim=c(0,20))
plot(modele_densite$y,modele_densite$fitted.value)
abline(a=0,b=1)
save(modele_densite,file= "EDALB/modele/modele_densite_cumul_exp_pred_450_tt.Rdata")

# modèle delta = regréssion logistique 
modele_150_presence=gam(nb_150>0 ~ s(distance_mer)+cumul_expertise0+s(cumul_expertise1)+s(cumul_expertise2)+s(cumul_expertise3)+s(cumul_expertise4)+(cumul_expertise5),data=jeu_final,family=binomial(link=logit))
summary(modele_150_presence)
plot(modele_150_presence,page=1,se=FALSE,scale=0)


plot(rep(seq(0,1000,10),3),predict(modele_150,newdata=expand.grid(distance_mer=seq(0,1000,10),surface_station=c(10,100,1000)),type="response"))

jeu_450=jeu_final[jeu_final$nb_450_600>0,]
modele_450_positive=gam(d_450_600 ~ s(distance_mer) +s(bio11)+s(cumul_expertise)+s(annee),data=jeu_450,family=Gamma(link=log))
summary(modele_150_positive)
plot(modele_150_positive,page=1,se=FALSE,residuals=FALSE,scale=0)
test_distribution(modele_150_positive,graph=1)
plot(modele_150_positive$y,modele_150_positive$y-modele_150_positive$fitted.value,xlim=c(0,20))
plot(modele_150_positive$y,modele_150_positive$fitted.value,xlim=c(0,20))

##################"
# analyse des modèles méthode laurent
#####################
source("EDAcommun/prg/outils/effet.R")  
f_modele_bis(effet1=c(
 "s(distance_mer)","s(effort)","methode_prospection","s(annee)","moyen_prospection","as.factor(objectif_peche)","s(bio01)","s(bio08)","s(bio09)","s(bio10)","s(bio11)","s(altitude)","s(pente)","as.factor(presence_civelle)","as.factor(qualite_ROM_2002)","s(distance_relative,k=4)","s(distance_mer)","s(distance_source)","as.factor(noeud_mer))"),
 effet2=c("s(nb_barrages)","s(cumul_score)","s(cumul_denivele)","s(cumul_expertise_pred)","s(nb_barragesppm)","s(cumul_expertise5)+s(coefftr4)","s(coefftr)","s(cumul_expertise)","s(nombre_barrages_expertisés)"),
 y="d")
 
 modele=f_modele_bis(effet1=c(
 "s(distance_mer)","s(effort)","methode_prospection","as.factor(annee)","s(bio01)","s(bio08)","s(bio09)","s(bio10)","s(bio11)","s(altitude)","s(pente)","as.factor(presence_civelle)","as.factor(qualite_ROM_2002)","s(distance_relative,k=4)","s(distance_mer)","s(distance_source)","as.factor(noeud_mer))" ) ,
 effet2=c("s(nb_barrages)","s(cumul_score)","s(cumul_denivele)","s(cumul_expertise_pred)","s(nb_barragesppm)","s(coefftr)","s(cumul_expertise)","s(coefftr)"),
 y="d")
 
result=gamaic(modele,poids=NULL,data=jeu_final[select,],family=Gamma(link=log)) 
print.aic.glm(resultat=result,nb_model=10,delta.aic=NULL,kappa=FALSE,
  nb_digit_aic=1)
 # On oublie moyen prospection
 #   table(jeu_final[,"moyen_prospection"],jeu_final[,"methode_prospection"])
 # On oublie objectif pêche   
 #   table(jeu_final[,"methode_prospection"],jeu_final[,"objectif_peche"])


##### TEMPERATURE
#...........................................................
#Création d'un numéro pour chaque gid (commence à 1 ! et sans trous )
#Ce qui nous permettra de récuperer par la suite seulement les stations suivies sans interruption
#sur une certaine période
#et de travailler correctement pour la programmation, avec des matrices ou autres 
Ndata<-dim(tmp)[1]
Num<-max(tmp$gridid)
for(i in 1:Ndata){
	Num[i]<-which(tmp$gridid[i]==tmp$gridid[!(duplicated(tmp$gridid))])
}
tmp$Num<-Num

NNum<-length(levels(as.factor(tmp$Num)))
Nyear<-length(as.numeric(min(tmp$year)):as.numeric(max(tmp$year)))
tmpwinter<-array(NA,c(Ntmp,Nyear))
system.time(
for(i in 1:NNum){
	for(j in (as.numeric(min(tmp$year))+1):as.numeric(max(tmp$year))){
		tmpwinter[i,j-as.numeric(min(tmp$year))+1]<-sum(tmp$value[tmp$month=="12"&tmp$year==(j-1)&tmp$Num==i],
						   tmp$value[tmp$month=="1"&tmp$year==j&tmp$Num==i],
						   tmp$value[tmp$month=="2"&tmp$year==j&tmp$Num==i])/3
	}
}
)
tmpwinter<-as.data.frame(tmpwinter)
tw<-tmpwinter
names(tmpwinter)<-paste("w",as.numeric(min(tmp$year)):as.numeric(max(tmp$year)),sep="")

tmpsummer<-tapply(tmp$value[tmp$season=="summer"],list(tmp$Num[tmp$season=="summer"],tmp$year[tmp$season=="summer"]),mean) 
tmpsummer<-as.data.frame(tmpsummer)
names(tmpsummer)<-as.numeric(min(tmp$year)):as.numeric(max(tmp$year))

eval(parse(test=paste(paste("w",i,sep=""))))


tmp$value[tmp$month=="12"&tmp$year==j-1&tmp$Num==i]
  


wintertemp<-tmp@datatemp[,c(1,grep("winter",colnames(tmp@datatemp)))]

colnames(wintertemp)<-gsub("winter","",colnames(wintertemp))

for (i in 1: nrow(bd_map@databdmap)){
	
	annee=bd_map@databdmap$annee[i]
	
	gid=bd_map@databdmap$gid[i]
	
	# the value is either null or of length 1
	
	if (!is.null(wintertempyear[wintertempyear$gid==gid,as.character(annee)]))      {
		
		stopifnot(length(wintertempyear[wintertempyear$gid==gid,as.character(annee)])==1)
		
		bd_map@databdmap$winteryear[i]<-wintertempyear[wintertempyear$gid==gid,as.character(annee)]
		
	} else bd_map@databdmap$winteryear[i]<-NA
	
}


#Analyse exploratoire des données
#library(lattice)
x11()
histogram(~ers$ot_effectif[ers$ot_effectif>0])
x11()
histogram(~log(ers$ot_effectif[ers$ot_effectif>0]+0.5))
x11()
histogram(~log(ers$ot_effectif[ers$ot_effectif>0]+1))

histogram(~ers$ot_effectif[ers$ot_effectif>0]|ers$annee[ers$ot_effectif>0])
histogram(~ers$ot_effectif[ers$ot_effectif>0]|ers$op_cd_objectifpeche[ers$ot_effectif>0])
# Name : Density_dist_sea.R
# Date : Date
# Author: cedric.briand
###############################################################################


if(getUsername() == 'cedric.briand') setwd("C:/workspace/EDA/")
rivernetwork<-"RHT"
source("EDACCM/init.r")
#citation("sqldf")
#citation("RPostgreSQL")
#citation("RColorBrewer")
#citation("plyr")
#citation("ggplot2")
#citation("stargazer")
#citation("visreg")
#citation("mgcv")
#citation("PresenceAbsence")
graphics.off() 
require(sqldf)
require(RPostgreSQL)
require(stacomirtools)
require(stringr)

#options(warn=-1)
options(sqldf.RPostgreSQL.user = "postgres", 
	sqldf.RPostgreSQL.password = passwordlocal,
	sqldf.RPostgreSQL.dbname = "eda2.2",
	sqldf.RPostgreSQL.host = "localhost",#  1.100.1.6
	sqldf.RPostgreSQL.port = 5432)
#t<-tryCatch(sqldf("select gid from rht.rhtvs2 limit 1"),error=function(e) e)
#is_simple_error <- function(x) inherits(x, "simpleError")
#if (is_simple_error(t)) stop("distant call using w3.eptb-vilaine.fr failed, check connection to the database")


baseODBCccm[1]<-"eda2"
baseODBC[1]<-"ouvragelb"
baseODBCdbeel[1]<-"dbeel"
baseODBCrht[1]<-"eda2rht"

options(warn=0)
setwd("C:/workspace/EDA/rapport2.2.1")
datawd<-"C:/workspace/EDAdata"
ddatawd<-"C:/workspace/EDAdata/rapport2.2.1/data/"
imgwd<-"C:/workspace/EDAdata/rapport2.2.1/images/"
edawd="C:/workspace/EDA/"
rapport<-"2018" #"2012" "2015" "2009" données céline 
secteur<-"France"

load(file=str_c(datawd,"/dataEDArht/predictions/",secteur,rapport,"erst.Rdata"))
load(file=paste(datawd,"/dataEDArht/predictions/ModelYearSsilver",secteur,rapport,"tail.RData",sep=""))	
ModelYearS[,31]
load(file=paste(datawd,"/dataEDArht/rht_",secteur,rapport,".RData",sep=""))
str(erst)
density_silver <- rowSums(ModelYearSsilver)/(rht$riverarea/100)
plot(rht$distance_sea,log(density_silver))

df<- data.frame(distance_sea=rht$distance_sea,density=density_silver)
df <- df[complete.cases(df),]
df <- df[df$density>0,]
lm(log(density)~distance_sea,data=df)

df$densite_pred=exp(-3.09-0.004*df$distance_sea) # distance_sea in km
points(df$distance_sea,log(df$densite_pred),col="red")

plot(df$distance_sea,df$densite_pred)


options(sqldf.RPostgreSQL.user = "postgres", 
	sqldf.RPostgreSQL.password = passwordlocal,
	sqldf.RPostgreSQL.dbname = "eda2.0",
	sqldf.RPostgreSQL.host = "localhost",#  1.100.1.6
	sqldf.RPostgreSQL.port = 5432)

rivers2<-sqldf("select dens_silver_pred, dmer, gid from spain.rivers")
rivers2$dens_silver_pred=exp(-3.09-0.004*rivers2$dmer/1000)
hist(rivers2$dens_silver_pred)
hist(rivers2$dens_silver_pred)


#----- rgt river width
#
with(rht,plot(largeur~sqrt(up_catchment_area)))

#lm(largeur~sqrt(up_catchment_area),data=rht)
#Call:
#    lm(formula = largeur ~ sqrt(up_catchment_area), data = rht)
#
#Coefficients:
#    (Intercept)  sqrt(up_catchment_area)  
#-0.2017750                0.0007914 
# file Main Ireland.R
# main lauching file for EDACCM in Ireland
# Author: edeeyto
# Author : CBriand for this year C14
###############################################################################
###ctrl r x2 to run a line of script
##need to load the inits before you do each section
## ca check other code by refering to the more senior R script
##e.g. BaseEdaCCMRiversegments
#setwd("C:/Users/cedric.briand/Documents/workspace/EDA/")
# C14 you might have changed your working directory
# C14 first updating everything from R3.0.1  update.packages(checkBuilt=TRUE, ask=FALSE)
# C14 If you run an install and are on windows 7 check that you are doing so as an administrator
# Otherwise it won't work.
source("EDACCM/init.r")
#########################"
# chargement des données###loading data
############################
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="gid",
		zonegeo="Ireland")
ccm<-loaddb(ccm)# C14 8644 lines

#C14 Here I have a crash, ODBC connexion fails. I have to edit the xlm file 
# in EDA/EDAload.xml In this file, my ODBC link is called eda2localn
# I need to check if it's in system/administration tools/odbc
# there you might see the 64 bit link if you are running in R 64 bit.
# If you are running R 32 bits on a 64 bits system you need to place a shortcut
# that will point to C:\Windows\SysWOW64\odbcad32.exe.
# I'm recreating the link so I'm using a postgres unicode driver for 64 bit
# Data source eda2local dbname eda server my IP of the server of localhost, usernames and password
# database. I've changed my password also so I need to change it in my xml file 
# If you have to redo all, you need to rerun init.r
#



#########################"
# calculation of distance to the sea
############################
ccm1<-distance_sea_fromnodes(ccm)
# C14 In my case I don't want to drop the content of my column
import_column(ccm1,newcolumn="cum_len_sea",newcolumntype="numeric",display=TRUE)
#########################"
# Calculation dams
############################
roeccm<-new("BaseEdaCCMriversegmentsROE",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="wso1_id",
		zonegeo="Ireland",
		joinschema="ireland",
		jointable="salmonbarriers_ccm_300",
		traveled_segments=vector())
roeccm<-loaddb(roeccm)
roeccm<-cumulated_dam_impact(roeccm)
col=colnames(roeccm@dataroe)[ colnames(roeccm@dataroe)!="wso1_id"]
stopifnot(all(roeccm@data[,"wso1_id"]==roeccm@dataroe[,"wso1_id"]))
roeccm@data[,col]<-roeccm@dataroe[,col]
for (i in c(3,5)){
	import_column(roeccm,col[i],newcolumntype="numeric",display=TRUE,askbeforeforefill=FALSE)
}

## OK this one is done ##
#############################
# Calculation of % clc
############################

##had to change the gid reference to wso1_id and western to ireland
clc<-new("BaseEdaCCMriversegmentsclc",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="wso1_id",
		zonegeo="Ireland",
		joinschema="clc",
		jointable="surf_area_ireland_final",
		traveled_segments=vector())
clc<-loaddb(clc,silent=FALSE)
upstream_area(clc,silent=TRUE,from=1,to=8644)
#upstream_area(clc,silent=TRUE,from=10001,to=20000)
#upstream_area(clc,silent=TRUE,from=20001,to=30000)

#not sure which of these worked - whetehr the number refers to the row number of the wso1id number. 
# this is the number of lines you should have less than 10000
###done to here 20th April with Celine

###############################################################################
# Réintégration des données clc au niveau du primary catchment
##################################################################################
verbose<-FALSE
clc<-new("BaseEdaCCMriversegmentsclc",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="wso1_id",
		zonegeo="Ireland",
		joinschema="clc",
		jointable="surf_area_ireland_final",
		traveled_segments=vector())
clc<-loaddb(clc,silent=FALSE)


##data from the clc database loaded: 8644 lines
##data from the riversegments loaded: 8644 lines

clc<-pass_joined_column(clc,newcolnames=c("catchment_area",
				"artificial_surfaces_11_13",
				"artificial_vegetated_14",
				"arable_land_21",
				"permanent_crops_22",
				"pastures_23",
				"heterogeneous_agricultural_24",
				"forest_31",
				"natural_32_33",
				"wetlands_4",
				"inland_waterbodies_51",
				"marine_water_52"))
the_col=c("catchment_area",
		"artificial_surfaces_11_13",
		"artificial_vegetated_14",
		"arable_land_21",
		"permanent_crops_22",
		"pastures_23",
		"heterogeneous_agricultural_24",
		"forest_31",
		"natural_32_33",
		"wetlands_4",
		"inland_waterbodies_51",
		"marine_water_52")
import_columns(clc,the_col,display=TRUE)

###think i have done to here 9/may

#########################"
# Calcul des distances à la source
############################
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="wso1_id",
		zonegeo="Ireland")
ccm<-loaddb(ccm)
#distance_source(ccm,silent=TRUE,from=1,to=nrow(data))



nrow(ccm)

distance_source(ccm,silent=TRUE,from=1)
distance_source(ccm,silent=TRUE,from=56250)
#have run to here 9/5/2012
#looks like there is data in the distance to source column anywhere shreve is >1
#########################"
# chargement des données
############################
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="wso1_id",
		zonegeo="Ireland")
ccm<-loaddb(ccm)
ccm@data$c_area<-ccm@data$catchment_area
ccm1<-stream_order(ccm,silent=FALSE) # calculates shreeve stream order
#Valider puis valider
import_column(ccm1,newcolumn="shree",newcolumntype="numeric",display=FALSE)
#this looks like Ok - there is a shree number in the column shree
####
#### here need to run first this to get area from the catchment table
#update ccm21.riversegments r set c_area=sub.c_area from
#(select r.wso1_id, area/1000000 as c_area from ccm21.riversegments r join ccm21.catchments c on c.wso1_id=r.wso1_id where r.wso1_id in (select wso1_id from europe.wso1 where area ='Ireland')) sub
#where sub.wso1_id=r.wso1_id
####
####
# object<-ccm
ccm2<-bassin_area(ccm,silent=FALSE)
#vérification : ccm2@data[ccm2@data$wso_id=="304532",c("wso_id","wso1_id","catchment_area","up_catchment_area","up_area")]
import_column(ccm2,newcolumn="up_area",newcolumntype="numeric",display=FALSE)
#think i have done to here, but not all the river segments have an up-area?

#####it seems like something has gone wrong here #####
#A voir pour l'import des données UGA
#import_column(ccm,newcolumn="uga",newcolumntype="numeric",display=FALSE)

#Ajout d'autre variables
#Calcul du rang de Sheidegger -- ALTER TABLE ccm21.riversegments ADD COLUMN scheid numeric
ccm@data$scheid<-ccm@data$shree*2
#Calcul des distances relatives -- ALTER TABLE ccm21.riversegments ADD COLUMN distance_relative numeric
ccm@data$distance_relative<-ccm@data$cum_len_sea/(ccm@data$cum_len_sea+ccm@data$distance_source)  
import_column(ccm,newcolumn="scheid",newcolumntype="numeric",display=FALSE)
import_column(ccm,newcolumn="distance_relative",newcolumntype="numeric",display=FALSE)

ccm<-loaddb_all(ccm)


###solved here cedric 10/05/2012 ###




##have done to here (9/may/2012) but i think there are some problems - not all wso_id1 
###entries have an up_area

#########################" 
# Integration of geology 
############################ 
geol<-new("BaseEdaCCMriversegmentsgeol", 
		baseODBC="baseODBCccm", 
		schema="ccm21", 
		table="riversegments", 
		prkey="wso1_id", 
		zonegeo="Ireland", 
		joinschema="ireland", 
		jointable="surf_area_ra", 
		traveled_segments=vector()) 
geol<-loaddb(geol) 
str(geol@datageol) 
sum(geol@datageol$na_calc_surf) #326 
# this file is the ccm saved below in final data integration 
# the import_column works for the data slot 
# I need to fill in new columns in the data slot with the values of geol@datageol 
#load(file=paste(datawd,"/dataEDAccm/ccm_Ireland.RData",sep="")) 
# geol does not load the ccm (I didn't ask it to) so I just pass it from an object of another class 
geol@data<-ccm@data  
geol@data<-merge(geol@data,geol@datageol,by="wso1_id",all.x=TRUE,all.y=FALSE) 
str(geol@data) 
geol@data$non_calc_surf[is.na(geol@data$non_calc_surf)] #818 I don't know what happened for those 
# the following will write the columns in the ccm. I'm not sure it's the best to have them for all the ccm 
# if we change our minds we can delete them 
import_column(geol,newcolumn="non_calc_surf",newcolumntype="numeric",display=FALSE) 
import_column(geol,newcolumn="very_calc_surf",newcolumntype="numeric",display=FALSE) 
import_column(geol,newcolumn="mod_calc_surf",newcolumntype="numeric",display=FALSE) 






#############################################
######################################
# Final data building
#####################################
##############################################
#-----------------------------------------
# Loading data for the riversegments
#------------------------------------------
source("EDACCM/init.r")
ccm=new("BaseEdaCCMriversegments",
		baseODBC="baseODBCccm",
		schema="ccm21",
		table="riversegments",
		prkey="wso1_id",
		zonegeo="Ireland")

# the following query will take at least 3 minutes for france... Be patient...
# the geometries of the riversegments are not imported in R.
ccm<-loaddb_all(ccm) 
nrow(ccm@data) # 8737+947
ccm@data<-ccm@data[!ccm@data$uga=="Western",]
nrow(ccm@data) # 8737
sum(duplicated(ccm@data$wso1_id)) # 93 these must be transborder segments
# I'm removing them somewhat arbitrarily, keeping the first (by row) and removing the second
ccm@data<-ccm@data[!duplicated(ccm@data$wso1_id),]
nrow(ccm@data) # 8644
#saving ccm to have all the segments from the ccm
save(ccm,file=paste(datawd,"/dataEDAccm/ccm_Ireland.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ccm_Ireland.RData",sep=""))

#-----------------------------------------
# loading electrofishing results
#-----------------------------------------------
dbeel<-new("BaseEdaCCMriversegmentsdbeel",
		baseODBC="baseODBCdbeel",
		schema="ccm21",
		table="riversegments",
		prkey="wso1_id",
		zonegeo="Ireland",
		joinschema="ireland",
		jointable="ireland_station_ccm_500",
		traveled_segments=vector(),
		dataprovider="Russell Poole & Elvira de Eito", # permits selection of IRELAND in the view
		namesourcedatadbeel="ireland.stationdbeel", # no longer used there
		namestid="op_id", # name of the primary key in the original station table (i.e. the daughter table namesourcedatadbeel)
		viewoperation="dbeel.view_electrofishing")
#dbeel<-loaddb(dbeel)
#how many electrofishing stations.
#---------------------------------------------------
##@datadbeel		view_electrofishing
##@datajoindbeel	joinshema.jointable=ireland.irleland_station_ccm_500
##@sourcedatadbeel	ireland.stationdbeel
##@data				ccm
dbeel<-loaddb(dbeel) # 2240 surveys, 
##str(dbeel)
# 889 projected stations at 500 m from a ccm segment
# 914 stations

#inserting data for riversegments manually
dbeel@data<-ccm@data
#colnames(dbeel@datadbeel)
#unique(dbeel@datadbeel$ob_period)
dbeel<-calculatedensities(dbeel)

#select * from dbeel@datadbeel join ireland.ireland_station_ccm_500 on op_id=op_id
# min(dbeel@datadbeel$ob_starting_date,na.rm=TRUE) # "1991-07-08"
# in practise we join ccm<gid>jointable<st_id>sourcedatadbeel<op_id>view_electrofishing

dbeel@datajoindbeel<-merge(dbeel@datajoindbeel,dbeel@data,by="wso1_id") # 1879
#colnames(dbeel@datajoindbeel)[colnames(dbeel@datajoindbeel)=="st_id"]<-"op_id" # observation places
dbeel@datadbeel<-merge(dbeel@datajoindbeel,dbeel@datadbeel,by="op_id")
length(unique(dbeel@datadbeel$op_id))
# for some reasons, after having changed the view_eletrofishing code I have some doubles
# joining a table where I have now two rows instead of one
# not dire, solved by
dbeel@datadbeel<-dbeel@datadbeel[!duplicated(dbeel@datadbeel$ob_id),]
stopifnot(sum(duplicated(dbeel@datadbeel$ob_id))==0)


ers_full<-dbeel@datadbeel
nrow(ers_full)
#ers_full<-chnames(ers_full,"op_id","st_id")
save(ers_full,file=paste(datawd,"/dataEDAccm/ers_full_Ireland.RData",sep=""))
load(file=paste(datawd,"/dataEDAccm/ers_full_Ireland.RData",sep=""))
#min(ers_full$ob_starting_date)
#to check everything loaded properly
#str(ccm@data)
#############################################
######################################
# Quickmap for check
#####################################
##############################################


# the following is developped in BaseEdamodel.R but I need models to make it run.
# So I repeat everything manually there (no class method)
library(sp)
shpwd<-"C:/workspace/EDAdata/dataEDAccm/shape/"
dsn=str_c("C:/workspace/EDAdata/dataEDAccm/shape/","outline_of_ireland",".shp")
fond<-readOGR(dsn,"outline_of_ireland")
#print(CRSargs(CRS("+init=epsg:4326")))

fond<-spTransform(fond,CRS("+init=epsg:4326"))
#assign(x="fond",value=fond, envir=.GlobalEnv)
# This command is used to generate a shape follow instructions
# it will use the data 
exportshape(ccm,host="localhost",area="Ireland")
#Elvira replace host="localhost" or use simply exportshape(ccm,area="Ireland")
dsn=str_c(shpwd,"Ire",".shp")
mapccm<-readOGR(dsn,"Ire")

dsn=str_c(shpwd,"mapstation",".shp")
mapstation<-readOGR(dsn,"mapstation")

#pgsql2shp -f "C:/Users/cedric.briand/Documents/workspace/EDAdata/dataEDAccm/shape/mapstation" -h 192.168.1.104 -p 5432 -u postgres -g the_geom -r -k eda2 "select id,st_transform(the_geom,4326) as the_geom,st_id as op_id from ireland.ireland_station_ccm_500 ;"





mapstation@data$finallypresent[toupper(mapstation@data[,"op_id"])%in%dbeel@datadbeel[,"op_id"]]<-TRUE

nrow(mapstation@data) #914
mapstation@data[,"x"]<-coordinates(mapstation)[,1]
mapstation@data[,"y"]<-coordinates(mapstation)[,2]

dens<-ers_full[,"densCS"]
# mean density per station (all years)
dens=tapply(dens,ers_full[,"op_id"],mean,na.rm=TRUE)
index<-match(names(dens),ers_full[,"op_id"])
mapstation@data[index,"mean_dens"]<-dens 
nb=tapply(ers_full[,"op_id"],ers_full[,"op_id"],length)
index<-match(names(nb),ers_full[,"op_id"])
mapstation@data[index,"nb"]<-nb
x11()
plot(fond,col="grey80")
title(iconv("Observed densities per electrofishing", "utf-8"))
mypalette= colorRampPalette(c("deepskyblue","forestgreen","azure4","deeppink","red"))
niveaux =cut(mapstation[["mean_dens"]],c(-0.01,0.01,0.05,max(dens,na.rm=TRUE)))
couleur=mypalette(length(levels(as.factor(niveaux))))[match(niveaux,levels(as.factor(niveaux)))]
points(mapstation,
		mapstation[["mean_dens"]],
		col=couleur,
		bg=couleur,
		pch=21,
		cex=2*mapstation[["nb"]]/max(mapstation[["nb"]],na.rm=TRUE))
legend(    x= "topleft",
		title="Classes",
		legend= levels(niveaux)    ,
		pch=1,
		xjust=0,
		cex,
		col=c(mypalette(length(levels(as.factor(niveaux))))),
		horiz=FALSE,
		bty="n" )
legend( x= "left",
		title="Nb",
		legend= round(c(min(mapstation[["nb"]],na.rm=TRUE),
						max(mapstation[["nb"]],na.rm=TRUE)),0),
		pch=1,
		col=c("grey","grey"),
		cex=0.8,
		pt.cex=range(2*mapstation[["nb"]]/max(mapstation[["nb"]],na.rm=TRUE),na.rm=TRUE),
		horiz=FALSE,
		bty="n" )



map(ccm,bv="Ireland",# will extract the first three character to load the shape, the shape should be at EDAdata/dataEDAcc6+m/shape/
		var="distance_relative",
		zoom=6,
		loct=c(0.05,0.9),#loct coefficients de positionnement de la légende des percentiles
		loc=c(0.2,0.2), 
		mycut=NULL,
		palette="YlOrRd")  
# the output is written in  str_c(datawd,"/dataEDAccm/graphiques/map_",bv,"_",var,".pdf") run F5 to update in eclipse
# Be sure that workspace\EDAdata\dataEDAccm\graphiques exists in the dataEDAccm folder, if not create it and then
# team: add to svn:ignore
require (RColorBrewer)
display.brewer.all()
map(ccm,bv="Ireland",
		var="non_calc_surf",
		zoom=6,
		loct=c(0.05,0.9),#loct coefficients de positionnement de la légende des percentiles
		loc=c(0.2,0.2), 
		mycut=c(0,5,10,30,50,100,200,220),
		palette="RdPu")


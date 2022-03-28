# Pairwise correlation with a Spearman rank correlation test
#
# EDA2.1 
# ONEMA, IAV, IRSTEA
# Author: Celine Jouanin
###############################################################################

#Spearman Rank Correlation Test
#Pairplot for selected variables.
#The lower panel contains correlation coefficients between variables. The font size is proportional to the correlation
load(file=paste(datawd,"/dataEDArht/ers_",secteur,".RData",sep=""))

ersini<-ers

names(ers)[grep("elev_mean",names(ers))]<-"ELEV"
names(ers)[grep("slope",names(ers))]<-"SLOPE"
names(ers)[grep("tjan_moy",names(ers))]<-"T_JANV"
names(ers)[grep("tjuil_moy",names(ers))]<-"T_JUIL"
names(ers)[names(ers)=="module"]<-"MODULE"
names(ers)[names(ers)=="minqmx"]<-"MinQMX"
names(ers)[grep("relative_distance",names(ers))]<-"REL_D"
names(ers)[grep("distance_source",names(ers))]<-"D_SOURCE"
names(ers)[grep("distance_sea",names(ers))]<-"D_SEA"
names(ers)[grep("cs_nbdams",names(ers))]<-"C_DAMS"
names(ers)[grep("up_catchment_area",names(ers))]<-"UP_AREA"
names(ers)[grep("p_up_agricultural",names(ers))]<-"PU_AGRI"
names(ers)[grep("p_up_urban",names(ers))]<-"PU_URB"
names(ers)[grep("p_up_no_impact",names(ers))]<-"PU_UNIMP"
names(ers)[grep("p_agricultural",names(ers))]<-"P_AGRI"
names(ers)[grep("p_urban",names(ers))]<-"P_URB"
names(ers)[grep("p_unimpact",names(ers))]<-"P_UNIMP"


if(secteur%in%c("France",soussecteur)){
mycol<-c("ELEV","SLOPE","T_JANV","T_JUIL",
		"MODULE","MinQMX",
		"D_SEA","D_SOURCE","REL_D",
		"C_DAMS","UP_AREA","PU_AGRI","PU_UNIMP","PU_URB",
		"P_URB","P_UNIMP","P_AGRI")
mycol<-mycol[mycol%in%colnames(ers)]   #Pb cs_score =0 pour france !!!
}

mycol<-mycol[colSums(ers[mycol])!=0]


panel.cor <- function(x, y, digits=2, prefix="", cex.cor)
{
	usr <- par("usr"); on.exit(par(usr))
	par(usr = c(0, 1, 0, 1))
	r1=cor(x,y,use="complete.obs",method="spearman")
	r <- abs(cor(x, y,use="complete.obs",method="spearman"))
	
	txt <- format(c(r1, 0.123456789), digits=digits)[1]
	txt <- paste(prefix, txt, sep="")
	if(missing(cex.cor)) cex <- 0.5/strwidth(txt)
	text(0.5, 0.5, txt, cex = cex * r)
}
panel.cor2 <- function(x, y, digits=2, prefix="", cex.cor)
{
	usr <- par("usr"); on.exit(par(usr))
	par(usr = c(0, 1, 0, 1))
	r1=cor(x,y,use="complete.obs",method="spearman")
	r <- abs(cor(x, y,use="complete.obs",method="spearman"))
	
	txt <- format(c(r1, 0.123456789), digits=digits)[1]
	txt <- paste(prefix, txt, sep="")
	if(missing(cex.cor)) {
		if(r1<0.5) { cex <- 1.5}
		if(r>=0.5){cex <- 0.9/strwidth(txt)}
	}
	text(0.5, 0.5, txt, cex = cex)
}
panel.smooth2=function (x, y, col = par("col"), bg = NA, pch = par("pch"),
		cex = 1, col.smooth = "red", span = 2/3, iter = 3, ...)
{
	points(x, y, pch = pch, col = col, bg = bg, cex = cex)
	ok <- is.finite(x) & is.finite(y)
	if (any(ok))
		lines(stats::lowess(x[ok], y[ok], f = span, iter = iter),
				col = 1, ...)
}
#x11()
#mycol1<-c("distance_source","distance_sea","relative_distance","elevation_mean","slope_mean","altitudinal_gradie","rain_mean",
#		"temperature_mean","nbdams","cs_nbdams","p_urban","p_up_urban")
#mycol1<-mycol1[mycol1%in%colnames(ers)] 
#pairs(ers[,mycol1], 
#		    lower.panel = panel.cor, upper.panel = panel.smooth2)
#
#x11()
#jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/Correlation_CaracteristicBV_",ugaList,".jpeg",sep=""), width = 480, height = 480,quality=100)
#mycol2<-c("elevation_mean","slope_mean","altitudinal_gradie","temperature_mean","rain_mean")
#mycol2<-mycol2[mycol2%in%colnames(ers)] 
#mycol2<-mycol2[colSums(ers[mycol2])!=0]
#pairs(ers[,mycol2],
#		lower.panel = panel.cor, upper.panel = panel.smooth2)
#dev.off()

#Same column used in analyse_12_collinearity.R
if(secteur %in%c("France",soussecteur)){
	x11()
	mycolBV<-mycol[mycol %in%c("ELEV","SLOPE","T_JANV","T_JUIL","MODULE","MinQMX","D_SEA","D_SOURCE","REL_D","UP_AREA")]
	jpeg(filename=paste(datawd,"/dataEDArht/graphiques/Pairwise_Correlation_BV_",secteur,".jpeg",sep=""), width = 500, height = 500,quality=100)
	pairs(ers[,mycolBV], 
			lower.panel = panel.cor2, upper.panel = panel.smooth2,font.labels=2,cex.labels=1.073)
	dev.off()
	x11()
	mycolImp<-mycol[mycol %in%c("C_DAMS","C_SCORE","P_URB","PU_URB","P_AGRI","PU_AGRI","PU_UNIMP","P_UNIMP")]
	jpeg(filename=paste(datawd,"/dataEDArht/graphiques/Pairwise_Correlation_Impact_",secteur,".jpeg",sep=""), width = 500, height = 500,quality=100)
	pairs(ers[,mycolImp], 
			lower.panel = panel.cor2, upper.panel = panel.smooth2,font.labels=2,cex.labels=1.073)
	dev.off()
	
x11()
	mycolAll<-mycol[mycol %in%c("ELEV","SLOPE","T_JANV","T_JUIL","MODULE","MinQMX","D_SEA","D_SOURCE","REL_D","UP_AREA","C_DAMS","C_SCORE","P_URB","PU_URB","P_AGRI","PU_AGRI","PU_UNIMP","P_UNIMP")]
	jpeg(filename=paste(datawd,"/dataEDArht/graphiques/Pairwise_Correlation_All_",secteur,".jpeg",sep=""), width = 800, height = 800,quality=100)
	pairs(ers[,mycolAll], 
			lower.panel = panel.cor2, upper.panel = panel.smooth2,font.labels=2,cex.labels=1.073)
	dev.off()
}

graphics.off()

ers<-ersini  #Pour revenir aux noms de variables non abrégées
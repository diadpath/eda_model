# Pairwise correlation with a Spearman rank correlation test
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

#Spearman Rank Correlation Test
#Pairplot for selected variables.
#The lower panel contains correlation coefficients between variables. The font size is proportional to the correlation
load(file=paste(datawd,"/dataEDAccm/ers",secteur,".RData",sep=""))

ersini<-ers

colnames(ers)
names(ers)[grep("elev_mean",names(ers))]<-"ELEV"
names(ers)[grep("alt_gradie",names(ers))]<-"ALT"
names(ers)[grep("temp_mean",names(ers))]<-"TEMP"
names(ers)[grep("rain_mean",names(ers))]<-"RAIN"
names(ers)[grep("slope_mean",names(ers))]<-"SLOPE"
names(ers)[grep("relative_distance",names(ers))]<-"REL_D"
names(ers)[grep("distance_source",names(ers))]<-"D_SOURCE"
names(ers)[grep("cum_len_sea",names(ers))]<-"D_SEA"
names(ers)[grep("cs_score",names(ers))]<-"C_SCORE"
names(ers)[grep("cs_nbdams",names(ers))]<-"C_DAMS"
names(ers)[grep("p_up_agricultural",names(ers))]<-"PU_AGRI"
names(ers)[grep("p_up_urban",names(ers))]<-"PU_URB"
names(ers)[grep("p_up_no_impact",names(ers))]<-"PU_UNIMP"
names(ers)[grep("p_agricultural",names(ers))]<-"P_AGRI"
names(ers)[grep("p_urban",names(ers))]<-"P_URB"
names(ers)[grep("p_unimpact",names(ers))]<-"P_UNIMP"
names(ers)[grep("up_area",names(ers))]<-"UP_AREA"
names(ers)[grep("p_non_calc_surf",names(ers))]<-"NON_CALC"
names(ers)[grep("p_very_calc_surf",names(ers))]<-"VERY_CALC"

if(!secteur%in%c("Crepe","Basque")){
	mycol<-c("ELEV","ALT","SLOPE","TEMP","RAIN",
			"REL_D","D_SEA","D_SOURCE",
			"C_DAMS","PU_AGRI","PU_UNIMP","PU_URB",
			"P_URB","P_UNIMP","P_AGRI")
	mycol<-mycol[mycol%in%colnames(ers)]   #Pb cs_score =0 pour france !!!
}

if(secteur%in%c("Anglian")){
	mycol<-c("ELEV","ALT","SLOPE","TEMP","RAIN",
			"REL_D","D_SEA","D_SOURCE",
			"PU_AGRI","PU_UNIMP","PU_URB",
			"P_URB","P_UNIMP","P_AGRI")
	mycol<-mycol[mycol%in%colnames(ers)]   #Pb cs_score =0 pour france !!!
}

if(secteur=="Basque"){
	mycol<-c("ELEV","ALT","SLOPE","TEMP","RAIN",
			"REL_D","D_SEA","D_SOURCE",
			"C_DAMS","C_SCORE","PU_UNIMP","PU_URB",
			"P_URB","P_UNIMP")
	mycol<-mycol[mycol%in%colnames(ers)]   #Pb cs_score =0 pour france !!!
}

if (secteur=="Western"){
	mycol<-c("ELEV","ALT","SLOPE","TEMP","RAIN",
			"REL_D","D_SEA","D_SOURCE",
			"PU_AGRI","PU_UNIMP",
			"P_UNIMP","P_AGRI")
}
if (secteur=="Ireland"){
	mycol<-c("ELEV","ALT","SLOPE","TEMP","RAIN",
			"REL_D","D_SEA","D_SOURCE",
			"PU_AGRI","PU_UNIMP",
			"P_UNIMP","P_AGRI","NON_CALC","VERY_CALC")
}
if (secteur=="Meuse"){
	mycol<-c("ELEV","ALT","TEMP","RAIN","SLOPE","REL_D","D_SOURCE","D_SEA","C_SCORE","C_DAMS","PU_AGRI","PU_URB",
	"PU_UNIMP", "P_AGRI","P_URB","P_UNIMP","UP_AREA")
    ugaList<-"Meuse"
}
if (secteur=="Crepe"){
	mycol<-c("REL_D","D_SEA","D_SOURCE","C_DAMS","UP_AREA")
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
x11()
mycol1<-c("distance_source","distance_sea","relative_distance","elevation_mean","slope_mean","altitudinal_gradie","rain_mean",
		"temperature_mean","nbdams","cs_nbdams","p_urban","p_up_urban")
mycol1<-mycol1[mycol1%in%colnames(ers)] 
pairs(ers[,mycol1], 
		    lower.panel = panel.cor, upper.panel = panel.smooth2)

x11()
jpeg(filename=paste(datawd,"/dataEDAccm/graphiques/Correlation_CaracteristicBV_",ugaList,".jpeg",sep=""), width = 480, height = 480,quality=100)
mycol2<-c("elevation_mean","slope_mean","altitudinal_gradie","temperature_mean","rain_mean")
mycol2<-mycol2[mycol2%in%colnames(ers)] 
mycol2<-mycol2[colSums(ers[mycol2])!=0]
pairs(ers[,mycol2],
		lower.panel = panel.cor, upper.panel = panel.smooth2)
dev.off()

#Same column used in analyse_12_collinearity.R
if(secteur=="Crepe"){
	x11()
	ugaList<-levels(as.factor(ers$uga))
	png(filename=paste(datawd,"/dataEDAccm/graphiques/Pairwise_Correlation_",ugaList,".png",sep=""), width = 480, height = 480)
	pairs(ers[,mycol], 
			lower.panel = panel.cor2, upper.panel = panel.smooth2,font.labels=2)
	dev.off()
}
require(corrgram)
if(secteur %in% c("Brittany","Rhone","Basque","Anglian","Western","Meuse")){
	x11()
	ugaList<-levels(as.factor(ers$uga))
	mycolBV<-mycol[mycol %in%c("D_SOURCE","D_SEA","REL_D","SLOPE","TEMP","ELEV","ALT","RAIN","UP_AREA")]
	png(filename=paste(datawd,"/dataEDAccm/graphiques/Pairwise_Correlation_BV",ugaList,".png",sep=""), width = 500, height = 500)
	pairs(ers[,mycolBV], 
			lower.panel = panel.cor2, upper.panel = panel.smooth2,font.labels=2,cex.labels=1.073)
	dev.off()
	x11()
	ugaList<-levels(as.factor(ers$uga))
	mycolImp<-mycol[mycol %in%c("C_DAMS","C_SCORE","P_URB","PU_URB","P_AGRI","PU_AGRI","PU_UNIMP","P_UNIMP")]
	png(filename=paste(datawd,"/dataEDAccm/graphiques/Pairwise_Correlation_Impact",ugaList,".png",sep=""), width = 500, height = 500)
	pairs(ers[,mycolImp], 
			lower.panel = panel.cor2, upper.panel = panel.smooth2,font.labels=2,cex.labels=1.073)
	dev.off()
	
}

graphics.off()

if(secteur=="Ireland"){
	
	ugaList<-levels(as.factor(ers$uga))
	mycolBV<-mycol
	png(filename=paste(datawd,"/dataEDAccm/graphiques/Pairwise_Correlation_BV",ugaList,".png",sep=""), width = 500, height = 500)
	pairs(ers[,mycolBV], 
			lower.panel = panel.cor2, upper.panel = panel.smooth2,font.labels=2,cex.labels=1.073)
	dev.off()
	png(filename=paste(datawd,"/dataEDAccm/graphiques/corrgram",ugaList,".png",sep=""), width = 500, height = 500)
	corrgram(ers[,mycolBV],lower.panel=panel.shade, upper.panel=panel.pie,order=TRUE)
	dev.off()
	
	# correlations with emu
	
	
	for (i in 1:length(mycol)){
		if(i==1|i==7 |i==13) {
			x11() 
			op<-par(mfrow=c(3,2),mar=c(3,3,3,1))
		}
		mod<-as.formula(paste(mycol[i],"~","emu_name_short"))
		boxplot(mod,data=ers,main=mycol[i])
	}
	ggplot(ers)+geom_boxplot(aes(x=factor(annee),y=d))+facet_wrap(~emu_name_short)
	mod<-as.formula("d~emu_name_short+annee")
	boxplot(mod,data=ers,main="d")
}

ers<-ersini  #Pour revenir aux noms de variables non abrégées
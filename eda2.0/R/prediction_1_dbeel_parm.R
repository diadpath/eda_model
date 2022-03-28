#/////////////////////////////////////////////////////////////////////////////#
# Prediction for Bbest and B0
###############################################################################
if (secteur=="Crepe") {
#only   wsilver et tauminuslambdayellow ( version Cédric)
	t<-100  #value considered for the predictions of the delta-gamma model
	M<-0.1386
	load(file=paste(datawd,"/dataEDAccm/biology_Crepe.RData",sep="")) #biology
	load(file=paste(datawd,"/dataEDAccm/fishing_Crepe.RData",sep="")) #fishing
	load(file=paste(datawd,"/dataEDAccm/halieutic_Crepe.RData",sep=""))  #halieutic
#Mean weight of silver eel ??
	#Glass undifferencied, Silver : female & male
	biology$Wbio<-biology$catchInKg/biology$catchInNumber
	wsilver<-mean(biology$Wbio[biology$metier=="SILVER"],na.rm=T)   #kg
	wyellow<-mean(biology$Wbio[biology$metier=="YELLOW"],na.rm=T)   #kg
	wglass<-mean(biology$Wbio[biology$metier=="GLASS"],na.rm=T)     #kg
	
	WsilverAllYear<-tapply(biology$Wbio[biology$metier=="SILVER"],biology$year[biology$metier=="SILVER"],mean)
	WyellowAllYear<-tapply(biology$Wbio[biology$metier=="YELLOW"],biology$year[biology$metier=="YELLOW"],mean)
	WglassAllYear<-tapply(biology$Wbio[biology$metier=="GLASS"],biology$year[biology$metier=="GLASS"],mean)
	
#wsilver =NA year 0 and 1
#wglass=NA year 102
	WsilverAllYear<-c(wsilver,wsilver,WsilverAllYear)
	WglassAllYear<-c(WglassAllYear[1:101],wglass,WglassAllYear[102:length(WglassAllYear)])
#Mean age of Yellow eel
	Lyellow<-mean(biology$age[biology$metier=="YELLOW"])
	LyellowAllYear<-tapply(biology$age[biology$metier=="YELLOW"],biology$year[biology$metier=="YELLOW"],mean)
#Mean age of Silver eel
	Lsilver<-mean(biology$age[biology$metier=="SILVER"])
	LsilverAllYear<-tapply(biology$age[biology$metier=="SILVER"],biology$year[biology$metier=="SILVER"],mean)
	
#Lifespan ??
	Lifespan<-mean(biology$age[biology$metier=="SILVER"])
	
	YglassTemps<-t-Lifespan
	YellowTemps<-t-Lifespan+Lyellow
#Yglass
	YglassAllYear<-tapply(halieutic$catch.kg[halieutic$metier=="GLASS"],halieutic$year[halieutic$metier=="GLASS"],sum)  #kg
	yglass<-YglassAllYear[t+1-Lifespan] #kg (t+1 car les années de halieutic$catch commence à 0)
#Yyellow
	YyellowAllYear<-tapply(halieutic$catch.kg[halieutic$metier=="YELLOW"],halieutic$year[halieutic$metier=="YELLOW"],sum)  #kg
	yyellow<-YyellowAllYear[t+1-Lifespan+Lyellow] #kg
#Ysilver
	YsilverAllYear<-tapply(halieutic$catch.kg[halieutic$metier=="SILVER"],halieutic$year[halieutic$metier=="SILVER"],sum)  #kg
	ysilver<-YsilverAllYear[t+1]  #kg
	
	tauminuslambdayellow<-Lifespan-Lyellow
}

if (secteur=="Anglian") {
	t<-2010
	M<-0.1386
	Lyellow<-10
	Lifespan<-18.8
	YglassTemps<-t-Lifespan
	YellowTemps<-t-Lifespan+Lyellow
	wglass<-0.3*10^-3 #kg
	yglass<-0
	wsilver<-382.8*10^-3  #kg
	yyellow<-13065 # kg # should be t-tau+lambdayellow there I only have 2005
	wyellow<-0.1572  #kg
	ysilver<-194 #kg I use the latest available (ysilver for 2007: 194 kg)
	tauminuslambdayellow<-Lifespan-Lyellow #8.8
}
# 


if(secteur=="Basque"){
	t<-2010
	M<-0.1386
	Lifespan<-4    #Tau T
	Lyellow<-2     #mean age of yellow eel removed by antrhopogenic mortalities
	wglass<-0.33*10^-3  #kg
	wyellow<-17.77*10^-3 #kg
	wsilver<-130.24*10^-3 #kg or 254.6*10^-3 kg (from Diputacion de Gipuzkoa)
	YglassTemps<-t-Lifespan
	YellowTemps<-t-Lifespan+Lyellow
	yglass<-614 #kg in 2010
	yyellow<-NA
	ysilver<-NA
	tauminuslambdayellow<-Lifespan-Lyellow
}

if(secteur%in%c("Western","Ireland")){
	if(secteur=="Western"){
		t<-2010
	}
	if(secteur=="Ireland"){
		t<-max(ers$annee)  #2011
	}
	M<-0.1386
	Lifespan<-18  #Tau T
	Lyellow<-13    #mean age of yellow eel removed by antrhopogenic mortalities
	wglass<-0.334*10^-3  #In Bevacqua_DemCam_DescriptionApplications see Alan email for report
	wyellow<-178*10^-3 #kg
	wsilver<-mean(c(217,300,647))*10^-3 #kg   217(burrishoole, 300 corrib fishery, 647 mask fishery
	YglassTemps<-t-Lifespan
	YellowTemps<-t-Lifespan+Lyellow
	yglass<-0 #kg
	yyellow<-0 #kg
	ysilver<-0 #kg
	tauminuslambdayellow<-Lifespan-Lyellow
}

if(secteur=="Brittany"){
	t<-2010
	M<-0.1386
	Lifespan<-12  #Tau T
	Lyellow<-4    #mean age of yellow eel removed by antrhopogenic mortalities
	wglass<-0.33*10^-3  #kg
	wyellow<-100*10^-3  #kg
	wsilver<-800*10^-3  #kg
	t<-2010
	YglassTemps<-t-Lifespan
	YellowTemps<-t-Lifespan+Lyellow
	yglass<-(15.3+2)*10^3 #tonnes*10^3-->kg
	yyellow<-1.297*10^3 #kg
	ysilver<-0        #kg
	tauminuslambdayellow<-Lifespan-Lyellow
}

if(secteur=="Rhone"){
	t<-2010
	M<-0.1386
	Lifespan<-4  #Tau T
	Lyellow<-2   #mean age of yellow eel removed by antrhopogenic mortalities
	wglass<-0.33*10^-3 #kg
	wyellow<-0.100  #kg
	wsilver<-0.800  #kg
	YglassTemps<-t-Lifespan
	YellowTemps<-t-Lifespan+Lyellow
	yglass<-0
	yyellow<-0.128*10^3  #kg
	ysilver<-0
	tauminuslambdayellow<-Lifespan-Lyellow
}


if(secteur=="Meuse"){
	t<-2010 # L'année qu'on peux faire varier du coup suivant ce qu'on veut
	M<-0.1386
	Lifespan<-16  #Le durée moyenne de vie d'une anguille sur le cours d'eau
	Lyellow<-8   # Age moyen de capture de l'anguille
	wglass<-0.33*10^-3 #kg -- Poid moyen d'una anguillette
	wyellow<-300*10^-3   #kg -- Poid moyen d'une anguille jaune
	wsilver<-0.800  #kg -- Poid moyen d'une anguille argenté
	YglassTemps<-t-Lifespan # 
	YellowTemps<-t-Lifespan+Lyellow #
	yglass<-0 # Du coup on a 0 captures anguillettes
	yyellow<-54636*wyellow  #kg source WKEPEMP p227
	ysilver<-0 # 0 captures anguille argentés
	tauminuslambdayellow<-Lifespan-Lyellow #
}
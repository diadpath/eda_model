# 
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################


#...........................................................................................................................
#Segments transfrontaliers (dont le nombre de barrages à l'aval est inconnu)
analyse_2_ugaforeign<-function(data){
#Je suis d'avis de ne pas prendre en compte les segments transfrontaliers pour la calibration du modèle
	data$uga[data$wso_id=="442353"]<-"foreign"  #RM coté Espagne
	data$uga[data$wso_id=="291133"]<-"foreign"  #ArtoisPicardie
	data$uga[data$wso_id=="291549"]<-"foreign"  #ArtoisPicardie
	#data$uga[data$wso_id=="291130"]<-"foreign"  #ArtoisPicardie et Meuse (le nb de barrage à l'aval a été rajouté)
	#data$uga[data$wso_id=="291110"]<-"foreign"  #Rhin (le nb de barrage à l'aval a été rajouté)
	data$uga[data$wso_id=="129487"]<-"foreign"  #RM coté Italy
	data$uga[is.na(data$uga)]<-"foreign"  #tous les segments n'appartenant pas aux uga sont marqués comme "foreign"
	return(data)
}

#ccm<-analyse_2_ugaforeign(data=ccm)
ers_full<-analyse_2_ugaforeign(data=ers_full)
ers<-analyse_2_ugaforeign(data=ers)


#..........................................................................................................................
#Ajout du nombre de barrages pour les segments transfrontaliers (dont le nombre de barrages a été communiqués)
analyse_2_dams<-function(data){
	#Rajout de 23 barrages pour les tronçons appartenant au wso_id=291130 - MEUSE
		data$cs_nbdams[data$wso_id=="291130"&data$nbdams>0]<-data$cs_nbdams[data$wso_id=="291130"&data$nbdams>0]+23
	#Cas de l'UGA Rhin wso_id=291110
		#Rhin gid=277900  nbdams=0
		#Sarre gid=246612  nbdams=17
		#Moselle gid=256530 nbdams=12
		#sarre/moselle gid=271141
		#sarre/moselle gid=292875
			#select wso1_id, gid, wso_id from ccm21.riversegments where gid in (select ccm21.upstream_segments(246612));
		gidmoselle<-read.csv(file=paste(datawd,"/dataEDAccm/upsegments/up_segments_moselle.csv",sep=""),h=TRUE,sep=";")
		gidsarre<-read.csv(file=paste(datawd,"/dataEDAccm/upsegments/up_segments_sarre.csv",sep=""),h=TRUE,sep=";")

		data$cs_nbdams[data$wso1_id%in%gidmoselle$wso1_id]<-data$cs_nbdams[data$wso1_id%in%gidmoselle$wso1_id]+12
		data$cs_nbdams[data$wso1_id%in%gidsarre$wso1_id]<-data$cs_nbdams[data$wso1_id%in%gidsarre$wso1_id]+17
		return(data)
}
ccm<-analyse_2_dams(data=ccm)
ers_full<-analyse_2_dams(data=ers_full)
ers<-analyse_2_dams(data=ers)

#..........................................................................................................................
#Ajout du nombre de barrages pour les segments transfrontaliers (dont le nombre de barrages a été communiqués) 
#CAS spéciaux
analyse_2_damsspecial<-function(data){
	gid271141<-read.csv(file=paste(datawd,"/dataEDAccm/upsegments/up_segments_271141.csv",sep=""),h=TRUE,sep=";")
	gid292875<-read.csv(file=paste(datawd,"/dataEDAccm/upsegments/up_segments_292875.csv",sep=""),h=TRUE,sep=";")
	data$cs_nbdams[data$wso1_id%in%c(gid271141$wso1_id,gid292875$wso1_id)]<-data$cs_nbdams[data$wso1_id%in%c(gid271141$wso1_id,gid292875$wso1_id)]+10
	return(data)
}

ccm<-analyse_2_damsspecial(data=ccm)
ers_full<-analyse_2_damsspecial(data=ers_full)
#Pas besoin pour ERS pas de données dans ces riversegments


#Classe de barrages (discrétisation après visualisation de l'histogramme pour la France)

analyse_2_cl_dams<-function(data){
	data$cl_cs_nbdams<-rep(0,dim(data)[1])
	data$cl_cs_nbdams[data$cs_nbdams<=15]<-2
	data$cl_cs_nbdams[data$cs_nbdams>15]<-3
	data$cl_cs_nbdams[data$cs_nbdams>25]<-4
	data$cl_cs_nbdams[data$cs_nbdams>35]<-5
	data$cl_cs_nbdams[data$cs_nbdams>45]<-6
	data$cl_cs_nbdams[data$cs_nbdams>55]<-7
	data$cl_cs_nbdams[data$cs_nbdams>65]<-8
	data$cl_cs_nbdams[data$cs_nbdams==0]<-1
	return(data)
}

ccm<-analyse_2_cl_dams(data=ccm)
ers_full<-analyse_2_cl_dams(data=ers_full)
ers<-analyse_2_cl_dams(data=ers)

#Classe de nombre de barrages cumulés (Laurent)
analyse_2_cl_dams2<-function(data){
	data$cl_cs_nbdams2<-rep(0,dim(data)[1])
	data$cl_cs_nbdams2[data$cs_nbdams<=10]<-2
	data$cl_cs_nbdams2[data$cs_nbdams>10]<-3
	data$cl_cs_nbdams2[data$cs_nbdams>20]<-4
	data$cl_cs_nbdams2[data$cs_nbdams>30]<-5
	data$cl_cs_nbdams2[data$cs_nbdams>40]<-6
	data$cl_cs_nbdams2[data$cs_nbdams>50]<-7
	data$cl_cs_nbdams2[data$cs_nbdams==0]<-1
	return(data)
}
ccm<-analyse_2_cl_dams2(data=ccm)
ers_full<-analyse_2_cl_dams2(data=ers_full)
ers<-analyse_2_cl_dams2(data=ers)
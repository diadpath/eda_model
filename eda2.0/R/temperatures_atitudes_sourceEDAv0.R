# recupération des données de température et d'élévatop,
# lecture de la table des températures et élévations


temp=read.table("T.csv", header = TRUE, sep = ";", quote="\"", dec="." ,stringsAsFactors=FALSE)
paste("Intégration des altitudes, et températures")
for (j in 1:nrow(t_densite)){
   progress(j,nrow(t_densite))
  if (!is.null(t_densite$ST_ABCISSE[j])){
    choix=temp$Xmin_LAMBERT <=t_densite$ST_ABCISSE[j] &
           temp$Xmax_LAMBERT>t_densite$ST_ABCISSE[j] &
           temp$Ymin_LAMBERT<=t_densite$ST_ORDONNE[j] &
           temp$Ymax_LAMBERT>t_densite$ST_ORDONNE[j]
     if (sum(choix)==1){
        t_densite$TMOY01[j]= temp[choix,"TMOY01"]
        t_densite$TMOY07[j]=  temp[choix,"TMOY07"]
        if (is.na(t_densite$ST_ALTITUDE[j])) {
            t_densite$ST_ALTITUDE[j]=temp[choix,"ALT_M"]
        }
     }
  }
}
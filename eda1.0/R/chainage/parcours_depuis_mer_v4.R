# Nom fichier :        parcours_depuis_mer_v4.R
# Projet :             EDA/EDAcommun
# Version :            3.0
# Organisme :          ONEMA
# Auteur :             Laurent Beaulaton
# Contact :            laurent.beaulaton@onema.fr
# Date de creation :    30/03/2009 09:52:56
# Description :         parcours du réseau depuis la mer pour le calcul des distances mer (et BV)
# Data needed
# Packages needed :     
# remarques : v4 avec BDCarthage 2008 et utilisation de civelles pour parcourir réseau
#
#**********************************************************************

##### chargement des données
#troncons=read.table("EDAcommun/data/chainage/parcours_mer_v4/donnees de base/troncons_coursdo.txt",header=TRUE,sep=";",as.is=TRUE)
#noeuds=read.table("EDAcommun/data/chainage/parcours_mer_v4/donnees de base/noeuds_mer.txt",header=TRUE,sep=";",as.is=TRUE)
##doublement des troncons
#troncons_inv=troncons
#troncons_inv$ID_SOM_I=troncons$ID_SOM_F
#troncons_inv$ID_SOM_F=troncons$ID_SOM_I
#troncons=ajout_data(troncons,troncons_inv)
#
####corrections
#noeuds[noeuds$SITUATION=="ras","DMER"]=NA
#noeuds[noeuds$ID_SOM=="437000561","SITUATION"]="ras" #correction erreur
#
####formatage
#noeuds[noeuds$SITUATION != "ras","noeud_mer"]=noeuds[noeuds$SITUATION != "ras","ID_SOM"]
#troncons$noeud_mer=NA
#troncons$DMER_aval=NA
#troncons$nb_parcouru=0
#troncons$nb_echec=1 #pénalité dans le choix des troncons
#noeuds$nb_parcouru=0
#noeuds$indice=1:dim(noeuds)[1]
#noeuds$d_source=-999
#noeuds$noeud_source=NA
#
#noeuds_mer=noeuds[noeuds$SITUATION!="ras","ID_SOM"]
#
####selection
#troncons_selec=troncons[troncons$ETAT!="4" & troncons$NATURE!="4" & !(troncons$POSITION_ %in% c("2","3","4")) & !(troncons$SMILHYDRO %in% c("H","J","K","L","M","N")),]
#troncons_selec$indice=1:dim(troncons_selec)[1]
#
##formatage final
#troncons=troncons_selec[,c("ID_TRHYD", "ID_SOM_I", "ID_SOM_F","LENGTH", "noeud_mer", "DMER_aval","nb_parcouru","indice","nb_echec")]
#noeuds=noeuds[,c("ID_SOM", "DMER", "noeud_mer", "nb_parcouru","indice","d_source","noeud_source")]
#save(noeuds, troncons,noeuds_mer,file="EDAcommun/data/chainage/parcours_mer_v4/donnees de base/noeuds_troncon_depart.RData")
load(file="EDAcommun/data/chainage/parcours_mer_v4/donnees de base/noeuds_troncon_depart.RData")

max_nb_civ=1000
pb_n_mer=tkProgressBar(title="noeud_mer",max=length(noeuds_mer))
for (n_noeud_mer in 1:length(noeuds_mer))#448000237)
{
  noeud_mer=noeuds_mer[n_noeud_mer]
  setTkProgressBar(pb_n_mer,value=n_noeud_mer,label=paste(n_noeud_mer,"/",length(noeuds_mer)," : ",noeud_mer,sep=""))
  pb_civelle=tkProgressBar(title="nb_civelle",max=max_nb_civ)
  for (n_civelle in 1:max_nb_civ)
  {
    setTkProgressBar(pb_civelle,value=n_civelle,label=paste(n_civelle,"/",max_nb_civ,sep=""))
    civelle=data.frame(dmer=noeuds[noeuds$ID_SOM==noeud_mer,"DMER"],noeud_actuel=noeud_mer,i=1,i_troncon=NA,i_noeud=noeuds[noeuds$ID_SOM==noeud_mer,"indice"])
    i=1
    encore=TRUE
    pb_i=tkProgressBar(title="itération",max=max_nb_civ)
    while(encore)
    {
      i=i+1
      setTkProgressBar(pb_i,value=i,label=i)
      troncons_possibles=troncons[troncons$ID_SOM_F==civelle[i-1,"noeud_actuel"],] #& (is.na(troncons$DMER_aval) | troncons$DMER_aval>=civelle[i-1,"dmer"])
      #on exclu les troncons de retour
      troncons_possibles=merge(troncons_possibles,noeuds,by.y="ID_SOM", by.x="ID_SOM_I",suffixes=c("",".n"))
      troncons_possibles=troncons_possibles[is.na(troncons_possibles$DMER) | ((troncons_possibles$LENGTH/1000+civelle[i-1,"dmer"])<=troncons_possibles$DMER),]
      if(dim(troncons_possibles)[1]>0)
      {
        troncon_parcouru=troncons_possibles[sample(1:dim(troncons_possibles)[1],1,prob=1/troncons_possibles$nb_echec),]#on pénalise les troncons à échec on leur donnant une proba d'être échanitlloné faible
        civelle[i,]=c(civelle[i-1,"dmer"]+troncon_parcouru$LENGTH/1000,troncon_parcouru$ID_SOM_I,i,troncon_parcouru$indice,noeuds[noeuds$ID_SOM==troncon_parcouru$ID_SOM_I,"indice"])
        i_noeud=civelle[i,"i_noeud"]
        if(is.na(noeuds[i_noeud,"DMER"])  | noeuds[i_noeud,"DMER"]>=civelle[i,"dmer"])
        {
          noeuds[i_noeud,c("noeud_mer","DMER","nb_parcouru")]=c(noeud_mer,civelle[i,"dmer"],noeuds[i_noeud,"nb_parcouru"]+1)
          troncons[troncons_possibles$indice,c("noeud_mer","DMER_aval")]=data.frame(noeud_mer,civelle[i,"dmer"])
          troncons[troncon_parcouru$indice,"nb_parcouru"]=troncon_parcouru$nb_parcouru+1
          if (civelle[i,"dmer"]>1200) encore=FALSE
        } else
        {
          encore=FALSE
          #on pénalise le troncon a priori dans le mauvais sens
          troncons[troncon_parcouru$indice,"nb_echec"]=min(troncons[troncon_parcouru$indice,"nb_echec"]*10,1000)
          #mais on cherche à refaire le chemin précédent 
          troncons[civelle[2:(i-1),"i_troncon"],"nb_echec"]=max(troncons[civelle[2:(i-1),"i_troncon"],"nb_echec"]/3 , 0.01)
        }
      } else {
        encore=FALSE
        #on penalise les troncons qui mènent vers un cul de sac (ie une source), mais moins fortement que les troncons dans le mauvais sens, et les troncons finaux plus que les initiaux
        troncons[civelle[2:dim(civelle)[1],"i_troncon"],"nb_echec"]=min(troncons[civelle[2:dim(civelle)[1],"i_troncon"],"nb_echec"]*(2+((i/(i-civelle[2:dim(civelle)[1],"i"] ))/i)),1000)
        
        #on repère les noeud à mettre à jour pour la source
        a_maj=noeuds[civelle$i_noeud,"d_source"]<(max(civelle$dmer)-civelle$dmer)
        noeuds[civelle$i_noeud[a_maj],c("d_source","noeud_source")]=data.frame(max(civelle$dmer)-civelle$dmer,civelle[i-1,"noeud_actuel"])[a_maj,]
      }
    }
    close(pb_i)
  }
  close(pb_civelle)
}
close(pb_n_mer)


#troncons parcouru
troncons[!is.na(troncons$noeud_mer) & troncons$noeud_mer==noeud_mer,]

troncons[troncons$nb_parcouru>0,]
noeuds[!is.na(noeuds$noeud_mer) & noeuds$noeud_mer==noeud_mer,]

#write.table(noeuds[!is.na(noeuds$noeud_mer),],file="EDAcommun/data/chainage/parcours_mer_v4/noeuds_essai1.txt",sep="\t",row.names=FALSE)
#write.table(troncons[!is.na(troncons$noeud_mer),],file="EDAcommun/data/chainage/parcours_mer_v4/troncons_essai1.txt",sep="\t",row.names=FALSE)
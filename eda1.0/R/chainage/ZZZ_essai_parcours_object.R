# Nom fichier :        essai_parcours_object.R
# Projet :             EDA/EDAcommun
# Version :            1.0
# Organisme :          ONEMA
# Auteur :             Laurent Beaulaton
# Contact :            laurent.beaulaton@onema.fr
# Date de creation :    05/03/2008 08:44:17
# Description :         parcours du réseau à l'aide programmation object
# Data needed
# Packages needed :     
# remarques
#
#**********************************************************************

##########
# chargement des données et config
#base_access="EDAcommun/data/data.mdb"
source("EDAcommun/prg/traitement geographique/chainage/classe_parcours.R")
#
##chargement des troncon bdcarthage et des amorces "mer"
#require(RODBC)
#canal=odbcConnectAccess(base_access)
#troncon_longueur=sqlFetch(canal,"troncon_longueur")
#bord_mer=sqlFetch(canal,"noeud_mer")
#odbcClose(canal)
#
##détermine quels troncons sont orienté
#troncon_oriente=troncon_longueur$Sens=="Sens du tronçon"

#noeuds=read.table("EDAcommun/data/amorce_mer/noeuds.txt",header=TRUE)
#noeuds[noeuds$situation=="ras","distance_mer"]=-999
#noeuds$etat="fait"
#noeuds[noeuds$situation=="ras","etat"]=NA
#noeuds$noeud_mer=noeuds$Id_BDCARTHAGE
#noeuds[noeuds$situation=="ras","noeud_mer"]=NA
#
#table(noeuds$situation)
#
#troncon_total=new("troncon",id=c(as.character(troncon_longueur[,"Id_BDCARTHAGE"]),as.character(troncon_longueur[!troncon_oriente,"Id_BDCARTHAGE"])),noeud_amont=c(as.character(troncon_longueur$Id_BDCARTHAGE_Noeud_Initial),as.character(troncon_longueur[!troncon_oriente,"Id_BDCARTHAGE_Noeud_Final"])),noeud_aval=c(as.character(troncon_longueur$Id_BDCARTHAGE_Noeud_Final),as.character(troncon_longueur[!troncon_oriente,"Id_BDCARTHAGE_Noeud_Initial"])),longueur=c(troncon_longueur$longueur,troncon_longueur[!troncon_oriente,"longueur"]))
##save(noeuds, troncon_total, troncon_longueur ,file="EDAcommun/data/amorce_mer/noeuds_troncon_total.RData")
load(file="EDAcommun/data/amorce_mer/noeuds_troncon_total.RData")
n_bassin=read.table("EDAcommun/data/amorce_mer/Noeuds_bassin_final.txt",header=TRUE,sep="\t")

# création des objects noeuds

for (bassin_AE in 1:6){
#selection des noeuds et troncons qui sont entièrement dans l'AE
  noeuds_AE=noeuds[noeuds$Id_BDCARTHAGE %in% n_bassin[n_bassin$bassin==bassin_AE,"Id_BDCARTHAGE"],]
  troncon_AE=troncon_total[troncon_total@noeud_aval %in% noeuds_AE$Id_BDCARTHAGE & troncon_total@noeud_amont %in% noeuds_AE$Id_BDCARTHAGE]
  
  system.time(
  {
    list_n_bas=noeuds_AE[,"Id_BDCARTHAGE"]
    for(j in 1:(round(length(list_n_bas)/10000))) #découpage par paquet de 10 000
    {
      list_n=list_n_bas[(trunc((j-1)*length(list_n_bas)/(round(length(list_n_bas)/10000)))+1):trunc(j*length(list_n_bas)/(round(length(list_n_bas)/10000)))]
      troncon_j=troncon_AE[troncon_AE@noeud_aval %in% list_n | troncon_AE@noeud_amont %in% list_n] 
      noeud_j=noeuds_AE[noeuds_AE$Id_BDCARTHAGE %in% list_n,]
      for(i in 1:length(list_n))
      {
        assign(paste("noeud_",list_n[i],sep=""),remplir(object=new("noeud"),remplissage=noeud_j[noeud_j$Id_BDCARTHAGE %in% list_n[i],],relation=troncon_j))
        cat(paste(bassin_AE," / ",j,"\t:\t",i,"\n",sep=""))
      }
      save(list=paste("noeud_",list_n,sep=""),file=paste("EDAcommun/data/amorce_mer/sauv_niv0/noeud_object_bassin_",bassin_AE,"_",j,".RData",sep=""))
    }
    rm(list=ls(pattern="noeud_"))
  }
  )
}

######################
# chargement des noeuds
for (bassin_AE in 1:6){
  noeuds_AE=noeuds[noeuds$Id_BDCARTHAGE %in% n_bassin[n_bassin$bassin==bassin_AE,"Id_BDCARTHAGE"],]
  list_n_bas=noeuds_AE[,"Id_BDCARTHAGE"]
  for(j in 1:(round(length(list_n_bas)/10000)))
  {
    cat(paste(bassin_AE," : ",j,"\n"))
    load(file=paste("EDAcommun/data/amorce_mer/sauv_niv0/noeud_object_bassin_",bassin_AE,"_",j,".RData",sep=""))
  }
}

############
#premier parcours sur toute la france des 20 premiers noeuds (les traitements suivant par bassin agence
noeuds$niveau=-999
noeuds[noeuds$situation=="mer","niveau"]=0
noeuds[noeuds$situation=="frontiere","niveau"]=0

niveau=1
step_niveau=3

niveau_deb=niveau
for(i in 1:20)
{
  niveau=niveau_deb+step_niveau*(i-1)
  noeuds_a_faire=noeuds[noeuds$niveau==niveau-1 & !is.na(noeuds$niveau),"Id_BDCARTHAGE"]
  
  for(n in noeuds_a_faire){
    cat(paste("\n\n",n,"\n\n",sep=""))
    parcours_amont(get(paste("noeud_",n,sep="")),niveau=niveau,niveau_max=niveau+step_niveau)
  }
}

#sauvegarde
imax=15
#for (i in 1:imax)
#{
#  cat(i)
#  save(list=ls(pattern="noeud_")[(trunc((i-1)*length(ls(pattern="noeud_"))/imax)+1):(trunc(i*length(ls(pattern="noeud_"))/imax))],file=paste("EDAcommun/data/amorce_mer/sauv_niv20/noeud_object_",i,".RData",sep=""))
#}
#save("noeuds",file="EDAcommun/data/amorce_mer/sauv_niv20/noeuds.RData")
for (i in 1:imax)
{
  cat(i)
  load(file=paste("EDAcommun/data/amorce_mer/sauv_niv20/noeud_object_",i,".RData",sep=""))
}
load(file="EDAcommun/data/amorce_mer/sauv_niv20/noeuds.RData")

#compléte le fichier noeuds car oubli de stockage des niveaux ...
list_noeud=ls(pattern="noeud_")
system.time(
for(n in 1:20)#length(list_noeud))
{
#  cat(paste(n,"\n",sep=""))
  noeud=get(list_noeud[n])
#  noeuds[noeuds$Id_BDCARTHAGE==noeud@id,"niveau"]=extract_niveau(noeud)
#  noeuds[noeuds$Id_BDCARTHAGE==noeud@id,"distance_mer"]=extract_mer(noeud)
#  noeuds[noeuds$Id_BDCARTHAGE==noeud@id,"noeud_mer"]=noeud@noeud_mer
#  cat(paste("\t",noeud@id,"\t",noeuds[noeuds$Id_BDCARTHAGE==noeud@id,"noeud_mer"],"\t",noeuds[noeuds$Id_BDCARTHAGE==noeud@id,"niveau"],"\t",noeuds[noeuds$Id_BDCARTHAGE==noeud@id,"distance_mer"],"\n"))
}
)

##sauvegarde
#for(bas in 1:6)
#{
#  for(i in 1:3)
#  {
#    cat(paste(bas," : ",i,"\n"))
#    list_n_bas=n_bassin[n_bassin$bassin==bas,"Id_BDCARTHAGE"]
#    list_n=list_n_bas[(trunc((i-1)*length(list_n_bas)/3)+1):trunc(i*length(list_n_bas)/3)]
#    save(list=paste("noeud_",list_n,sep=""),file=paste("EDAcommun/data/amorce_mer/sauv_niv20/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
#  }
#}
#



######################################
bas=1     #--> relié à noeud_300027440 inexistant ;  noeud_150001877 inexistant ; noeud_150001884 inexistant ; noeud_300027469 inexistant ; noeud_300027443 inexistant ;  noeud_300001705 inexistant
niveau=1 # 20, 40, 60, 100
step_niveau=3 # 20, 20, 40, inf
for(i in 1:3)
{
  cat(paste(bas," : ",i,"\n"))
  load(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
}
list_noeud=ls(pattern="noeud_")
noeuds=read.table(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",header=TRUE)
#noeuds=noeuds[noeuds$Id_BDCARTHAGE %in% n_bassin[n_bassin$bassin==bassin_AE,"Id_BDCARTHAGE"],]
system.time(
{
niveau_deb=niveau
for(i in 1:6)
{
  niveau=niveau_deb+step_niveau*(i-1)
  noeuds_a_faire=noeuds[noeuds$niveau==niveau-1 & !is.na(noeuds$niveau),"Id_BDCARTHAGE"]
  
  for(n in noeuds_a_faire){
    cat(paste("\n\n",n,"\n\n",sep=""))
    parcours_amont(get(paste("noeud_",n,sep="")),niveau=niveau,niveau_max=niveau+step_niveau)
  }
}
}
)

plot(table(noeuds$niveau))
hist(noeuds[noeuds$distance_mer>=0,"distance_mer"])
barplot(with(noeuds,tapply(distance_mer,noeud_mer,mean)))

for(i in 1:3)
{
  list_n=list_noeud[(trunc((i-1)*length(list_noeud)/3)+1):trunc(i*length(list_noeud)/3)]
  save(list=list_n,file=paste("EDAcommun/data/amorce_mer/sauv_niv500000/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
}                                                                                    
write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv500000/noeud_",bas,".txt",sep=""),sep="\t",dec=".",row.names=FALSE)


#rattrape oubli
#  system.time(
#  for(n in 1:dim(noeuds)[1])
#  {
#    cat(n)
#    noeud=get(paste("noeud_",noeuds[n,"Id_BDCARTHAGE"],sep=""))
#    noeuds[n,"distance_mer"]=extract_mer(noeud)
#    noeuds[n,"noeud_mer"]=noeud@noeud_mer
#    cat(paste("\t",noeud@id,"\t",noeud@noeud_mer,"\t",extract_niveau(noeud),"\t",extract_mer(noeud),"\n"))
#  }
#  )
#



######################################
bas=2
niveau=20
step_niveau=3
for(i in 1:3)
{
  cat(paste(bas," : ",i,"\n"))
  load(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
}
list_noeud=ls(pattern="noeud_")
n_bassin=read.table("EDAcommun/data/amorce_mer/Noeuds_bassin_final.txt",header=TRUE,sep="\t")

noeuds=noeuds[noeuds$Id_BDCARTHAGE %in% n_bassin[n_bassin$bassin==bas,"Id_BDCARTHAGE"],]
#write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",col.names=TRUE,row.names=FALSE)
noeuds=read.table(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",header=TRUE)

noeuds$niveau=-999
noeuds[noeuds$situation=="mer","niveau"]=0
noeuds[noeuds$situation=="frontiere","niveau"]=0

#rempli dmer et noeud_mer et niveau
  system.time(
  for(n in 1:dim(noeuds)[1])
  {
    cat(n)
    noeud=get(paste("noeud_",noeuds[n,"Id_BDCARTHAGE"],sep=""))
    noeuds[n,"distance_mer"]=extract_mer(noeud)
    noeuds[n,"noeud_mer"]=noeud@noeud_mer
    noeuds[noeuds$Id_BDCARTHAGE==noeud@id,"niveau"]=extract_niveau(noeud)
    cat(paste("\t",noeud@id,"\t",noeud@noeud_mer,"\t",extract_niveau(noeud),"\t",extract_mer(noeud),"\n"))
  }
  )

#write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",col.names=TRUE,row.names=FALSE)
noeuds=read.table(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",header=TRUE)


niveau_deb=niveau
for(i in 1:trunc(2000/step_niveau))
{
  niveau=niveau_deb+step_niveau*(i-1)
  noeuds_a_faire=noeuds[noeuds$niveau==niveau-1 & !is.na(noeuds$niveau),"Id_BDCARTHAGE"]
  
  for(n in noeuds_a_faire){
    cat(paste("\n\n",n,"\n\n",sep=""))
    parcours_amont(get(paste("noeud_",n,sep="")),niveau=niveau,niveau_max=niveau+step_niveau)
  }
}

plot(table(noeuds$niveau))
hist(noeuds[noeuds$distance_mer>=0,"distance_mer"])
barplot(with(noeuds,tapply(distance_mer,noeud_mer,max)))

for(i in 1:3)
{
  list_n=list_noeud[(trunc((i-1)*length(list_noeud)/3)+1):trunc(i*length(list_noeud)/3)]
  save(list=list_n,file=paste("EDAcommun/data/amorce_mer/sauv_niv500000/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
}                                                                                    
write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv500000/noeud_",bas,".txt",sep=""),sep="\t",dec=".",row.names=FALSE)

######################################
bas=3 #Noeud_250001911 noeud_100013157  noeud_415002572 noeud_415002092   noeud_415000142 noeud_100012147 noeud_100013029 noeud_415000765 noeud_100011617 inexistant
niveau=20
step_niveau=20
for(i in 1:3)
{
  cat(paste(bas," : ",i,"\n"))
  load(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
}
list_noeud=ls(pattern="noeud_")
n_bassin=read.table("EDAcommun/data/amorce_mer/Noeuds_bassin_final.txt",header=TRUE,sep="\t")

load(file="EDAcommun/data/amorce_mer/noeuds_troncon_total.RData")
noeuds=noeuds[noeuds$Id_BDCARTHAGE %in% n_bassin[n_bassin$bassin==bas,"Id_BDCARTHAGE"],]
#write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",col.names=TRUE,row.names=FALSE)
noeuds=read.table(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",header=TRUE)

noeuds$niveau=-999
noeuds[noeuds$situation=="mer","niveau"]=0
noeuds[noeuds$situation=="frontiere","niveau"]=0

#rempli dmer et noeud_mer et niveau
  system.time(
  for(n in 1:dim(noeuds)[1])
  {
    cat(n)
    noeud=get(paste("noeud_",noeuds[n,"Id_BDCARTHAGE"],sep=""))
    noeuds[n,"distance_mer"]=extract_mer(noeud)
    noeuds[n,"noeud_mer"]=noeud@noeud_mer
    noeuds[noeuds$Id_BDCARTHAGE==noeud@id,"niveau"]=extract_niveau(noeud)
    cat(paste("\t",noeud@id,"\t",noeud@noeud_mer,"\t",extract_niveau(noeud),"\t",extract_mer(noeud),"\n"))
  }
  )

#write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",col.names=TRUE,row.names=FALSE)
noeuds=read.table(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",header=TRUE)


niveau_deb=niveau
for(i in 1:100)
{
  niveau=niveau_deb+step_niveau*(i-1)
  noeuds_a_faire=noeuds[noeuds$niveau==niveau-1 & !is.na(noeuds$niveau),"Id_BDCARTHAGE"]
  
  for(n in noeuds_a_faire){
    cat(paste("\n\n",n,"\n\n",sep=""))
    parcours_amont(get(paste("noeud_",n,sep="")),niveau=niveau,niveau_max=niveau+step_niveau)
  }
}

plot(table(noeuds$niveau))
hist(noeuds[noeuds$distance_mer>=0,"distance_mer"])
barplot(with(noeuds,tapply(distance_mer,noeud_mer,mean)))

for(i in 1:3)
{
  list_n=list_noeud[(trunc((i-1)*length(list_noeud)/3)+1):trunc(i*length(list_noeud)/3)]
  save(list=list_n,file=paste("EDAcommun/data/amorce_mer/sauv_niv500000/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
}                                                                                    
write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv500000/noeud_",bas,".txt",sep=""),sep="\t",dec=".",row.names=FALSE)


######################################
bas=4   #  noeud_300027133 inexistant noeud_300027118 inexistant noeud_300040141 inexistant  noeud_300027023 inexistant noeud_300026620 inexistant  noeud_605000594 inexistant noeud_611004642 inexistant
niveau=20
step_niveau=20
for(i in 1:3)
{
  cat(paste(bas," : ",i,"\n"))
  load(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
}
list_noeud=ls(pattern="noeud_")
n_bassin=read.table("EDAcommun/data/amorce_mer/Noeuds_bassin_final.txt",header=TRUE,sep="\t")

load(file="EDAcommun/data/amorce_mer/noeuds_troncon_total.RData")
noeuds=noeuds[noeuds$Id_BDCARTHAGE %in% n_bassin[n_bassin$bassin==bas,"Id_BDCARTHAGE"],]
#write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",col.names=TRUE,row.names=FALSE)
noeuds=read.table(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",header=TRUE)

noeuds$niveau=-999
noeuds[noeuds$situation=="mer","niveau"]=0
noeuds[noeuds$situation=="frontiere","niveau"]=0


#rempli dmer et noeud_mer et niveau
  system.time(
  for(n in 1:dim(noeuds)[1])
  {
    cat(n)
    noeud=get(paste("noeud_",noeuds[n,"Id_BDCARTHAGE"],sep=""))
    noeuds[n,"distance_mer"]=extract_mer(noeud)
    noeuds[n,"noeud_mer"]=noeud@noeud_mer
    noeuds[n,"niveau"]=extract_niveau(noeud)
    cat(paste("\t",noeud@id,"\t",noeud@noeud_mer,"\t",extract_niveau(noeud),"\t",extract_mer(noeud),"\n"))
  }
  )

#write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",col.names=TRUE,row.names=FALSE)
noeuds=read.table(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",header=TRUE)


niveau_deb=niveau
for(i in 1:100)
{
  niveau=niveau_deb+step_niveau*(i-1)
  noeuds_a_faire=noeuds[noeuds$niveau==niveau-1 & !is.na(noeuds$niveau),"Id_BDCARTHAGE"]
  
  for(n in noeuds_a_faire){
    cat(paste("\n\n",n,"\n\n",sep=""))
    parcours_amont(get(paste("noeud_",n,sep="")),niveau=niveau,niveau_max=niveau+step_niveau)
  }
}

plot(table(noeuds$niveau))
hist(noeuds[noeuds$distance_mer>=0,"distance_mer"])
barplot(with(noeuds,tapply(distance_mer,noeud_mer,mean)))

for(i in 1:3)
{
  list_n=list_noeud[(trunc((i-1)*length(list_noeud)/3)+1):trunc(i*length(list_noeud)/3)]
  save(list=list_n,file=paste("EDAcommun/data/amorce_mer/sauv_niv500000/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
}                                                                                    
write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv500000/noeud_",bas,".txt",sep=""),sep="\t",dec=".",row.names=FALSE)
######################################

bas=5 # noeud_617001855 inexistant noeud_617001099 inexistant noeud_617001495 inexistant
niveau=20
step_niveau=20
for(i in 1:3)
{
  cat(paste(bas," : ",i,"\n"))
  load(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
}
list_noeud=ls(pattern="noeud_")
n_bassin=read.table("EDAcommun/data/amorce_mer/Noeuds_bassin_final.txt",header=TRUE,sep="\t")

load(file="EDAcommun/data/amorce_mer/noeuds_troncon_total.RData")
noeuds=noeuds[noeuds$Id_BDCARTHAGE %in% n_bassin[n_bassin$bassin==bas,"Id_BDCARTHAGE"],]
#write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",col.names=TRUE,row.names=FALSE)
noeuds=read.table(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",header=TRUE)

noeuds$niveau=-999
noeuds[noeuds$situation=="mer","niveau"]=0
noeuds[noeuds$situation=="frontiere","niveau"]=0


#rempli dmer et noeud_mer et niveau
  system.time(
  for(n in 1:dim(noeuds)[1])
  {
    cat(n)
    noeud=get(paste("noeud_",noeuds[n,"Id_BDCARTHAGE"],sep=""))
    noeuds[n,"distance_mer"]=extract_mer(noeud)
    noeuds[n,"noeud_mer"]=noeud@noeud_mer
    noeuds[n,"niveau"]=extract_niveau(noeud)
    cat(paste("\t",noeud@id,"\t",noeud@noeud_mer,"\t",extract_niveau(noeud),"\t",extract_mer(noeud),"\n"))
  }
  )

#write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",col.names=TRUE,row.names=FALSE)
noeuds=read.table(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",header=TRUE)


niveau_deb=niveau
for(i in 1:100)
{
  niveau=niveau_deb+step_niveau*(i-1)
  noeuds_a_faire=noeuds[noeuds$niveau==niveau-1 & !is.na(noeuds$niveau),"Id_BDCARTHAGE"]
  
  for(n in noeuds_a_faire){
    cat(paste("\n\n",n,"\n\n",sep=""))
    parcours_amont(get(paste("noeud_",n,sep="")),niveau=niveau,niveau_max=niveau+step_niveau)
  }
}

plot(table(noeuds$niveau))
hist(noeuds[noeuds$distance_mer>=0,"distance_mer"])
barplot(with(noeuds,tapply(distance_mer,noeud_mer,mean)))

for(i in 1:3)
{
  list_n=list_noeud[(trunc((i-1)*length(list_noeud)/3)+1):trunc(i*length(list_noeud)/3)]
  save(list=list_n,file=paste("EDAcommun/data/amorce_mer/sauv_niv500000/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
}                                                                                    
write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv500000/noeud_",bas,".txt",sep=""),sep="\t",dec=".",row.names=FALSE)

######################################

bas=6
niveau=20
step_niveau=20
for(i in 1:3)
{
  cat(paste(bas," : ",i,"\n"))
  load(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
}
list_noeud=ls(pattern="noeud_")
n_bassin=read.table("EDAcommun/data/amorce_mer/Noeuds_bassin_final.txt",header=TRUE,sep="\t")

load(file="EDAcommun/data/amorce_mer/noeuds_troncon_total.RData")
noeuds=noeuds[noeuds$Id_BDCARTHAGE %in% n_bassin[n_bassin$bassin==bas,"Id_BDCARTHAGE"],]
#write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",col.names=TRUE,row.names=FALSE)
noeuds=read.table(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",header=TRUE)

noeuds$niveau=-999
noeuds[noeuds$situation=="mer","niveau"]=0
noeuds[noeuds$situation=="frontiere","niveau"]=0


#rempli dmer et noeud_mer et niveau
  system.time(
  for(n in 1:dim(noeuds)[1])
  {
    cat(n)
    noeud=get(paste("noeud_",noeuds[n,"Id_BDCARTHAGE"],sep=""))
    noeuds[n,"distance_mer"]=extract_mer(noeud)
    noeuds[n,"noeud_mer"]=noeud@noeud_mer
    noeuds[n,"niveau"]=extract_niveau(noeud)
    cat(paste("\t",noeud@id,"\t",noeud@noeud_mer,"\t",extract_niveau(noeud),"\t",extract_mer(noeud),"\n"))
  }
  )

#write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",col.names=TRUE,row.names=FALSE)
noeuds=read.table(file=paste("EDAcommun/data/amorce_mer/sauv_niv",niveau,"/noeud_",bas,".txt",sep=""),sep="\t",dec=".",header=TRUE)


niveau_deb=niveau
for(i in 1:100)
{
  niveau=niveau_deb+step_niveau*(i-1)
  noeuds_a_faire=noeuds[noeuds$niveau==niveau-1 & !is.na(noeuds$niveau),"Id_BDCARTHAGE"]
  
  for(n in noeuds_a_faire){
    cat(paste("\n\n",n,"\n\n",sep=""))
    parcours_amont(get(paste("noeud_",n,sep="")),niveau=niveau,niveau_max=niveau+step_niveau)
  }
}

plot(table(noeuds$niveau))
hist(noeuds[noeuds$distance_mer>=0,"distance_mer"])
barplot(with(noeuds,tapply(distance_mer,noeud_mer,mean)))

for(i in 1:3)
{
  list_n=list_noeud[(trunc((i-1)*length(list_noeud)/3)+1):trunc(i*length(list_noeud)/3)]
  save(list=list_n,file=paste("EDAcommun/data/amorce_mer/sauv_niv500000/noeud_object_bassin_",bas,"_",i,".RData",sep=""))
}                                                                                    
write.table(noeuds,file=paste("EDAcommun/data/amorce_mer/sauv_niv500000/noeud_",bas,".txt",sep=""),sep="\t",dec=".",row.names=FALSE)

######################################

#bassin ers_full
#405003429 : milieu de ce bassin
#448000410 : mer
# liste des noeuds du bassin : c("448000410","405003435","405003434","405003431","405003428","405003429","405003425","405003425")

noeud_total[["405003429"]]=voisin(source=noeud_total[["405003429"]],relation=troncon_total,referentiel=noeud_total)

a=noeud_total[noeud_total[["405003429"]]@voisin$ami]






#rebut essai
noeud1=new("noeud",id=as.character(noeuds[1,"Id_BDCARTHAGE"]),nature=as.character(noeuds[1,"situation"]),dmer=rep(0,1))
noeud2=new("noeud",id=as.character(noeuds[2,"Id_BDCARTHAGE"]),nature=as.character(noeuds[2,"situation"]),dmer=rep(0,1))

noeud_total=new("list_noeud",list(noeud1,noeud2))
neuneu=nommer(neuneu)



essai3=new("noeud")
essai3=remplir(essai3,noeuds[3,])




essai2=new("troncon",id=rep(as.character(troncon_longueur[,"Id_BDCARTHAGE"]),2),noeud1=c(as.character(troncon_longueur$Id_BDCARTHAGE_Noeud_Initial),as.character(troncon_longueur$Id_BDCARTHAGE_Noeud_Final)),noeud2=c(as.character(troncon_longueur$Id_BDCARTHAGE_Noeud_Final),as.character(troncon_longueur$Id_BDCARTHAGE_Noeud_Initial)),longueur=rep(troncon_longueur$longueur,2))



voisin=function(noeud,troncon)
{
  troncon[troncon@noeud1 %in% noeud@id]
}

voisin(essai1[1],essai2)


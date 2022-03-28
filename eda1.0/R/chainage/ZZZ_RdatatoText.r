
path<-file.path("EDAcommun/data/amorce_mer/niveau_0_1.RData") # il faut le nom d'un fichier dans le répertoire
source("EDAcommun/prg/init/sauve.r")
fileName=loadfile(path)
load(file=fileName)
#attention desfois ca plante en passant par là
write.table(noeuds,file="EDAcommun/data/niveau_1055_4_2000.txt",sep="\t",row.names=FALSE,col.names=TRUE)
#rm(list=c("noeuds", "troncon_total", ls(pattern="parcours_")))



#
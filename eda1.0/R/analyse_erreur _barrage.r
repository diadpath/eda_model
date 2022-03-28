
bar=read.table(file=paste("EDALB/data/extraction_parametre_Marion/bar4pred.txt",sep=""),header=TRUE)
bar=bar[order(bar$ID_final),]
unique(bar$Auteur)
bar$ppm=bar$Auteur=="Pierre Steinbach"|bar$Auteur=="PM Chapon"
noeuds=read.table("EDAcommun/data/amorce_mer/bassin final/source/noeud_source_bar4.txt",sep="",header=TRUE) 

bardetail=read.table("EDAcommun/data/amorce_mer/bassin final/source/bardetail4.txt",header=TRUE)

bardetail[bardetail$ouv_id=="VILA-01" ,]
bar[bar$id_bdcarthage==448000435,] #tronçon 448000435
noeuds[noeuds$Id_BDCARTHAGE==408002411,]


# noeud source 

(noeud_en_cours=noeuds[noeuds$Id_BDCARTHAGE==408002411,])

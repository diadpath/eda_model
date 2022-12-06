# Nom fichier :        fn_sql_readsql.R
# Projet :             eda/EDAcommun/prg/peche
# Organisme :          IAV
# Auteur :             Cédric Briand
# Contact :            cedric.briand@lavilaine.com
# Date de creation :   26/02/2007 11:33:07
# Compatibilite :      R 2.4.0
# Etat :               OK
# Description          fonction générique de creation de scripts à partir d'un
#                      fichier sql
#**********************************************************************

fn_sql_readsql<- function(con,ok=TRUE,warn=TRUE){
        #fonction pour lire les objects de type sql, et renvoyer une requète
        vecteurchar<-readLines(con, n = -1, ok , warn)
        newvecteurchar=character
        newvecteurchar=vecteurchar [1]
        if  (length(vecteurchar)>1){
                for (i in 2:length(vecteurchar)) {
                #cat(vecteurchar[i])
                #cat("\n")
                #vecteurchar[i]<-sub(pattern="\t",replacement="",x=vecteurchar[i])
                #cat(vecteurchar[i])
                newvecteurchar=paste(newvecteurchar,vecteurchar[i])
                }
        }
        return (newvecteurchar)
}
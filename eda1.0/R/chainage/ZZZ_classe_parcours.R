# Nom fichier :        classe_parcours.R
# Projet :             EDA/EDAcommun
# Version :            1.0
# Organisme :          ONEMA
# Auteur :             Laurent Beaulaton
# Contact :            laurent.beaulaton@onema.fr
# Date de creation :    03/03/2008 14:52:31
# Description :         création des classes (et méthodes basiques) S4 permettant le parcours du réseau
# Data needed
# Packages needed :     
# remarques
#
#**********************************************************************

##################
# méthodes standard
##################
setGeneric("nommer",def=function(object,nom) standardGeneric("nommer"))
setGeneric("remplir",def=function(object,remplissage,...) standardGeneric("remplir"))
setGeneric("voisin",def=function(source,relation,sens) standardGeneric("voisin"))
setGeneric("distance_mer",def=function(object) standardGeneric("distance_mer"))


##################
# classe noeud
##################

#fonction pour valider les objects de classe noeud
validite_noeud=function(object)
{
  rep1=length(object@id)==1
  rep2=length(object@nature)==1
  rep3=length(object@dmer)==1
  rep4=length(object@etat)==1
  rep5=length(object@noeud_mer)==1
  rep6=length(object@noeud_source)==1
  rep7=length(object@dsource)==1
  return(ifelse(rep1 & rep2 & rep3 & rep4 & rep5 & rep6 & rep7,TRUE,c(1:7)[!c(rep1, rep2, rep3, rep4, rep5, rep6, rep7)]))
}

#définition de la classe
setClass(Class="noeud",representation=representation(id="character",nature="character",etat="character",voisin_amont="data.frame",voisin_aval="data.frame",noeud_mer="character",noeuds_aval="character",dmer="numeric",noeud_source="character",noeuds_amont="character",dsource="numeric"),validity=validite_noeud)

#spécification de la méthode remplir
remplir_noeud=function(object,remplissage,relation)
{
  object@id=as.character(remplissage$Id_BDCARTHAGE)
  object@nature=as.character(remplissage$situation)
  object@etat=as.character(remplissage$etat)
  object@voisin_amont=voisin_noeud(object,relation,sens="amont")
  object@voisin_aval=voisin_noeud(object,relation,sens="aval")
  object@noeud_mer=as.character(remplissage$noeud_mer)
  object@noeuds_aval="NA"
  object@dmer=remplissage$distance_mer
  object@noeud_source="NA"
  object@noeuds_amont="NA"
  object@dsource=-999
  validObject(object)
  return(object)
}
setMethod(remplir,signature=signature("noeud"),remplir_noeud)

#spécification de la méthode voisin
voisin_noeud=function(source,relation,sens)
{
  idnoeud=source@id
  if(sens=="amont")
    {
      voisinnage=relation[relation@noeud_aval==idnoeud] 
      slot_voisin=data.frame(ami=voisinnage@noeud_amont,distance=voisinnage@longueur,id_troncon=voisinnage@id)
    } else
    {
      voisinnage=relation[relation@noeud_amont==idnoeud]
      slot_voisin=data.frame(ami=voisinnage@noeud_aval,distance=voisinnage@longueur,id_troncon=voisinnage@id)
    }  
  slot_voisin$ami=as.character(slot_voisin$ami)
  return(slot_voisin)
}
setMethod(voisin,signature=signature("noeud"),voisin_noeud)


#spécification de la méthode distance_mer
setMethod("distance_mer",signature=signature("noeud"),definition=function(object) object@dmer)

#specifiaction de la méthode  [
setMethod("[",signature=signature("noeud"),definition=function(x,i,j,drop)
{
  res=new("noeud",id=x@id[i],nature=x@nature[i],dmer=x@dmer[i])
  return(res)
})

#parcours amont
parcours_amont=function(noeud,niveau=1,niveau_max=1000000)
{
  if(noeud@dmer<0) err1
  if(dim(noeud@voisin_amont)[1]<1) #pas de noeud amont --> source
  {
    noeud@nature="source"
    noeuds[noeuds$Id_BDCARTHAGE==noeud@id,"situation"]<<-"source"
    # stoque a la fois dans un datat frame et dans l'object
  } else
  {
    voisin=noeud@voisin_amont
    voisin$ami=paste("noeud_",voisin$ami,sep="")  #   nom complet de l'object noeud qui correspond
    for(i in 1:dim(noeud@voisin_amont)[1])      #parcours de tous les voisins amont
    {
      if(exists(voisin[i,"ami"]))       # teste l'existence du noeud voin, peut ne pas être chargé si il est sur un aute bassin
      {
        noeud_suivant=get(voisin[i,"ami"])  #récupère l'object neoud correspondant au voisin
        dist_nouv=noeud@dmer+ voisin[i,"distance"]         #calcul de la nouvelle distance à la mer
        dist_ancien=noeud_suivant@dmer       # si il y une dist à la mer dans le noeud inferieure à la distance déjà sockée, remplacement par le nouveau 
        if((dist_nouv<dist_ancien | dist_ancien==-999) & niveau<niveau_max)
        {
          noeud_suivant@dmer=dist_nouv
          noeud_suivant@noeud_mer=noeud@noeud_mer
          noeud_suivant@noeuds_aval=c(noeud@noeuds_aval,noeud@id)   #on stocke la chaine 
          noeud_suivant@etat="fait"
          assign(voisin[i,"ami"],noeud_suivant,envir=globalenv())   #stocke dans l'environnement de base le neoud suivant
          cat(paste("N",niveau,"\t",voisin[i,"ami"],"\n",sep=""))
          noeuds[noeuds$Id_BDCARTHAGE==noeud_suivant@id,"niveau"]<<-niveau       # on stocke dans le data frame pour gagner du temps
          noeuds[noeuds$Id_BDCARTHAGE==noeud_suivant@id,"noeud_mer"]<<-noeud@noeud_mer
          noeuds[noeuds$Id_BDCARTHAGE==noeud_suivant@id,"distance_mer"]<<-noeud_suivant@dmer
          parcours_amont(noeud_suivant,niveau=niveau+1,niveau_max=niveau_max)   #parcours amont u noeud amont qu'on vient de parcourir
          # necessite de modifier les imbrications autorisées 
        } else cat("s")      # indique un parcours moins efficace
      } else
      {
        warning(paste(voisin[i,"ami"]," inexistant\n",sep=""))
      }
    }
  }
}

#extraction du niveau
extract_niveau=function(noeud)
{
  rep=NA
  if(length(noeud@noeuds_aval)>1)
    rep=length(noeud@noeuds_aval)-1
  if(noeud@nature %in% c("mer","frontiere"))
    rep=0
  return(rep)
}

#extraction de dmer
extract_mer=function(noeud)
{
  rep=noeud@dmer
  return(rep)
}


###################
## classe list_noeud
###################
#
##fonction pour valider les objects de classe list_noeud
#validite_list_noeud=function(object)
#{
#  n=length(object)
#  reponse=TRUE
#  for(i in 1:n)
#    reponse=reponse & class(object[[i]])=="noeud"
#  return(reponse)
#}
#
##definition de la classe
#setClass(Class="list_noeud",representation=representation("list"),validity=validite_list_noeud)
#
##spécification de la méthode nommer
#nommer_list_noeud=function(object,nom)
#{
#  n=length(object)
#  nom=character()
#  for(i in 1:n)
#  {
#    if(trunc(i/1000)==i/1000)  cat(paste(i,"/",n,"\n",sep=""))
#    nom[i]=object[[i]]@id
#  }
#  names(object)=nom
#  return(object)
#}
#setMethod(nommer,signature=signature("list_noeud"),nommer_list_noeud)
#
##spécification de la méthode remplir
#
#remplir_list_noeud=function(object,remplissage,relation)
#{
##object = list_noeud
##remplissage = table de noeud
#  n=dim(remplissage)[1]
#  for(i in 1:n)
#  {
#    if(trunc(i/10)==i/10)  cat(paste(i,"/",n,"\n",sep=""))
#    noeud_rempli=new("noeud")
#    noeud_rempli=remplir(noeud_rempli,remplissage[i,],relation)
#    object[[i]]=noeud_rempli
#  }
#  return(object)
#}
#setMethod(remplir,signature=signature("list_noeud"),remplir_list_noeud)
##
###specifiaction de la méthode  [
##setMethod("[",signature=signature("list_noeud"),definition=function(x,i,j,drop)
##{
##  selec=(1:length(x))[names(x)%in% i]
##  res=new("list_noeud")
##  
##  for(k in 1:length(selec))
##    res[[k]]=x[[selec[k]]]
##  #res=new("noeud",id=x@id[i],nature=x@nature[i],dmer=x@dmer[i])
##  return(res)
##})
#
##################
# classe troncon
##################

setClass(Class="troncon",representation=representation(id="character",noeud_amont="character",noeud_aval="character",longueur="numeric"))

#spécification de la méthode distance_mer
setMethod("distance_mer",signature=signature("troncon"),definition=function(object) sum(object@longueur))

#specifiaction de la méthode  [
setMethod("[",signature=signature("troncon"),definition=function(x,i,j,drop)
{
  res=new("troncon",id=x@id[i],noeud_amont=x@noeud_amont[i],noeud_aval=x@noeud_aval[i],longueur=x@longueur[i])
  return(res)
})


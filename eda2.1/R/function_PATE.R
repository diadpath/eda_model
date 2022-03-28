# function_PATE.R
# Function to calculate the mortality induced by turbine
#
# EDA2.1 
# Created 27 févr. 2012
# ONEMA, IAV, IRSTEA
# Author: Hilaire Drouineau, Patrick Lambert, Celine Jouanin
###############################################################################



#' calculRatioDebits
#' @description	renvoit une matrice de ratio de debit ne passant pas par les turbines (une ligne=un ouvrage, une colonne=un ratio de débits turbinés)
#' @aliases calculRatioDebits
#' @usage calculRatioDebits(Q,Qequipement,Qmodule)
#' @param Q matrice de débits (une ligne par ouvrage et une colonne par debits)
#' @param Qequipement: vecteur de débits d'equipements (un par ouvrage)
#' @param Qmodule: vecteur de modules (un par ouvrage)
#' @return ratioQ A matrix with the ratio of flows, the proportion of eel escaping turbines is a logistic funciton of that ratio of flow
#' @author Hilaire Drouineau, Patrick Lambert, Celine Jouanin
#' @export
#' Q=debitsClasses
calculRatioDebits=function(Q,Qequipement,Qmodule){
	Qreserve=0.1*Qmodule	
	#on transforme tous les objects en matrice de même dimensions
	Qreserve_mat=matrix(data=rep(Qreserve,ncol(Q)),nrow=length(Qreserve),ncol=ncol(Q),byrow=FALSE)
	Qequipement_mat=matrix(data=rep(Qequipement,ncol(Q)),nrow=length(Qequipement),ncol=ncol(Q),byrow=FALSE)	
	Qturb=pmin(pmax(Q-Qreserve_mat,0),Qequipement_mat) #matrice des débits turbinés
   # Le débit turbiné est nul quand le débit est inférieur au débit réservé (10 % du module interannuel Qi).
   # au delà il augmente jusqu'à atteindre le débit d'équipement (c'est le min ente Q equipement et Q-Qreservé	
	(Q-Qturb)/Q #ratio de debit ne passant pas par les turbines
}
#' propPassageTurbine
#' @description renvoit la matrice des proportions passant par les turbines avec une ligne par ouvrage et 3 colonnes, meilleure, mediane, pire,
#' calculé a partir d'une regression logistique 
#' @aliases propPassageTurbine
#' @usage propPassageTurbine(ratioQ,delta)
#' @param ratioQ matrice contenant les ratios de débits classés (débits ne passant pas les turbiens) (une ligne par ouvrage et une colonne par débits classes)
#' @param delta coefficient for logistic regression, a matrix of size 2:3 
#' @return a matrix with the proportion of eel going through the turbines
#' @author Hilaire Drouineau, Patrick Lambert, Celine Jouanin
#' @export
propPassageTurbine=function(ratioQ,delta){
	prop=matrix(0,nrow(ratioQ),3) #matrice des proportions ne passant pas par les turbines	
	#situation 1: dans le meilleur des cas tous les indiv partent à Q99 et on utilise la fonction avec le delta le plus favorable
	prop[,1]=1/(1+exp(-(delta[1,1]+delta[2,1]*ratioQ[,ncol(ratioQ)])))
	#situation 3: dans le pire des cas tous les indiv partent à 75 et on utilise la fonction avec le delta la moins favorable
	prop[,3]=1/(1+exp(-(delta[1,3]+delta[2,3]*ratioQ[,1])))	
	#situation 2: la situation intermédiaire, on a du monde qui part à chaque débits classés
	prop[,2]=rowMeans(1/(1+exp(-(delta[1,2]+delta[2,2]*ratioQ))))
	return(1-prop) # proportion ang passant par tubines
}

#' propPassageTurbine2
#' @description fonction simplifiée pour le saumon, simplement au pro rata du débit
#' @aliases propPassageTurbine2
#' @usage propPassageTurbine2(ratioQ)
#' @param ratioQ matrice contenant les ratios de débits classés (une ligne par ouvrage et une colonne par débits classes)
#' @return a matrix with the proportion of eel going through the turbines
#' @author Hilaire Drouineau, Patrick Lambert, Celine Jouanin
#' @export
propPassageTurbine2=function(ratioQ){
	prop=matrix(0,nrow(ratioQ),3) #matrice des proportions ne passant pas par les turbines	
	#situation 1: dans le meilleur des cas tous les indiv partent à Q90 (99 ang) et on utilise la fonction avec le delta le plus favorable
	# ratioQ = ratio de ce qui ne passe pas ds turb pour 5 deb classes
  prop[,1]=ratioQ[,ncol(ratioQ)]
	#situation 3: dans le pire des cas tous les indiv partent à Q10 (Q75) et on utilise la fonction avec le delta la moins favorable
	prop[,3]=ratioQ[,1]
	#situation 2: la situation intermédiaire, on a du monde qui part à chaque débits classés
	prop[,2]=rowMeans(ratioQ)
	return(1-prop) # proportion ang passant par tubines
}

#Différentes approches à comparer
#3 situations pour alphai
#alphai par défaut alphai=c(1.5,2.7,3.8,4.8,6.4) (médiane des débit classés de référence cf.Modèle de mortalité des anguilles argentées)
#alphai annuel par BV issu rht
#alphai octobre-avril par BV issu RHT

#tau 
#tau par défaut tau=c(0.13,0.35,0.65)
#tau par barrage pour 70cm tau=rep(mortalite70cm,3)

#' calculMortaliteOuvrage
#' @description renvoit la matrice des mortalites avec une ligne par ouvrage et 3 colonnes, meilleure, mediane, pire
#' @aliases calculMortaliteOuvrage
#' @usage calculMortaliteOuvrage(Qmodule,Qequipement,alphai=c(1.5,2.7,3.8,4.8,6.4),	delta=cbind(c(-2.4,8.7877),c(-2.400580,5.767987),c(-4.558, 7)),tau=c(0.13,0.35,0.65))
#' @param Qmodule valeur ou vecteur de modules (un par ouvrage) see \link{\code{calculRatioDebits}}
#' @param Qequipement valeur ou vecteur de débits d'équipements (un par ouvrage) see \link{\code{calculRatioDebits}}
#' @param alphai vecteurs des rapports entre Qmodule et Q75, Q90, Q95, Q97.5 et Q99
#' @param delta: matrices des coefficients des régressions logistiques par ouvrage- 1ère colonne situation meilleure, 2ème colonne situation mediane et 3ème colonne situation pire
#' @param tau: vecteurs des mortalités ouvrage (moyenne pondérée des mortalités par les débits de chaque turbine) ou hyp (basse, moyenne mediane)
#' @return a matrix with mortalities of eel at each dam
#' @author Hilaire Drouineau, Patrick Lambert, Celine Jouanin
#' @export
calculMortaliteOuvrage=function(Qmodule,
		Qequipement,
		alphai=c(1.5,2.7,3.8,4.8,6.4),
		delta=cbind(c(-2.4,8.7877),c(-2.400580,5.767987),c(-4.558, 7)),
		tau=c(0.13,0.35,0.65)){
	if(length(alphai)==5){
		debitsClasses=Qmodule %o% alphai #une matrice avec une ligne par ouvrage et en colonne les différents débits classés
	}else{
		debitsClasses=cbind(Qmodule*alphai[,1],Qmodule*alphai[,2],Qmodule*alphai[,3],Qmodule*alphai[,4],Qmodule*alphai[,5])
	}
	ratioDebits=calculRatioDebits(debitsClasses,Qequipement,Qmodule)
	propTurb=propPassageTurbine(ratioDebits,delta) #proportion passant dans les turbines selon les 3 scénarios
	if(length(tau)==3){
		return(matrix(rep(tau, length(Qmodule)), length(Qmodule), length(tau), byrow=TRUE)  * propTurb)
	}else{
		return(tau  * propTurb)
	}
}

#' calculMortaliteOuvrage2 saumon
#' @description renvoit la matrice des mortalites avec une ligne par ouvrage et 3 colonnes, meilleure, mediane, pire
#' @aliases calculMortaliteOuvrage
#' @usage calculMortaliteOuvrage(Qmodule,Qequipement,alphai=c(1.5,2.7,3.8,4.8,6.4),	delta=cbind(c(-2.4,8.7877),c(-2.400580,5.767987),c(-4.558, 7)),tau=c(0.13,0.35,0.65))
#' @param Qmodule valeur ou vecteur de modules (un par ouvrage) see \link{\code{calculRatioDebits}}
#' @param Qequipement valeur ou vecteur de débits d'équipements (un par ouvrage) see \link{\code{calculRatioDebits}}
#' @param alphai vecteurs des rapports entre Qmodule et Q75, Q90, Q95, Q97.5 et Q99
#' @param delta: matrices des coefficients des régressions logistiques par ouvrage- 1ère colonne situation meilleure, 2ème colonne situation mediane et 3ème colonne situation pire
#' @param tau: vecteurs des mortalités turbines (basse, moyenne mediane)
#' @return a matrix with mortalities of eel at each dam
#' @author Hilaire Drouineau, Patrick Lambert, Celine Jouanin
#' @export
calculMortaliteOuvrage2=function(Qmodule,
		Qequipement,
		alphai=c(1.5,2.7,3.8,4.8,6.4),
		tau=c(0.13,0.35,0.65)){
	if(length(alphai)==5){
		debitsClasses=Qmodule %o% alphai #une matrice avec une ligne par ouvrage et en colonne les différents débits classés
	}else{
		debitsClasses=cbind(Qmodule*alphai[,1],Qmodule*alphai[,2],Qmodule*alphai[,3],Qmodule*alphai[,4],Qmodule*alphai[,5])
	}
	ratioDebits=calculRatioDebits(debitsClasses,Qequipement,Qmodule)
	propTurb=propPassageTurbine2(ratioDebits) #proportion passant dans les turbines selon les 3 scénarios
	if(length(tau)==3){
		return(matrix(rep(tau, length(Qmodule)), length(Qmodule), length(tau), byrow=TRUE)  * propTurb)
	}else{
		return(tau  * propTurb)
	}
}
#calculMortaliteOuvrage(c(100,200,122),c(20,30,2000))


#> calculMortaliteOuvrage(c(100,200,122),c(20,30,2000))
#[,1]       [,2]       [,3]
#[1,] 0.0006772204 0.01142688 0.03183921
#[2,] 0.0014209479 0.02499137 0.06742927
#[3,] 0.7086361240 0.71419843 0.78781564

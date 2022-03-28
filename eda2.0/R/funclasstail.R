# Nom fichier :        funclasstail.R
# Projet :             /EDAcommun/prg/peche
# Organisme :          ONEMA/IAV
# Auteur :             Cédric Briand
# Contact :            cedric.briand@lavilaine.com
# Date de creation :   21/02/2008 17:18:19
# Compatibilite :      R 2.6.0
# Etat :               A tester
# Description         fonction appellée depuis traitement_oracle
#                     qui traite les lots g
#
#dans le cas ou il existe des lots g deux conditions sont  nécéssairs si on veut utiliser des lots reclassés
# le pourcentage de lots reclassés doit être supérieur à 50 % (argument limite de la fonction)
# pour les lots g dont la taille est inférieure à 450 mm, les anguilles ne sont réaffectées aux
# classes de taille que si la gamme de taille du lot (max - min) est inférieure à 150 mm


funclasstail=function(t_densite_final,limite=0.5,rangelotg=150){
	progres<-winProgressBar(title = "progression operations",
			label = paste("progression",
					min = 0,
					max = 1), 
			initial = 0,
			width = 400)
	for(i in 1:nrow(t_densite_final)){
		setWinProgressBar(progres,
				i/nrow(t_densite_final),
				label = paste("niveau=",i,"/",nrow(t_densite_final)))
		j=t_densite_final$op_numero[i]
		# teste de voir si les effectifs reclassés sont assez importants
		if (t_densite_final$ot_effectif[i]>0){
			if (t_densite_final$nbtotalclasstail[i]/t_densite_final$ot_effectif[i]>limite) { # Trop lots non reclassés ?
				if ( dim(lots[lots$op_numero==j,])[1] !=0) {  # y a t'il des lots G ?
					if (max(lots[lots$op_numero==j & lots$lo_taillemin<900 ,"range"],na.rm=TRUE)>=rangelotg) {
						test=FALSE    #pb de longueur de lots G
					}  else {
						test=TRUE     #pas de pb de longueur de lotsG
					}
				} else { 
					test=TRUE     #pas de lots G
				}
				# l'étendue de slots G pour les petites anguilles est elle suffisamment réduite ?
				# récupération des sommes par classes de tailles  et réinjection dans t_densite
				t_densite_final[i,"test_lotG"]=test					
			}			
		}
	}
	close(progres)
	return(t_densite_final)	
}
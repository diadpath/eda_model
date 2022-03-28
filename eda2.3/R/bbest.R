# 
# Author: lbeaulaton
###############################################################################

require("Rsolnp")
datawd <- "C:/workspace/EDAdata/report2.3/data/"
# donnees
donnees = read.csv2(paste0(datawd,"donnees.csv"), dec = ".")

# parametres
survie.initiale = 0.20
M = 0.1386

age = c(0,3,6,12)
duree = c(0.25, NA, NA, 0.25)

poids_civelle_t = 1E-6/3 

# avec survie 20% / barrage et Loire corrigé
# 1 - Adour = 0.9046903
# 2 - Artois = 0.806989
# 3 - Bretagne = 0.1391964
# 4 - Corse = 0.03053646
# 5 - Garonne = 0.3974888
# 6 - Loire = 0.5420669
# 7 - Meuse = 0.01012315
# 8 - Rhin = 0.03710084
# 9 - Rhone = 0.2162049
# 10 - Seine = 0.6823103

#proportion_artois = 0.2106505  # pour séparer seine_artois
#proportion_corse = 0.08664453 # pour séparer rhone_corse
proportion_meuse = 0.01012315 # proportion d'Artois
proportion_rhin = 0.03710084 # proportion d'Artois
#coefficient multiplicateur GEREM
correction_adour = 0.9046903
correction_artois = 0.806989
correction_bretagne = 0.1391964
correction_corse = 0.03053646
correction_garonne = 0.3974888
correction_loire = 0.5420669
correction_rhone = 0.2162049
correction_seine = 0.6823103

coef_recrutement = c(correction_adour, correction_artois, correction_bretagne, correction_corse, correction_garonne, correction_loire, proportion_meuse, proportion_rhin, correction_rhone, correction_seine)

# fonctions
calcul.duree = function(age_p = age, duree_p = duree)
{
	reponse = duree_p
	reponse[2] = age_p[2]-duree_p[1]
	reponse[3] = age_p[3]-age_p[2]
	reponse[4] = age_p[4]-age_p[3]
	return(reponse)
}
	
calcul.mortalite.naturelle = function(duree_p = calcul.duree(), p_survie.initiale = survie.initiale)
{
	mortalite.naturelle = numeric(4)
	mortalite.naturelle[1] = - log(p_survie.initiale)
	mortalite.naturelle[2:4] = duree_p[2:4] * M
	return(mortalite.naturelle)
}

calcul.capture = function(N, Ft, Mt)
{
	return(Ft/(Ft+Mt) * N * (1-exp(-(Ft+Mt))))
}

calcul.baranov = function(N, Ft, Mt)
{
	capture = Ft/(Ft+Mt) * N * (1 - exp(-(Ft+Mt)))
	mortalite.naturelle = Mt/(Ft+Mt) * N * (1 - exp(-(Ft+Mt)))
	N_final = N - capture - mortalite.naturelle
	reponse = c(capture, mortalite.naturelle, N_final)
	names(reponse) = c("capture", "mortalite_naturelle", "N_final")
	return(reponse)
}

a_optimiser_civelle = function(Ft, N, Mt, C)
{
	(calcul.baranov(N, Ft, Mt)[1] - C)^2
}

a_optimiser_jaune = function(A.jaune, N1, Mt, C)
{
	Ft = A.jaune[1]
	return((calcul.baranov(N1, Ft, Mt)["capture"] - C)^2)
}


#######
dynamique = function(parametre = c(coef_recrutement, survie.initiale), capture = donnees[, c("peche.civelle", "peche.jaune", "peche.argentee")], barrage = donnees$barrage, recrutement = donnees$recrutement / poids_civelle_t, taux_exploitation = NULL)
{
	p_coef_recrutement = parametre[1:10]
	#p_coef_recrutement = coef_recrutement
	recrutement = recrutement * p_coef_recrutement
	recrutement[7] =  recrutement[2] * p_coef_recrutement[7]
	recrutement[8] =  recrutement[2] * p_coef_recrutement[8]
	
	recrutement = round(recrutement)
	
	if(!is.null(taux_exploitation))
		capture$peche.civelle = recrutement * taux_exploitation$civelle * poids_civelle_t
	# cacul de Ft.civelle
	Ft.civelle = numeric(10)
	for(n_cas in 1:10)
		Ft.civelle[n_cas] = optim(1, function(x) a_optimiser_civelle(x, recrutement[n_cas], calcul.mortalite.naturelle(p_survie.initiale = parametre[11])[1], capture$peche.civelle[n_cas]/poids_civelle_t), method = "BFGS")$par
	
	# calcul de N.post.civelle
	M.civelle = numeric(10)
	N.post.civelle = numeric(10)
	for(n_cas in 1:10)
	{
		baranov = calcul.baranov(recrutement[n_cas], Ft.civelle[n_cas], calcul.mortalite.naturelle(p_survie.initiale = parametre[11])[1])
		M.civelle[n_cas] = round(baranov["mortalite_naturelle"])
		N.post.civelle[n_cas] = round(baranov["N_final"])
	}
		
	Ft.civelle = round(Ft.civelle, 2)
	#
	N.pre.barrage = round(N.post.civelle * exp(- calcul.mortalite.naturelle()[2]))
	
	if(!is.null(taux_exploitation))
	{
		barrage = round(N.pre.barrage * taux_exploitation$barrage)
		Ht.barrage = numeric(10)
		for(n_cas in 1:10)
		{
			reponse = gosolnp(fun = function(x) a_optimiser_jaune(x, N1 = N.pre.barrage[n_cas], Mt = calcul.mortalite.naturelle()[3], C = barrage[n_cas]), LB = c(0), UB = c(3), control = list(trace = 0))
			Ht.barrage[n_cas] = reponse$pars
		}
	} else Ht.barrage = -log(donnees$Npot.EDA/(donnees$Npot.EDA + barrage))
	

	N.barrage = numeric(10)
	M.anguillette = numeric(10)
	N.post.barrage = numeric(10)
	for(n_cas in 1:10)
	{
		baranov = calcul.baranov(N.pre.barrage[n_cas], Ht.barrage[n_cas], calcul.mortalite.naturelle(p_survie.initiale = parametre[11])[3])
		N.barrage[n_cas] = round(baranov["capture"])
		M.anguillette[n_cas] = round(baranov["mortalite_naturelle"])
		N.post.barrage[n_cas] = round(baranov["N_final"])
	}
	
	
	# cacul de F jaune
	if(!is.null(taux_exploitation))
	{
		capture$peche.jaune = N.post.barrage * taux_exploitation$jaune
	}


	Ft.peche.jaune = numeric(10)
	M.jaune = numeric(10)
	N.post.peche.jaune = numeric(10)
	for(n_cas in 1:10)
	{
		reponse = solnp(pars = c(0.2), fun = function(x) a_optimiser_jaune(x, N1 = N.post.barrage[n_cas], Mt = calcul.mortalite.naturelle()[4], C = capture$peche.jaune[n_cas]), LB = c(0), UB = c(3), control = list(trace = 0))
		Ft.peche.jaune[n_cas] = round(reponse$pars,2)
		baranov = calcul.baranov(N.post.barrage[n_cas], Ft.peche.jaune[n_cas], calcul.mortalite.naturelle()[4])
		M.jaune[n_cas] = round(baranov["mortalite_naturelle"])
		N.post.peche.jaune[n_cas] = round(baranov["N_final"])
	}
		
	
	N.pre.argentee = N.post.peche.jaune
	if(!is.null(taux_exploitation))
		capture$peche.argentee = N.pre.argentee * taux_exploitation$argentee
	
	N.post.argentee = round(N.pre.argentee - capture$peche.argentee)
	Ft.peche.argentee = round(-log(N.post.argentee / N.pre.argentee), 2)
	
	reponse = data.frame(recrutement, Ft.civelle, M.civelle, N.post.civelle, N.pre.barrage, N.barrage, Ht.barrage = round(Ht.barrage, 2), M.anguillette, N.post.barrage, Ft.peche.jaune, M.jaune, N.post.peche.jaune, N.pre.argentee, Ft.peche.argentee, N.post.argentee)
	return(reponse)
}

# fonction d'optimisation 1
a_optimiser_dynamique = function(param, numero_param)
{
	parametre = c(coef_recrutement, survie.initiale)
	parametre[numero_param] = param
	dyna = dynamique(parametre)
	reponse = sum(((ifelse(dyna$N.pre.argentee>0, dyna$N.pre.argentee, donnees$Npot.EDA*1E3) - donnees$Npot.EDA)/donnees$Npot.EDA * log(donnees$Npot.EDA, base = 10))[numero_param]^2)
	ifelse(is.na(reponse), 1e20, reponse)
}

# avec survie 20% / barrage et Loire corrigé
# 1 - Adour = 0.9046903
# 2 - Artois = 0.806989
# 3 - Bretagne = 0.1391964
# 4 - Corse = 0.03053646
# 5 - Garonne = 0.3974888
# 6 - Loire = 0.5420669
# 7 - Meuse = 0.01012315
# 8 - Rhin = 0.03710084
# 9 - Rhone = 0.2162049
# 10 - Seine = 0.6823103


#(sauv_optim_1 = solnp(pars = 0.04, fun = function(x) a_optimiser_dynamique(x, c(7)), LB = c(0.02), UB = c(3), control = list(trace = 6)))
(sauv_optim_1 = gosolnp(fun = function(x) a_optimiser_dynamique(x, c(1)), LB = c(0.02), UB = c(3), control = list(trace = 6)))
(sauv_optim_1 = gosolnp(fun = function(x) a_optimiser_dynamique(x, c(2)), LB = c(0.02), UB = c(3), control = list(trace = 6)))
(sauv_optim_1 = gosolnp(fun = function(x) a_optimiser_dynamique(x, c(10)), LB = c(0.02), UB = c(3), control = list(trace = 6)))
(sauv_optim_1 = gosolnp(fun = function(x) a_optimiser_dynamique(x, c(3)), LB = c(0.02), UB = c(3), control = list(trace = 6)))
(sauv_optim_1 = gosolnp(fun = function(x) a_optimiser_dynamique(x, c(4)), LB = c(0.02), UB = c(3), control = list(trace = 6)))
(sauv_optim_1 = gosolnp(fun = function(x) a_optimiser_dynamique(x, c(5)), LB = c(0.02), UB = c(3), control = list(trace = 6)))

(sauv_optim_1 = gosolnp(fun = function(x) a_optimiser_dynamique(x, c(6)), LB = c(0.02), UB = c(3), control = list(trace = 6)))
(sauv_optim_1 = gosolnp(fun = function(x) a_optimiser_dynamique(x, c(9)), LB = c(0.02), UB = c(3), control = list(trace = 6)))

(sauv_optim_1 = gosolnp(fun = function(x) a_optimiser_dynamique(x, c(7)), LB = c(0), UB = c(1), control = list(trace = 6)))
(sauv_optim_1 = gosolnp(fun = function(x) a_optimiser_dynamique(x, c(8)), LB = c(0), UB = c(1), control = list(trace = 6)))

#####
#n_cas = 6
parametre = c(coef_recrutement, survie.initiale)
#parametre[c(n_cas)] = sauv_optim_1$par
(resultat = data.frame(uga = donnees$uga, dynamique(parametre), Npot.EDA = round(donnees$Npot.EDA)))
round(resultat$N.pre.argentee / resultat$Npot.EDA,2)
#
#p_coef_recrutement = parametre[1:10]
##p_coef_recrutement = coef_recrutement
#recrutement = donnees$recrutement / poids_civelle_t * p_coef_recrutement
#recrutement[7] =  recrutement[2] * p_coef_recrutement[7]
#recrutement[8] =  recrutement[2] * p_coef_recrutement[8]
#recrutement = round(recrutement)
#
##comparaison_barrage = dynamique(parametre, barrage = 0)$N.pre.argentee - resultat$N.pre.argentee
#comparaison_barrage = (calcul.baranov(recrutement[n_cas], rowSums(resultat[, c("Ft.civelle", "Ft.peche.jaune", "Ft.peche.argentee")])[n_cas], sum(calcul.mortalite.naturelle())) - calcul.baranov(recrutement[n_cas], rowSums(resultat[, c("Ft.civelle", "Ht.barrage", "Ft.peche.jaune", "Ft.peche.argentee")])[n_cas], sum(calcul.mortalite.naturelle())))["N_final"]
##barplot(comparaison_barrage / donnees$barrage, names.arg = donnees$uga, las = 2, beside = TRUE, ylim = c(0,3))
##abline(h=1)
#round(comparaison_barrage / donnees$barrage[n_cas], 2)
#		
barplot(rbind(resultat$N.pre.argentee / 1000, resultat$Npot.EDA / 1000), names.arg = donnees$uga, las = 2, beside = TRUE)
legend("topleft", legend = c("modèle", "EDA"), fill = c("Black", "grey"))

x11()
par(mar = c(12.5,5.5,1,.5), las = 2, mgp = c(4,1,0))
barplot(t(as.matrix(resultat[, c("Ft.civelle", "Ht.barrage", "Ft.peche.jaune", "Ft.peche.argentee")])), names.arg = donnees$uga, las = 2, col = c("blue", "green", "orange", "gray"), ylim = c(0, 5), ylab = "Mortalité cumulée", cex.lab = 2, cex.axis = 2, cex = 1.5)
#abline(h = sum(calcul.mortalite.naturelle()))
abline(h=0.92, lwd = 3)
legend("topright", legend = c("pêche argentée", "pêche jaune", "obstacle montaison", "pêche civelle"), fill = c("gray", "orange", "green", "blue"), bty = "n", ncol = 1, cex =2)
savePlot("biomasse/images/decomposition_mortalite.png", type = "png")


write.table(resultat, file = "biomasse/resultat_UGA.txt", sep = "\t")

############

baranov_france = function(Zt, N, C, M)
{
	baranov = calcul.baranov(N, Zt[1], Zt[2])
	reponse = (baranov["capture"] - C)^2 + (baranov["mortalite_naturelle"] - M)^2 
	return(reponse)
}

dynamique_france = function(recrutement_total = sum(resultat$recrutement), capture = colSums(donnees[, c("peche.civelle", "peche.jaune", "peche.argentee")]), barrage = sum(resultat$N.barrage), mortalite_naturelle = data.frame(civelle = sum(resultat$M.civelle), anguillette = sum(resultat$M.anguillette), jaune = sum(resultat$M.jaune)))
{
	# cacul de Ft.civelle
	baranov_out = gosolnp(fun = function(x) baranov_france(x, recrutement_total, capture["peche.civelle"]/poids_civelle_t, mortalite_naturelle$civelle), LB = c(0, 0), UB = c(5,5), control = list(trace = 0)) 
	Ft.civelle = baranov_out$pars[1]
	Mt.civelle = baranov_out$pars[2]
	
	# calcul de N.post.civelle
	N.post.civelle = round(calcul.baranov(recrutement_total, Ft.civelle, Mt.civelle)["N_final"])
	
	Ft.civelle = round(Ft.civelle, 2)
	Mt.civelle = round(Mt.civelle, 2)
	
	# stade anguillette
	N.pre.barrage = round(N.post.civelle * exp(- calcul.mortalite.naturelle()[2]))
	baranov_out = gosolnp(fun = function(x) baranov_france(x, N.pre.barrage, barrage, mortalite_naturelle$anguillette), LB = c(0, 0), UB = c(5,5), control = list(trace = 0)) 
	Ht.barrage = baranov_out$pars[1]
	Mt.anguillette = baranov_out$pars[2]
	N.post.barrage = round(calcul.baranov(N.pre.barrage, Ht.barrage, Mt.anguillette)["N_final"])
	
	# stade jaune
	reponse = gosolnp(fun = function(x) baranov_france(x, N = N.post.barrage, capture["peche.jaune"], mortalite_naturelle$jaune), LB = c(0, 0), UB = c(5,5), control = list(trace = 0))
	Ft.peche.jaune = round(reponse$pars[1],2)
	Mt.jaune = round(reponse$pars[2], 2)
	N.post.peche.jaune = round(calcul.baranov(N.post.barrage, Ft.peche.jaune, Mt.jaune)[3])

	#argentee
	N.pre.argentee = N.pre.argentee = N.post.peche.jaune
	N.post.argentee = round(N.pre.argentee - capture["peche.argentee"])
	Ft.peche.argentee = round(-log(N.post.argentee / N.pre.argentee), 2)
	
#	reponse = data.frame(recrutement_total, Ft.civelle, N.post.civelle, N.pre.barrage, Ht.barrage, Ft.peche.jaune, N.post.peche.jaune, N.pre.argentee, Ft.peche.argentee, N.post.argentee)
	reponse = data.frame(recrutement_total, Ft.civelle, Mt.civelle, N.post.civelle, N.pre.barrage, Ht.barrage = round(Ht.barrage, 2), Mt.anguillette = round(Mt.anguillette,2), N.post.barrage, Ft.peche.jaune, Mt.jaune, N.post.peche.jaune, N.pre.argentee, Ft.peche.argentee, N.post.argentee)
	return(reponse)
}

(france = dynamique_france())

write.table(france, file = "biomasse/resultat_france.txt", sep = "\t")

colSums(resultat[,-1])[-13] - france
france$N.pre.argentee / sum(donnees$Npot.EDA)
france$recrutement_total/sum(resultat$recrutement)

##### prec diag
bbest = round(resultat$recrutement * exp(- sum(calcul.mortalite.naturelle())))
bbest_france = round(france$recrutement * exp(- (france$Mt.civelle + france$Mt.anguillette + france$Mt.jaune + calcul.mortalite.naturelle()[2])))

recrutement.pristine = donnees$recrutement.pristine * coef_recrutement
recrutement.pristine[7] = recrutement.pristine[2] * proportion_meuse
recrutement.pristine[8] = recrutement.pristine[2] * proportion_rhin
b0 = round(recrutement.pristine/poids_civelle_t * exp(- sum(calcul.mortalite.naturelle())))
b0_france = round(sum(recrutement.pristine)/poids_civelle_t * exp(- (france$Mt.civelle + calcul.mortalite.naturelle()[2] + france$Mt.anguillette + france$Mt.jaune)))

precodata = data.frame(emuname = c(as.character(resultat$uga), "TOTAL"), bcurrent = c(resultat$N.post.argentee, france$N.post.argentee), bbest = c(bbest, bbest_france), b0 = c(b0, b0_france), stocked = NA, sumf = c(rowSums(resultat[, c("Ft.civelle", "Ft.peche.jaune", "Ft.peche.argentee")]), sum(france[, c("Ft.civelle", "Ft.peche.jaune", "Ft.peche.argentee")])), sumh = c(resultat$Ht.barrage, france$Ht.barrage), suma = c(rowSums(resultat[, c("Ft.civelle", "Ht.barrage", "Ft.peche.jaune", "Ft.peche.argentee")]), sum(france[, c("Ft.civelle", "Ht.barrage", "Ft.peche.jaune", "Ft.peche.argentee")])))

write.table(precodata, file = "biomasse/precodata.txt", sep = "\t")

round(precodata$bbest / precodata$b0 * 100)
round(precodata$bcurrent / precodata$b0 * 100,1)

precodata[11, "bbest"] = max(precodata[1:10, "bbest"])
precodata$bbest = precodata$bbest / 1E6

# calcul des taux d'exploitation
taux_exploitation = data.frame(resultat$uga, civelle = NA, barrage = NA, jaune = NA, argentee = NA)
taux_exploitation$civelle = donnees$peche.civelle/poids_civelle_t / resultat$recrutement
taux_exploitation$barrage = resultat$N.barrage / resultat$N.pre.barrage
taux_exploitation$jaune = donnees$peche.jaune / resultat$N.post.barrage
taux_exploitation$argentee = donnees$peche.argentee / resultat$N.pre.argentee

reduction.peche.civelle = 1-0.728
reduction.peche.jaune = 1
reduction.peche.argentee = 1
reduction.barrage = 1

taux_exploitation_reduit = taux_exploitation
taux_exploitation_reduit$civelle = taux_exploitation$civelle * reduction.peche.civelle
taux_exploitation_reduit$jaune = taux_exploitation$jaune * reduction.peche.jaune
taux_exploitation_reduit$argentee = taux_exploitation$argentee * reduction.peche.argentee
taux_exploitation_reduit$barrage = taux_exploitation$barrage * reduction.barrage

resultat_reduit = data.frame(uga = donnees$uga, dynamique(parametre, taux_exploitation = taux_exploitation_reduit), Npot.EDA = round(donnees$Npot.EDA))

suma_reduit = round(rowSums(resultat_reduit[, c("Ft.civelle", "Ht.barrage", "Ft.peche.jaune", "Ft.peche.argentee")]), 2)
bcurrent_reduit = resultat_reduit$N.post.argentee

capture_reduit = c(peche.civelle = sum(resultat_reduit$recrutement - resultat_reduit$M.civelle - resultat_reduit$N.post.civelle)* poids_civelle_t, peche.jaune = sum(resultat_reduit$N.post.barrage - resultat_reduit$N.post.peche.jaune - resultat_reduit$M.jaune), peche.argentee = sum(resultat_reduit$N.pre.argentee - resultat_reduit$N.post.argentee))
barrage_reduit = sum(resultat_reduit$N.barrage)


(france_reduit = dynamique_france(capture = round(capture_reduit), barrage = barrage_reduit, mortalite_naturelle = data.frame(civelle = sum(resultat_reduit$M.civelle), anguillette = sum(resultat_reduit$M.anguillette), jaune = sum(resultat_reduit$M.jaune))))

colSums(resultat_reduit[,-1])[-13] / france_reduit

suma_reduit_france =  round(sum(france_reduit[, c("Ft.civelle", "Ht.barrage", "Ft.peche.jaune", "Ft.peche.argentee")]), 2)
bcurrent_reduit_france = france_reduit$N.post.argentee


precodata_reduit = data.frame(emuname = c(as.character(resultat$uga), "TOTAL"), bcurrent = c(bcurrent_reduit, bcurrent_reduit_france), bbest = c(bbest, bbest_france), b0 = c(b0, b0_france), stocked = NA, sumf = c(round(resultat_reduit$Ft.civelle + resultat_reduit$Ft.peche.jaune + resultat_reduit$Ft.peche.argentee, 2),  round(france_reduit$Ft.civelle + france_reduit$Ft.peche.jaune + france_reduit$Ft.peche.argentee, 2)), sumh = c(resultat_reduit$Ht.barrage, france_reduit$Ht.barrage), suma = c(suma_reduit, suma_reduit_france))

precodata_reduit[11, "bbest"] = max(precodata_reduit[1:10, "bbest"])
precodata_reduit$bbest = precodata_reduit$bbest / 1E6

write.table(precodata_reduit, file = "biomasse/precodata1.txt", sep = "\t")

source("biomasse/precodiagram esti.R")

x11()
p1 = trace_precodiag(precodata, language = "fr" , titre = "Diagramme de précaution pour la France (2007-2012)")
p2 = trace_precodiag(precodata_reduit, language = "fr" , titre = paste("Diagramme de précaution pour la France (2007-2012)\nmortalité réduite (", paste("-", 100 - round(c(reduction.peche.civelle, reduction.peche.jaune, reduction.peche.argentee, reduction.barrage)*100), "%", collapse = ",", sep = ""), ")", sep = ""))
grid.arrange(p1, p2, ncol = 2)
savePlot("biomasse/images/prec_diag_projection1.png", type = "png")


par(mar = c(12.5,5.5,1,.5), las = 2, mgp = c(4,1,0))
barplot(t(as.matrix(resultat_reduit[, c("Ft.civelle", "Ht.barrage", "Ft.peche.jaune", "Ft.peche.argentee")])), names.arg = donnees$uga, las = 2, col = c("blue", "green", "orange", "gray"), ylim = c(0, 5), ylab = "Mortalité cumulée", cex.lab = 2, cex.axis = 2, cex = 1.5)
#abline(h = sum(calcul.mortalite.naturelle()))
abline(h=0.92, lwd = 3)
legend("topright", legend = c("pêche argentée", "pêche jaune", "obstacle montaison", "pêche civelle"), fill = c("gray", "orange", "green", "blue"), bty = "n", ncol = 1, cex =2)
savePlot("biomasse/images/decomposition_mortalite_projection2.png", type = "png")
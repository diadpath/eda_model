# 
# 
# Author: lbeaulaton
###############################################################################

require("Rsolnp")
setwd("C:/Users/cedric.briand/Documents/workspace/EDA/sweave")
# donnees
donnees = read.csv2("donnees.csv", dec = ".")

# parametres
survie.initiale = 0.20
M = 0.1386

age = c(0,3,6,12)
duree = c(0.25, NA, NA, 0.25)

poids_civelle_t = 1E-6/3 

# 1 - Adour = 1.077931
# 3 - Bretagne = 0.1757772
# 5 - Garonne = 0.4970952
# 6 - Loire = 0.6484216
# 4 - Corse = 0.08664453
# 9 - Rhone = 0.30062250
# 2 - Artois = 0.2106505 
# 10 - Seine = 0.9855943
# 7 - Meuse = 0.02002657
# 8 - Rhin = 0.04502345

# avec survie 20%
# 1 - Adour = 0.8871545
# 2 - Artois = 0.6557008
# 3 - Bretagne = 0.1385573
# 4 - Corse = 0.03904389
# 5 - Garonne = 0.3941842
# 6 - Loire = 0.532499
# 7 - Meuse = 0.02000074 --> 0.011
# 8 - Rhin = 0.03323311
# 9 - Rhone = 0.2029075
# 10 - Seine = 0.6813273

#proportion_artois = 0.2106505  # pour séparer seine_artois
#proportion_corse = 0.08664453 # pour séparer rhone_corse
proportion_meuse = 0.011 # proportion d'Artois
proportion_rhin = 0.03323311 # proportion d'Artois
#coefficient multiplicateur GEREM
correction_adour = 0.8871545
correction_artois = 0.6557008
correction_bretagne = 0.1385573
correction_corse = 0.03904389
correction_garonne = 0.3941842
correction_loire = 0.532499
correction_rhone = 0.2029075
correction_seine = 0.6813273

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
	return(Ft/(Ft+Mt) * N * exp(-(Ft+Mt)))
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

a_optimiser_jaune = function(A.jaune, N1, barrage, Mt, C)
{
	Ft = A.jaune[1]
	Hbarrage = A.jaune[2]
	(calcul.baranov(N1, Ft, Mt+Hbarrage)[1] - C)^2 + (calcul.baranov(N1, Hbarrage, Mt+Ft)[1] - barrage)^2
}


#######
dynamique = function(parametre = c(coef_recrutement, survie.initiale))
{
	p_coef_recrutement = parametre[1:10]
	#p_coef_recrutement = coef_recrutement
	recrutement = donnees$recrutement / poids_civelle_t
	recrutement = recrutement * p_coef_recrutement
#	recrutement[1] = recrutement[1] * p_coef_recrutement[1]
#	recrutement[3] = recrutement[3] * p_coef_recrutement[3]
#	recrutement[5] = recrutement[5] * p_coef_recrutement[5]
#	recrutement[6] = recrutement[6] * p_coef_recrutement[6]
#	recrutement[9] = recrutement[9] * p_coef_recrutement[9]
#	recrutement[10] = recrutement[10] * p_coef_recrutement[10]
#	
#	recrutement[2] = recrutement[10] * p_coef_recrutement[2]
#	recrutement[10] =  recrutement[10] -  recrutement[2]
#	recrutement[4] =  recrutement[9] * p_coef_recrutement[4]
#	recrutement[9] =  recrutement[9] - recrutement[4]
	recrutement[7] =  recrutement[2] * p_coef_recrutement[7]
	recrutement[8] =  recrutement[2] * p_coef_recrutement[8]
	
	# cacul de Ft.civelle
	Ft.civelle = numeric(10)
	for(n_cas in 1:10)
		Ft.civelle[n_cas] = optim(1, function(x) a_optimiser_civelle(x, recrutement[n_cas], calcul.mortalite.naturelle(p_survie.initiale = parametre[11])[1], donnees$peche.civelle[n_cas]/poids_civelle_t), method = "BFGS")$par
	
	# calcul de N.post.civelle
	N.post.civelle = numeric(10)
	for(n_cas in 1:10)
		N.post.civelle[n_cas] = round(calcul.baranov(recrutement[n_cas], Ft.civelle[n_cas], calcul.mortalite.naturelle(p_survie.initiale = parametre[11])[1])[3])
	
	Ft.civelle = round(Ft.civelle, 2)
	#
	N.pre.barrage = round(N.post.civelle * exp(- calcul.mortalite.naturelle()[2]))
	
	# cacul de F et H jaune
	Ft.peche.jaune = numeric(10)
	Ht.barrage = numeric(10)
	N.post.peche.jaune = numeric(10)
	for(n_cas in 1:10)
	{
#		reponse = gosolnp(fun = function(x) a_optimiser_jaune(x, N1 = N.pre.barrage[n_cas], N2 = (donnees$barrage + donnees$Npot.EDA)[n_cas], Mt = calcul.mortalite.naturelle()[3], C = donnees$peche.jaune[n_cas]), LB = rep(0, 2), UB = c(3,3), control = list(trace = 6))
		reponse = solnp(pars = c(0.2, 0.2), fun = function(x) a_optimiser_jaune(x, N1 = N.pre.barrage[n_cas], barrage = donnees$barrage[n_cas], Mt = calcul.mortalite.naturelle()[3], C = donnees$peche.jaune[n_cas]), LB = rep(0, 2), UB = c(3,3), control = list(trace = 0))
		Ft.peche.jaune[n_cas] = round(reponse$pars[1],2)
		Ht.barrage[n_cas] = round(reponse$pars[2], 2)
		N.post.peche.jaune[n_cas] = round(calcul.baranov(N.pre.barrage[n_cas], Ft.peche.jaune[n_cas] + Ht.barrage[n_cas], calcul.mortalite.naturelle()[3])[3])
	}
		
	
	
#	N.post.barrage = N.pre.barrage - donnees$barrage
#	Ht.barrage = round(-log(N.post.barrage / N.pre.barrage), 2)
#	N.pre.peche.jaune = round(N.post.barrage * exp(- calcul.mortalite.naturelle()[3]))
#	N.post.peche.jaune = N.pre.peche.jaune - donnees$peche.jaune #faire éventuellement un Baranov !
#	Ft.peche.jaune = round(-log(N.post.peche.jaune / N.pre.peche.jaune), 2)
	N.pre.argentee = round(N.post.peche.jaune * exp(- calcul.mortalite.naturelle()[4]))
	N.post.argentee = round(N.pre.argentee - donnees$peche.argentee)
	Ft.peche.argentee = round(-log(N.post.argentee / N.pre.argentee), 2)
	
	reponse = data.frame(recrutement, Ft.civelle, N.post.civelle, N.pre.barrage, Ht.barrage, Ft.peche.jaune, N.post.peche.jaune, N.pre.argentee, Ft.peche.argentee, N.post.argentee)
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

# avec survie 10%
# 1 - Adour = 1.077931
# 2 - Artois = 0.9667186
# 3 - Bretagne = 0.1757772
# 4 - Corse = 0.07807894
# 5 - Garonne = 0.4970952
# 6 - Loire = 0.6484216
# 7 - Meuse = 0.02002657
# 8 - Rhin = 0.04502345
# 9 - Rhone = 0.4057689
# 10 - Seine = 0.9855943




# avec survie 20%
# 1 - Adour = 0.8871545
# 2 - Artois = 0.6557008
# 3 - Bretagne = 0.1385573
# 4 - Corse = 0.03904389
# 5 - Garonne = 0.3941842
# 6 - Loire = 0.532499
# 7 - Meuse = 0.02000074
# 8 - Rhin = 0.03323311
# 9 - Rhone = 0.2029075
# 10 - Seine = 0.6813273


(sauv_optim_1 = solnp(pars = 0.04, fun = function(x) a_optimiser_dynamique(x, c(7)), LB = c(0.02), UB = c(3), control = list(trace = 6)))
(sauv_optim_1 = gosolnp(fun = function(x) a_optimiser_dynamique(x, c(10)), LB = c(0.02), UB = c(3), control = list(trace = 6)))


#####
sauv_optim = sauv_optim_1
param = sauv_optim$par
parametre = c(coef_recrutement, survie.initiale)
parametre[c(7)] = param
(resultat = data.frame(uga = donnees$uga, dynamique(parametre), Npot.EDA = round(donnees$Npot.EDA)))
round(resultat$N.pre.argentee / resultat$Npot.EDA,2)

barplot(rbind(resultat$N.pre.argentee, resultat$Npot.EDA), names.arg = donnees$uga, las = 2, beside = TRUE)

barplot(t(as.matrix(resultat[, c("Ft.civelle", "Ht.barrage", "Ft.peche.jaune", "Ft.peche.argentee")])), names.arg = donnees$uga, las = 2, col = c("blue", "green", "orange", "gray"), ylim = c(0, 5))
#abline(h = sum(calcul.mortalite.naturelle()))
abline(h=0.92)
legend("topright", legend = c("pêche argentée", "pêche jaune", "obstacle montaison", "pêche civelle"), fill = c("gray", "orange", "green", "blue"), bty = "n", ncol = 1)


############
dynamique_france = function()
{
	p_coef_recrutement = parametre[1:10]
	#p_coef_recrutement = coef_recrutement
	recrutement = donnees$recrutement / poids_civelle_t
	recrutement = recrutement * p_coef_recrutement
#	recrutement[1] = recrutement[1] * p_coef_recrutement[1]
#	recrutement[3] = recrutement[3] * p_coef_recrutement[3]
#	recrutement[5] = recrutement[5] * p_coef_recrutement[5]
#	recrutement[6] = recrutement[6] * p_coef_recrutement[6]
#	recrutement[9] = recrutement[9] * p_coef_recrutement[9]
#	recrutement[10] = recrutement[10] * p_coef_recrutement[10]
#	
#	recrutement[2] = recrutement[10] * p_coef_recrutement[2]
#	recrutement[10] =  recrutement[10] -  recrutement[2]
#	recrutement[4] =  recrutement[9] * p_coef_recrutement[4]
#	recrutement[9] =  recrutement[9] - recrutement[4]
	recrutement[7] =  recrutement[2] * p_coef_recrutement[7]
	recrutement[8] =  recrutement[2] * p_coef_recrutement[8]
	
	recrutement_total = sum(recrutement)
	
	# cacul de Ft.civelle
	Ft.civelle = optim(1, function(x) a_optimiser_civelle(x, recrutement_total, calcul.mortalite.naturelle()[1], sum(donnees$peche.civelle)/poids_civelle_t), method = "BFGS")$par
	
	# calcul de N.post.civelle
	N.post.civelle = round(calcul.baranov(recrutement_total, Ft.civelle, calcul.mortalite.naturelle()[1])[3])
	
	Ft.civelle = round(Ft.civelle, 2)
	#
	N.pre.barrage = round(N.post.civelle * exp(- calcul.mortalite.naturelle()[2]))
	
	# cacul de F et H jaune

	reponse = solnp(pars = c(0.2, 0.2), fun = function(x) a_optimiser_jaune(x, N1 = N.pre.barrage, barrage = sum(donnees$barrage), Mt = calcul.mortalite.naturelle()[3], C = sum(donnees$peche.jaune)), LB = rep(0, 2), UB = c(3,3), control = list(trace = 0))
	Ft.peche.jaune = round(reponse$pars[1],2)
	Ht.barrage = round(reponse$pars[2], 2)
	N.post.peche.jaune = round(calcul.baranov(N.pre.barrage, Ft.peche.jaune + Ht.barrage, calcul.mortalite.naturelle()[3])[3])

	
	
	
#	N.post.barrage = N.pre.barrage - donnees$barrage
#	Ht.barrage = round(-log(N.post.barrage / N.pre.barrage), 2)
#	N.pre.peche.jaune = round(N.post.barrage * exp(- calcul.mortalite.naturelle()[3]))
#	N.post.peche.jaune = N.pre.peche.jaune - donnees$peche.jaune #faire éventuellement un Baranov !
#	Ft.peche.jaune = round(-log(N.post.peche.jaune / N.pre.peche.jaune), 2)
	N.pre.argentee = round(N.post.peche.jaune * exp(- calcul.mortalite.naturelle()[4]))
	N.post.argentee = round(N.pre.argentee - sum(donnees$peche.argentee))
	Ft.peche.argentee = round(-log(N.post.argentee / N.pre.argentee), 2)
	
	reponse = data.frame(recrutement_total, Ft.civelle, N.post.civelle, N.pre.barrage, Ht.barrage, Ft.peche.jaune, N.post.peche.jaune, N.pre.argentee, Ft.peche.argentee, N.post.argentee)
	return(reponse)
}

france = dynamique_france()
sum(donnees$Npot.EDA)
sum(resultat$recrutement)
######
round(-log(donnees$Npot.EDA / (donnees$recrutement/poids_civelle_t)) - sum(calcul.mortalite.naturelle()), 2)
rowSums(resultat[, c("Ft.civelle", "Ht.barrage", "Ft.peche.jaune", "Ft.peche.argentee")])

round(resultat$N.post.argentee / round(donnees$recrutement/poids_civelle_t * exp(- sum(calcul.mortalite.naturelle()))) *100, 2)

round(resultat$N.post.argentee / round(donnees$recrutement.pristine/poids_civelle_t * exp(- sum(calcul.mortalite.naturelle()))) *100, 2)

sum(round(donnees$recrutement.pristine/poids_civelle_t * exp(- sum(calcul.mortalite.naturelle()))/1E6, 1), na.rm = T)


resultat$Ft.civelle + resultat$Ft.peche.jaune + resultat$Ft.peche.argentee + resultat$Ht.barrage
round(exp(-rowSums(resultat[, c("Ft.civelle", "Ht.barrage", "Ft.peche.jaune", "Ft.peche.argentee")])) * 100, 2)


##### prec diag
bbest = round(resultat$recrutement * exp(- sum(calcul.mortalite.naturelle())))
bbest_france = round(france$recrutement * exp(- sum(calcul.mortalite.naturelle())))

recrutement.pristine = donnees$recrutement.pristine * coef_recrutement
recrutement.pristine[7] = recrutement.pristine[2] * proportion_meuse
recrutement.pristine[8] = recrutement.pristine[2] * proportion_rhin
b0 = round(recrutement.pristine/poids_civelle_t * exp(- sum(calcul.mortalite.naturelle())))/4
b0_france = round(sum(recrutement.pristine)/poids_civelle_t * exp(- sum(calcul.mortalite.naturelle())))/4

precodata = data.frame(emuname = c(as.character(resultat$uga), "TOTAL"), bcurrent = c(resultat$N.post.argentee, france$N.post.argentee), bbest = c(bbest, bbest_france), b0 = c(b0, b0_france), stocked = NA, sumf = c(rowSums(resultat[, c("Ft.civelle", "Ft.peche.jaune", "Ft.peche.argentee")]), sum(france[, c("Ft.civelle", "Ft.peche.jaune", "Ft.peche.argentee")])), sumh = c(resultat$Ht.barrage, france$Ht.barrage), suma = c(rowSums(resultat[, c("Ft.civelle", "Ht.barrage", "Ft.peche.jaune", "Ft.peche.argentee")]), sum(france[, c("Ft.civelle", "Ht.barrage", "Ft.peche.jaune", "Ft.peche.argentee")])))

!!!! différence total france et dyna france
precodata[11, "bcurrent"] = sum(precodata$bcurrent[1:10])
precodata[11, "bbest"] = sum(precodata$bbest[1:10])
precodata[11, "b0"] = sum(precodata$b0[1:10])
precodata[11, "suma"] = round(-log(precodata$bcurrent[11] / (sum(donnees$recrutement)/poids_civelle_t)) - sum(calcul.mortalite.naturelle()), 2)

colSums(resultat[,-1])


reduction.peche.civelle = 0.22
reduction.peche.jaune = 0.4
reduction.peche.argentee = 0.4
reduction.barrage = 0.4

suma_reduit = round(resultat$Ft.civelle * reduction.peche.civelle + resultat$Ft.peche.jaune * reduction.peche.jaune + resultat$Ft.peche.argentee * reduction.peche.argentee + resultat$Ht.barrage * reduction.barrage, 2)
bcurrent_reduit = resultat$recrutement * exp(- suma_reduit - sum(calcul.mortalite.naturelle()))

suma_reduit_france = round(france$Ft.civelle * reduction.peche.civelle + france$Ft.peche.jaune * reduction.peche.jaune + france$Ft.peche.argentee * reduction.peche.argentee + france$Ht.barrage * reduction.barrage, 2)
bcurrent_reduit_france = france$recrutement * exp(- suma_reduit_france - sum(calcul.mortalite.naturelle()))



precodata_reduit = data.frame(emuname = c(as.character(resultat$uga), "TOTAL"), bcurrent = c(bcurrent_reduit, bcurrent_reduit_france), bbest = c(bbest, bbest_france), b0 = c(b0, b0_france), stocked = NA, sumf = c(round(resultat$Ft.civelle * reduction.peche.civelle + resultat$Ft.peche.jaune * reduction.peche.jaune + resultat$Ft.peche.argentee * reduction.peche.argentee, 2),  round(france$Ft.civelle * reduction.peche.civelle + france$Ft.peche.jaune * reduction.peche.jaune + france$Ft.peche.argentee * reduction.peche.argentee, 2)), sumh = c(resultat$Ht.barrage * reduction.barrage, france$Ht.barrage * reduction.barrage), suma = c(suma_reduit, suma_reduit_france))

x11()
p1 = trace_precodiag(precodata)
p2 = trace_precodiag(precodata_reduit)
grid.arrange(p1, p2, ncol = 2)
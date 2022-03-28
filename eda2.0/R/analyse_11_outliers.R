# Détection des outliers dans le jeu de données ERS
# 
# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Céline Jouanin
###############################################################################

library(outliers)

load(file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_md.Rdata"))
load(file=str_c(datawd,"/dataEDAccm/predictions/",secteur,"form_mpa.Rdata"))

var<-c("distance_sea","cs_nbdams","cs_height","relative_distance","up_area",
				"temp_mean","rain_mean","elev_mean","slope_mean","alt_gradie","p_art_11_13","p_arable_21",
				"p_pasture_23","p_hetagr_24","p_forest_31","p_natural_32_33","p_up_arable_21",
				"p_up_pasture_23","p_up_hetagr_24","p_up_forest_31","p_up_natural_32_33")
# manually check variables in the model
var<-c("distance_sea","p_mod_calc_surf","temp_mean","p_up_agricultural")
		

		
for(i in 1:length(var)){
x11()
boxplot(ers[,var[i]],ccm[,var[i]],main=paste(var[i]))
print(var[i])
print(ers[outlier(ers[,var[i]]),c("op_id","wso_id")])
print(grubbs.test(ers[,var[i]]))
}
graphics.off()


grubbs<-function (x, type = 10, opposite = FALSE, two.sided = FALSE) 
{
	if (sum(c(10, 11, 20) == type) == 0) 
		stop("Incorrect type")
	DNAME <- deparse(substitute(x))
	x <- sort(x[complete.cases(x)])
	n <- length(x)
	if (type == 11) {
		g <- (x[n] - x[1])/sd(x)
		u <- var(x[2:(n - 1)])/var(x) * (n - 3)/(n - 1)
		pval = 1 - pgrubbs(g, n, type = 11)
		method <- "Grubbs test for two opposite outliers"
		alt = paste(x[1], "and", x[n], "are outliers")
	}
	else if (type == 10) {
		if (xor(((x[n] - mean(x)) < (mean(x) - x[1])), opposite)) {
			alt = paste(x[1])
			o <- x[1]
			d <- x[2:n]
		}
		else {
			alt = paste(x[n])
			o <- x[n]
			d <- x[1:(n - 1)]
		}
		g <- abs(o - mean(x))/sd(x)
		u <- var(d)/var(x) * (n - 2)/(n - 1)
		pval <- 1 - pgrubbs(g, n, type = 10)
		method <- "Grubbs test for one outlier"
	}
	else {
		if (xor(((x[n] - mean(x)) < (mean(x) - x[1])), opposite)) {
			alt = paste("lowest values", x[1], ",", x[2], "are outliers")
			u <- var(x[3:n])/var(x) * (n - 3)/(n - 1)
		}
		else {
			alt = paste("highest values", x[n - 1], ",", x[n], 
					"are outliers")
			u <- var(x[1:(n - 2)])/var(x) * (n - 3)/(n - 1)
		}
		g <- NULL
		pval <- pgrubbs(u, n, type = 20)
		method <- "Grubbs test for two outliers"
	}
	if (two.sided) {
		pval <- 2 * pval
		if (pval > 1) 
			pval <- 2 - pval
	}
	RVAL <- list(statistic = c(G = g, U = u), alternative = alt, 
			p.value = pval, method = method, data.name = DNAME)
	class(RVAL) <- "htest"
	return(RVAL)
}
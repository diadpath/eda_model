#script de Laurent sur la coroissance
# 
# Author: lbeaulaton
###############################################################################

GR_individuel = function(n=1, mean = 30, sd =10)
{
	#pmax(rnorm(n, mean, sd), 5)
	rgamma(n, shape = mean^2/sd^2, scale = sd ^2 / mean)
}

nsimul = 10000

donnees = data.frame(n = 1:nsimul, GR = GR_individuel(nsimul), taille = NA, age = NA)
donnees$taille = pmax(100, rnorm(nsimul, mean = 450, sd = 140))
hist(donnees$taille)
hist(donnees$GR)

donnees$age = trunc(donnees$taille / donnees$GR)
hist(donnees$age)
quantile(donnees$age)

x11()
par(mar = c(4, 4, 0.5, 0.5))
plot(tapply(donnees$GR, donnees$age, mean), xlab = "age", ylab = "GR (mm/yr)")
savePlot("GR_simul.png", "png")

plot(tapply(donnees$taille, donnees$age, mean), ylim = c(0,1000), xlim = c(0,30), xlab = "age", ylab = "taille (mm)", las = 2, yaxs = "i", xaxs = "i", pch = 20)
points(tapply(donnees$age, cut(donnees$taille, breaks = seq(0,1500, 50)), mean), seq(0,1450, 50)+25, col = "red", pch = 20)
legend("topleft", legend = c("taille = f(age)", "age = f(taille)"), pch = 20, col =c("black", "red"))
savePlot("croissance_simul.png", "png")

#croissance moyenne
median((seq(0,1450, 50)+25) / tapply(donnees$age, cut(donnees$taille, breaks = seq(0,1500, 50)), mean), na.rm = TRUE)
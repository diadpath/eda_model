obj <- ls(all=TRUE)
obj <- obj[!obj%in%c("passworddistant","passwordlocal")]
getUsername <- function(){
	name <- Sys.info()[["user"]]
	return(name)
}
#memory.limit(size =4000)
if(getUsername() == 'cedric.briand'|getUsername() == 'mmateo') setwd("C:/workspace/EDA/")
rivernetwork <- "RIOS"
source("EDACCM/init.r")
#citation("sqldf")
#citation("RPostgreSQL")
#citation("RColorBrewer")
#citation("plyr")
#citation("ggplot2")
#citation("stargazer")
#citation("visreg")
#citation("mgcv")
#citation("PresenceAbsence")
graphics.off() 

#options(warn =  -1)
options(sqldf.RPostgreSQL.user = "postgres", 
		sqldf.RPostgreSQL.password = passwordlocal,
		sqldf.RPostgreSQL.dbname = "eda2.3",
		sqldf.RPostgreSQL.host = "localhost",#  1.100.1.6
		sqldf.RPostgreSQL.port = 5432)
#t <- tryCatch(sqldf("select gid from rht.rhtvs2 limit 1"),error =  function(e) e)
#is_simple_error <- function(x) inherits(x, "simpleError")
#if (is_simple_error(t)) stop("distant call using w3.eptb-vilaine.fr failed, check connection to the database")


#baseODBCccm[1] <- "eda2"
#baseODBC[1] <- "ouvragelb"
#baseODBCdbeel[1] <- "dbeel"
#baseODBCrht[1] <- "eda2rht"

# Attention il faut cr�er les r�pertoires
options(warn =  0)
#setwd("C:/workspace/EDA/report2.3")
#datawd <- "C:/workspace/EDAdata/"
ddatawd <- paste0(datawd,"/report2.3/data/")
imgwd <- "C:/workspace/EDAdata/report2.3/images/"
tablewd <- "C:/workspace/EDAdata/report2.3/table/"
modelwd <- "C:/workspace/EDAdata/report2.3/model/"
#edawd =  "C:/workspace/EDA/"

sanitizeLatexS <- function(str) {
	gsub('([#$%&~_\\^\\\\{}])', '\\\\\\\\\\1', str, perl = TRUE);
}
# la fonction sn utilise maintenant le package siunitx
# ajouter \usepackage{siunitx}
#\sisetup{
#round-mode = places, % nombre de décimales après la virgule
#round-precision = 3
#}%
# Dans le preambule
num <- function(x,round_precision =  NULL)
{
	if (is.null(round_precision)) {
		return(sprintf("\\num{%s}", x))
	} else {
		return(sprintf("\\num[round-precision=%s]{%s}",round_precision+1, x))
	}
}
wd <- getwd()
# choix de la version a charger
rapport <- "2020" #"2012" "2015" "2009" donn�es c�line 
sector <- "spain"
open_in_excel <- function(some_df){
	tFile <- paste("C:/temp/",gsub("\\\\","",tempfile(fileext =  paste0(substitute(some_df), ".csv"),tmpdir =  "")),sep =  "")
	write.table(some_df, tFile, row.names = F, sep = ";", quote = F)
	system(paste('open -a \"/ProgramData/Microsoft/Windows/Start Menu/Programs/Microsoft Office/Microsoft Excel 2010\"', tFile))
}
# vvv <- list()
# save(vvv, file=paste0(ddatawd,"vvv.Rdata"))

# colors for sudoang

############################
# PART1



load_library("mgcv")
load(file = paste(modelwd,"model_delta.RData",sep = "")) 
load(file = paste(modelwd,"model_gamma.RData",sep = "")) 
#load(str_c(modelwd,"calibration_dataset_delta_gamma2020.Rdata"))

years <- 1985:2018
load(file=file.path(ddatawd,"rn_rna.Rdata")) #rn_rna, rn_rnag
# this chunk uses the dataset generated befor

stopifnot(nrow(rn_rna)==nrow(rn_rnag))

# this function generates bootstrap from ci of prediction
# ci is not possible currently with newdata not null in predictions from VGAM
# the calculation is run in two parts as we have to detach mgcv




load_library("mgcv")
load(file = paste(modelwd,"model_delta.RData",sep = "")) 
load(file = paste(modelwd,"model_gamma.RData",sep = "")) 
#load(str_c(modelwd,"calibration_dataset_delta_gamma2020.Rdata"))

years <- 1985:2018
load(file=file.path(ddatawd,"rn_rna.Rdata")) #rn_rna, rn_rnag
# this chunk uses the dataset generated befor

stopifnot(nrow(rn_rna)==nrow(rn_rnag))

# this function generates bootstrap from ci of prediction
# ci is not possible currently with newdata not null in predictions from VGAM
# the calculation is run in two parts as we have to detach mgcv


# TODO change number of iteration to 500
pred_boot <- function(years, datag= rn_rnag, datapa=rn_rna){
	modelyear <- array(0, dim=c(14, nrow(rn_rna), length(years)))
	# sex_ratio = nb_male / nb_female
	#nsilver= nmale+ nfemale = sex_ratio*nbfemale +nb_female= nb_female(sex_ratio+1)
	#nb_female = nsilver/(sex_ratio+1)
	#nb_male= nsilver - nb_female
	dimnames(modelyear)[[1]] <- c(
			"delta",
			"gamma", 
			"density",
			"density025",
			"density0975",
			"nyellow_r",
			"nyellow_o",
			"nyellow",
			"nsilver_r",
			"nsilver_o",
			"nsilver",
			"sex_ratio",  
			"byellow",
			"bsilver")
	dimnames(modelyear)[[3]]<-years
	for (i in 1:length(years)){
		cat(str_c(years[i],"\n"))
		datapa$year <- years[i]
		datag$year <- years[i]
		pred_pa <- predict(model_delta, datapa, type='link', se.fit=TRUE)
		pred_pa_boot <- model_delta$family$linkinv(mapply(function(m,s) rnorm(200,m,s),pred_pa$fit, pred_pa$se.fit))
		pred_g <- predict(model_gamma,  datag, type='link', se.fit=TRUE)
		pred_g_boot <- model_gamma$family$linkinv(mapply(function(m,s) rnorm(200,m,s),pred_g$fit, pred_g$se.fit))
		pred <- pred_pa_boot * pred_g_boot # dim(nrow(data),500)
		
		density <- colMeans(pred)
		modelyear["delta",,i] <-  colMeans(pred_pa_boot)
		modelyear["gamma",,i] <-  colMeans(pred_g_boot)	
		modelyear["density",,i] <- density
		modelyear["density025",,i] <- apply(pred,2,quantile,probs=0.025, na.rm=TRUE)	
		modelyear["density0975",,i] <- apply(pred, 2, quantile, probs=0.975,na.rm=TRUE)
		modelyear["nyellow_r",,i] <- density * datapa$wettedsurfacem2 * datapa$isnotdry  
		modelyear["nyellow_o",,i] <- density * datapa$wettedsurfaceotherm2  * datapa$isnotdry  
		modelyear["nyellow",,i] <- density * 
				rowSums(datapa[,c("wettedsurfacem2","wettedsurfaceotherm2")],na.rm=TRUE) * 
				datapa$isnotdry  
	}
	return(modelyear)
}
system.time(modelyear <- pred_boot(years)) # 3.8h
# 3h47 second run
save(modelyear, file= str_c(ddatawd, "modelyear1_21.Rdata"))


####################
# PART 2
###################



years <- 1985:2018
detach(package:mgcv)
load(file= str_c(ddatawd, "modelyear1_21.Rdata"))
load(file=file.path(ddatawd,"rn_rna_mu.Rdata")) # rn_rna_mu
load(file=file.path(modelwd,"best_model_multinom.Rdata")) 
load(file=file.path(modelwd,"silver_mod_size.Rdata"))
load(file=str_c(ddatawd, "rn_rna_predict.Rdata"))
load(file = str_c(ddatawd, "table_weight_yellow.Rdata"))
load(file = str_c(ddatawd, "table_weight_silver.Rdata"))
#load(file= str_c(ddatawd, "modelyear.Rdata"))
# limit the columns from rn_rna
rn_rna <- rn_rna_predict[, c("idsegment", 
				"country",
				"distanceseakm.",
				"dist_from_gibraltar_km",								
				"altitudem",
				"strahler",
				"wettedsurfacem2",
				"wettedsurfaceotherm2",
				"isnotdry",
				"density")]
rn_rna <- rn_rna %>% mutate(
		wettedsurfacem2 = coalesce(wettedsurfacem2, 0),
		wettedsurfaceotherm2 = coalesce(wettedsurfaceotherm2, 0)
)
rn_rna<- rn_rna%>%rename("pdeltagamma"="density")




rm(rn_rnag,rn_rna_predict)
rm(vvv)			
gc()

pred_multinom <- function(years, rn_rna_mu, rn_rna, modelyear){	
	for (i in 1:dim(modelyear)[[3]]){
		cat(years[i])
		# first predict size structure, this changes depending on the year
		rn_rna_mu$pdeltagamma <- as.numeric(modelyear["density",,i])
		rn_rna_mu$pdeltagamma <- Hmisc::impute(rn_rna_mu$pdeltagamma)
		rn_rna_mu$year <- years[i]
		# rn_rna_mu must be exactly the same as prediction so the joining with country is done later
		pmu =predict.vgam(best_model_multinom, newdata = rn_rna_mu, type = "response") # no se fit
		colnames(pmu) <- paste0("pmu_", colnames(pmu)) # one column for each class size
		pmu <- as.data.frame(pmu)
		rn_rna_mu2 <- cbind(rn_rna_mu[,c("idsegment", "pdeltagamma"),drop=FALSE], pmu)
		rn_rna_mu2 <- rn_rna_mu2 %>% 
				rename(
						pmu_1 =  "pmu_1 - <150",
						pmu_2 =  "pmu_2 - [150-300[",
						pmu_3 =  "pmu_3 - [300-450[",
						pmu_4 =  "pmu_4 - [450-600[",
						pmu_5 =  "pmu_5 - [600-750[",
						pmu_6  =  "pmu_6 - >=750") 		
		
		rn_rna_mu2 <- inner_join(rn_rna[, c("idsegment",
								"country", 
								"wettedsurfacem2",
								"wettedsurfaceotherm2",
								"isnotdry")],
				rn_rna_mu2 , by= "idsegment")
		rn_rna_mu2 <- mutate(rn_rna_mu2, country= recode(country, "SP"="SPPT", "PT"="SPPT"))
		rn_rna_mu2 <- inner_join(rn_rna_mu2, table_weight_yellow, by = "country")
		
		modelyear["byellow",,i] <-
				rn_rna_mu2 %>% mutate(
						byellow1r = pdeltagamma * pmu_1 * w1 * wettedsurfacem2 * isnotdry,
						byellow2r = pdeltagamma * pmu_2 * w2 * wettedsurfacem2 * isnotdry,
						byellow3r = pdeltagamma * pmu_3 * w3 * wettedsurfacem2 * isnotdry,
						byellow4r = pdeltagamma * pmu_4 * w4 * wettedsurfacem2 * isnotdry,
						byellow5r = pdeltagamma * pmu_5 * w5 * wettedsurfacem2 * isnotdry,
						byellow6r = pdeltagamma * pmu_6 * w6 * wettedsurfacem2 * isnotdry,
						byellow1w = pdeltagamma * pmu_1 * w1 * wettedsurfaceotherm2 * isnotdry,
						byellow2w = pdeltagamma * pmu_2 * w2 * wettedsurfaceotherm2 * isnotdry,
						byellow3w = pdeltagamma * pmu_3 * w3 * wettedsurfaceotherm2 * isnotdry,
						byellow4w = pdeltagamma * pmu_4 * w4 * wettedsurfaceotherm2 * isnotdry,
						byellow5w = pdeltagamma * pmu_5 * w5 * wettedsurfaceotherm2 * isnotdry,
						byellow6w = pdeltagamma * pmu_6 * w6 * wettedsurfaceotherm2 * isnotdry,
						byellowr = byellow1r + byellow2r + byellow3r + byellow4r + byellow5r + byellow6r,
						byelloww = byellow1w + byellow2w + byellow3w + byellow4w + byellow5w + byellow6w,
						byellow = byellowr + byelloww) %>% pull(byellow)
		
		
		
		# second predict the silver (also depends on pdeltagamma)
		# note we don't need pmu_1
		rn_rna_silver <- left_join(rn_rna[,
						c("idsegment", 
								"country", 
								"wettedsurfacem2", 
								"wettedsurfaceotherm2", 
								"isnotdry",
								"distanceseakm.",
								"dist_from_gibraltar_km",								
								"altitudem",
								"strahler"
						)], rn_rna_mu2[,
						c("idsegment", 
								"pdeltagamma", 
								"pmu_2", "pmu_3", "pmu_4", "pmu_5", "pmu_6")		
				], by="idsegment")
		rn_rna_silver$month2 <-"9"
		# this will be merged back later
		rn_rna_silver <- rn_rna_silver[complete.cases(rn_rna_silver), ]
		rn_rna_silver$altitudem. <- pmin(rn_rna_silver$altitudem, 400)
# now predictions are in different columns, pass it to long format
# rn_rna_silver_l => rn_rna_silver_long
		rn_rna_silver_l <- pivot_longer(rn_rna_silver, 
				cols = starts_with("pmu_"),
				names_to = "size",
				values_to = "pmu") # predictions multinom
		
		
# the columns were starting with "pmu" which was handy to select columns in the pivot function
# but in the silver mod the names are different
		rn_rna_silver_l <- 	rn_rna_silver_l %>%	
				mutate(size = recode(size,
								pmu_2 = "2 - [150-300[",
								pmu_3 = "3 - [300-450[",
								pmu_4 = "4 - [450-600[",
								pmu_5 = "5 - [600-750[",
								pmu_6 = "6 - >=750")) 	 
		
# prediction for a given size class of the percentage of silver male, immature,
# or silver females given the attributes of the idsegment
# the final proportion is sum_tau(p_mu*p_silv) (p_silv is pf (female) or pm (male)
# e.g perc male might be something like 20 % in each size classe
# 0.2 *0.1 + 0.2 *0.1 + 0.2 *0 + 0.2*0 + 0.2*0=20 %
# the sum is done  by idsegment
		pr <- predict(silver_mod_size, newdata=rn_rna_silver_l, type= "response")
		rn_rna_silver_l$pf <- pr[,"female"] 
		rn_rna_silver_l$pm <- pr[,"male"]
# the third column "yellow" is not used
		
# regrouping by idsegment and summing over size classes to get female and male percentage
		rn_rna_silver_sexe <-
				rn_rna_silver_l %>%
				select("idsegment","pf", "pm", "pmu") %>% 
				mutate("pf.pmu" = pf * pmu, "pm.pmu" = pm * pmu) %>%
				group_by(idsegment) %>%			
				summarize(perc_male = sum(pm.pmu), perc_female = sum(pf.pmu), .groups="drop")
		rn_rna_silver_sexe$psilver <- rowSums(rn_rna_silver_sexe[,c(2,3)])
		
# now details per size class
		
		rn_rna_silver_sexe_detail <-				
				rn_rna_silver_l %>%
				select("idsegment", "pf", "pm", "pmu","size") %>% 
				mutate(size= recode(size,
								"2 - [150-300[" = "2" ,
								"3 - [300-450[" = "3" ,
								"4 - [450-600[" = "4",
								"5 - [600-750[" = "5",
								"6 - >=750"= "6")) %>%
				mutate("pf.pmu"=pf * pmu,"pm.pmu"=pm * pmu) %>%
				pivot_wider(id_cols="idsegment", names_from="size", 
						values_from=c("pf.pmu","pm.pmu"), 
						names_prefix ="",
						names_sep ="") 
		
		# males in one class over 450, all other classes dropped
		rn_rna_silver_sexe_detail$pm.pmu4 = 
				rn_rna_silver_sexe_detail$pm.pmu4 +
				rn_rna_silver_sexe_detail$pm.pmu5 +
				rn_rna_silver_sexe_detail$pm.pmu6
		rn_rna_silver_sexe_detail <- rn_rna_silver_sexe_detail[,
				-match(c("pm.pmu5","pm.pmu6"),colnames(rn_rna_silver_sexe_detail))]
		
		# females in in class pmu_3 is the sum of female2 and female3 and female2 is dropped
		rn_rna_silver_sexe_detail$pf.pmu3 = 
				rn_rna_silver_sexe_detail$pf.pmu3 +
				rn_rna_silver_sexe_detail$pf.pmu2 
		rn_rna_silver_sexe_detail <- rn_rna_silver_sexe_detail[,
				-match("pf.pmu2",colnames(rn_rna_silver_sexe_detail))]
		
		# join rn_rna to get back country (for weights), and stuff to calculate numbers
		rn_rna_silver_sexe_detail <- 
				inner_join(rn_rna[,c("idsegment",
										"pdeltagamma",
										"country", 
										"wettedsurfacem2", 
										"wettedsurfaceotherm2", 
										"isnotdry"
								)],rn_rna_silver_sexe_detail, by= "idsegment")
		# join weights
		rn_rna_silver_sexe_detail <- left_join(rn_rna_silver_sexe_detail,
				table_weight_silver,
				by="country")
		# final calculations	
		rn_rna_silver_sexe_detail <-
				rn_rna_silver_sexe_detail %>%			
				mutate(
						"nmaler2" = pdeltagamma * pm.pmu2 * wettedsurfacem2 * isnotdry,
						"nmalew2" = pdeltagamma * pm.pmu2 * wettedsurfaceotherm2 * isnotdry,
						"bmaler2" = nmaler2 * w2_male,
						"bmalew2" = nmalew2 * w2_male,
						
						"nmaler3" = pdeltagamma * pm.pmu3 * wettedsurfacem2 * isnotdry,
						"nmalew3" = pdeltagamma * pm.pmu3 * wettedsurfaceotherm2 * isnotdry,
						"bmaler3" = nmaler3 * w3_male,
						"bmalew3" = nmalew3 * w3_male,
						
						"nmaler4" = pdeltagamma * pm.pmu4 * wettedsurfacem2 * isnotdry,
						"nmalew4" = pdeltagamma * pm.pmu4 * wettedsurfaceotherm2 * isnotdry,
						"bmaler4" = nmaler4 * w4_male,
						"bmalew4" = nmalew4 * w4_male,
						
						"nfemaler3" = pdeltagamma * pf.pmu3 * wettedsurfacem2 * isnotdry,
						"nfemalew3" = pdeltagamma * pf.pmu3 * wettedsurfaceotherm2 * isnotdry,
						"bfemaler3" = nfemaler3 * w3_male, # NO VALUE
						"bfemalew3" = nfemalew3 * w3_male,   # NO VALUE
						
						"nfemaler4" = pdeltagamma * pf.pmu4 * wettedsurfacem2 * isnotdry,
						"nfemalew4" = pdeltagamma * pf.pmu4 * wettedsurfaceotherm2 * isnotdry,
						"bfemaler4" = nfemaler4 * w4_female,
						"bfemalew4" = nfemalew4 * w4_female,
						
						"nfemaler5" = pdeltagamma * pf.pmu5 * wettedsurfacem2 * isnotdry,
						"nfemalew5" = pdeltagamma * pf.pmu5 * wettedsurfaceotherm2 * isnotdry,
						"bfemaler5" = nfemaler5 * w5_female,
						"bfemalew5" = nfemalew5 * w5_female,
						
						"nfemaler6" = pdeltagamma * pf.pmu6 * wettedsurfacem2 * isnotdry,
						"nfemalew6" = pdeltagamma * pf.pmu6 * wettedsurfaceotherm2 * isnotdry,
						"bfemaler6" = nfemaler6 * w6_female,
						"bfemalew6" = nfemalew6 * w6_female,
						
						"nmaler"= nmaler2+nmaler3+nmaler4,
						"nmalew"= nmalew2+nmalew3+nmalew4,
						"nfemaler"= nfemaler3+nfemaler4+nfemaler5+nfemaler6,
						"nfemalew"= nfemalew3+nfemalew4+nfemalew5+nfemalew6,
						
						"bmaler"= bmaler2+bmaler3+bmaler4,
						"bmalew"= bmalew2+bmalew3+bmalew4,
						"bfemaler"= bfemaler3+bfemaler4+bfemaler5+bfemaler6,
						"bfemalew"= bfemalew3+bfemalew4+bfemalew5+bfemalew6,
						
						"bmale" = bmaler + bmalew,
						"bfemale" = bfemaler + bfemalew,
						"nmale" = nmaler + nmalew,
						"nfemale" = nfemaler + nfemalew,
						
						"nsilver_r"= nmaler + nfemaler,
						"bsilver_r"= bmaler + bfemaler,
						"nsilver_o"= nmalew + nfemalew,
						"bsilver_o"= bmalew + bfemalew,
						
						"nsilver" = nsilver_r + nsilver_o,
						"bsilver" = bsilver_r + bsilver_o)	
		
		
		# columns after join are in the order of rn_rna
		rn_rna_predict <- left_join(
				left_join(
						rn_rna[,"idsegment",drop=FALSE],
						rn_rna_silver_sexe_detail,
						by = "idsegment"),
				rn_rna_silver_sexe,
				by = "idsegment"
		)
#		stopifnot(all.equal(head(rn_rna_predict$pdeltagamma * 
#						rn_rna_predict$psilver * 
#						coalesce(rn_rna_predict$wettedsurfacem2, 0) *
#						rn_rna_predict$isnotdry  ) ,
#		head(rn_rna_predict$nr)
#		))
		modelyear["nsilver_r",,i] <- rn_rna_predict$nsilver_r				
		modelyear["nsilver_o",,i] <- rn_rna_predict$nsilver_o
		modelyear["nsilver",,i] <-  rn_rna_predict$nsilver
		modelyear["sex_ratio",,i] <- rn_rna_predict$nmale/rn_rna_predict$nfemale
		modelyear["bsilver",,i] <-  rn_rna_predict$bsilver
		
		gc()
	}
	return(modelyear)
}
system.time(modelyear <- pred_multinom(years, rn_rna_mu, rn_rna, modelyear))/60

save(modelyear, file= str_c(ddatawd, "modelyear22.Rdata"))
load(file= str_c(ddatawd, "modelyear22.Rdata"))

# ATTENTION perc_female is female / yellow + male + female 
nnn <- match("2015",dimnames(modelyear)[3][[1]])

nsilver<- colSums(modelyear["nsilver",,], na.rm=TRUE)/10^6
plot(dimnames(modelyear)[3][[1]], nsilver )




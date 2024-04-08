# réécriture des estimations par Hilaire
# garde les esimations des nombres et des biomasses par classe de taille
invisible(utils::memory.limit(64000))
ddatawd=modelwd="~/Documents/Bordeaux/migrateurs/theseMathilde/OneDrive_1_23-02-2024/"


load_library("mgcv")
load_library("VGAM")
load_library("dplyr")
load_library("stringr")
load_library("tidyr")


load(file = paste(modelwd,"model_delta.RData",sep = "")) 
load(file = paste(modelwd,"model_gamma.RData",sep = "")) 
#load(str_c(modelwd,"calibration_dataset_delta_gamma2020.Rdata"))

years <- 1985:2018
load(file=file.path(ddatawd,"rn_rna.Rdata")) #rn_rna, rn_rnag
# this chunk uses the dataset generated befor

stopifnot(nrow(rn_rna)==nrow(rn_rnag))


# THIS WONT BE NECESSARY UNLESS YOU CHANGE THE COEFFICIENTS
# THE COEFFICIENTS ARE NOT IN FINAL RUN
load(file=file.path(ddatawd,"rn_rna_predict.Rdata"))
if ("coeffwettedsurfaceother" %in% colnames(rn_rna)) rn_rna<-select(rn_rna,-coeffwettedsurfaceother)
rn_rna_predictshort <- rn_rna_predict[,c("idsegment","coeffwettedsurfaceother")]
# this function generates bootstrap from ci of prediction
# ci is not possible currently with newdata not null in predictions from VGAM
# the calculation is run in two parts as we have to detach mgcv

rn_rna <- merge(rn_rna,rn_rna_predictshort) #ASK CEDRIC

pred_boot <- function(years, datag= rn_rnag, datapa=rn_rna){
  modelyear <- array(0, dim=c(25, nrow(rn_rna), length(years)))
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
    "bsilver",
    "nyellow_150",
    "nyellow_150300",
    "nyellow_300450",
    "nyellow_450600",
    "nyellow_600750",
    "nyellow_750",
    "nsilver_150300",
    "nsilver_300450",
    "nsilver_450600",
    "nsilver_600750",
    "nsilver_750")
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
    modelyear["nyellow_o",,i] <- density * datapa$wettedsurfaceotherm2  * 
      datapa$isnotdry  * datapa$coeffwettedsurfaceother
    modelyear["nyellow",,i] <-  coalesce(modelyear["nyellow_r",,i],0)+
      coalesce(modelyear["nyellow_o",,i],0)
  }
  return(modelyear)
}
system.time(modelyear <- pred_boot(years)) # 15721
#save(modelyear, file= str_c(ddatawd, "modelyear.Rdata"))






#for (i in 1:length(years)){
#	modelyear["nyellow",,i] <- coalesce(modelyear["nyellow_r",,i],0)+coalesce(modelyear["nyellow_o",,i], 0)
#}
# TODO remove modelyear1
save(modelyear, file= str_c(ddatawd, "modelyear1_hilaire.Rdata"))
#load(str_c(ddatawd, "modelyear1_21.Rdata"))
################################
# SECOND PART OF PREDICTION
################################

# this must be run after the first part which takes 5 hours after purging the R (stop and restart)
years <- 1985:2018
detach(package:mgcv)
load(file= str_c(ddatawd, "modelyear1_hilaire.Rdata"))
load(file=file.path(ddatawd,"rn_rna_mu.Rdata")) # rn_rna_mu
load(file=file.path(modelwd,"best_model_multinom.Rdata")) 
load(file=file.path(modelwd,"silver_mod_size.Rdata"))
load(file=str_c(ddatawd, "rn_rna_predict.Rdata"))
load(file = str_c(ddatawd, "table_weight_yellow.Rdata"))
load(file = str_c(ddatawd, "table_weight_silver.Rdata"))
# missing values in Portugal screw up the results..... 
table_weight_silver[2,4]<- table_weight_silver[3,4]
table_weight_silver[2,5]<- table_weight_silver[3,5]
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
                             "coeffwettedsurfaceother",
                             "isnotdry",
                             "density")]
rn_rna <- rn_rna %>% mutate(
  wettedsurfacem2 = coalesce(wettedsurfacem2, 0),
  wettedsurfaceotherm2 = coalesce(wettedsurfaceotherm2, 0)
)
rn_rna<- rn_rna%>%rename("pdeltagamma"="density")
rn_rna$coeffwettedsurfaceother[is.na(rn_rna$coeffwettedsurfaceother)]<-1



rm(rn_rnag,rn_rna_predict)
rm(vvv)			
gc()

pred_multinom <- function(years, rn_rna_mu, rn_rna, modelyear){	
  for (i in 1:dim(modelyear)[[3]]){
    cat(years[i])
    # first predict size structure, this changes depending on the year
    rn_rna_mu$pdeltagamma <- as.numeric(modelyear["density",,i])
    rn_rna$pdeltagamma <- as.numeric(modelyear["density",,i])
    rn_rna_mu$pdeltagamma <- Hmisc::impute(rn_rna_mu$pdeltagamma)
    rn_rna_mu$year <- years[i]
    # rn_rna_mu must be exactly the same as prediction so the joining with country is done later
    pmu =predict.vgam(best_model_multinom, newdata = rn_rna_mu, type = "response") # no se fit
    colnames(pmu) <- paste0("pmu_", colnames(pmu)) # one column for each class size
    pmu <- as.data.frame(pmu)
    rn_rna_mu2 <- cbind(rn_rna_mu[,c("idsegment", "pdeltagamma"),drop=FALSE], pmu)
    #change version alpha
    rn_rna_mu2$pdeltagamma[as.numeric(modelyear["delta",,i]<0.01)] <- 0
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
                                        "coeffwettedsurfaceother",
                                        "isnotdry")],
                             rn_rna_mu2 , by= "idsegment")
    rn_rna_mu2 <- mutate(rn_rna_mu2, country= recode(country, "SP"="SPPT", "PT"="SPPT"))
    rn_rna_mu2 <- inner_join(rn_rna_mu2, table_weight_yellow, by = "country")
    
    modelyear[c("byellow","nyellow_150","nyellow_150300","nyellow_300450","nyellow_450600","nyellow_600750","nyellow_750"),,i] <-
      t(rn_rna_mu2 %>% mutate(
        nyellow1r = pdeltagamma * pmu_1 *  wettedsurfacem2 * isnotdry,
        nyellow2r = pdeltagamma * pmu_2 *  wettedsurfacem2 * isnotdry,
        nyellow3r = pdeltagamma * pmu_3 *  wettedsurfacem2 * isnotdry,
        nyellow4r = pdeltagamma * pmu_4 *  wettedsurfacem2 * isnotdry,
        nyellow5r = pdeltagamma * pmu_5 *  wettedsurfacem2 * isnotdry,
        nyellow6r = pdeltagamma * pmu_6 *  wettedsurfacem2 * isnotdry,
        nyellow1w = pdeltagamma * pmu_1 *  wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother,
        nyellow2w = pdeltagamma * pmu_2 *  wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother,
        nyellow3w = pdeltagamma * pmu_3 *  wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother,
        nyellow4w = pdeltagamma * pmu_4 *  wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother,
        nyellow5w = pdeltagamma * pmu_5 *  wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother,
        nyellow6w = pdeltagamma * pmu_6 *  wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother,
        nyellow1 = nyellow1r + nyellow1w,
        nyellow2 = nyellow2r + nyellow2w,
        nyellow3 = nyellow3r + nyellow3w,
        nyellow4 = nyellow4r + nyellow4w,
        nyellow5 = nyellow5r + nyellow5w,
        nyellow6 = nyellow6r + nyellow6w,
        byellow = w1*nyellow1+w2*nyellow2+w3*nyellow3+w4*nyellow4+w5*nyellow4+w6*nyellow6) %>%
      select(byellow,nyellow1,nyellow2,nyellow3,nyellow4,nyellow5,nyellow6) )
    
    
    
    # second predict the silver (also depends on pdeltagamma)
    # note we don't need pmu_1
    rn_rna_silver <- left_join(rn_rna[,
                                      c("idsegment", 
                                        "country", 
                                        "wettedsurfacem2", 
                                        "wettedsurfaceotherm2",
                                        "coeffwettedsurfaceother",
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
                           "coeffwettedsurfaceother",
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
        "nmaler2" = pdeltagamma * pm.pmu2 * wettedsurfacem2 * isnotdry ,
        "nmalew2" = pdeltagamma * pm.pmu2 * wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother ,
        "bmaler2" = nmaler2 * w2_male,
        "bmalew2" = nmalew2 * w2_male,
        
        "nmaler3" = pdeltagamma * pm.pmu3 * wettedsurfacem2 * isnotdry,
        "nmalew3" = pdeltagamma * pm.pmu3 * wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother,
        "bmaler3" = nmaler3 * w3_male,
        "bmalew3" = nmalew3 * w3_male,
        
        "nmaler4" = pdeltagamma * pm.pmu4 * wettedsurfacem2 * isnotdry,
        "nmalew4" = pdeltagamma * pm.pmu4 * wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother,
        "bmaler4" = nmaler4 * w4_male,
        "bmalew4" = nmalew4 * w4_male,
        
        "nfemaler3" = pdeltagamma * pf.pmu3 * wettedsurfacem2 * isnotdry,
        "nfemalew3" = pdeltagamma * pf.pmu3 * wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother,
        "bfemaler3" = nfemaler3 * w3_male, # NO VALUE
        "bfemalew3" = nfemalew3 * w3_male,   # NO VALUE
        
        "nfemaler4" = pdeltagamma * pf.pmu4 * wettedsurfacem2 * isnotdry,
        "nfemalew4" = pdeltagamma * pf.pmu4 * wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother,
        "bfemaler4" = nfemaler4 * w4_female,
        "bfemalew4" = nfemalew4 * w4_female,
        
        "nfemaler5" = pdeltagamma * pf.pmu5 * wettedsurfacem2 * isnotdry,
        "nfemalew5" = pdeltagamma * pf.pmu5 * wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother,
        "bfemaler5" = nfemaler5 * w5_female,
        "bfemalew5" = nfemalew5 * w5_female,
        
        "nfemaler6" = pdeltagamma * pf.pmu6 * wettedsurfacem2 * isnotdry,
        "nfemalew6" = pdeltagamma * pf.pmu6 * wettedsurfaceotherm2 * isnotdry * coeffwettedsurfaceother,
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
    modelyear["sex_ratio",,i] <- rn_rna_predict$nmale/rn_rna_predict$nfemale
    modelyear["bsilver",,i] <-  rn_rna_predict$bsilver
    modelyear["bsilver_150300",,i] <-  rn_rna_predict$bmalew2+rn_rna_predict$bmaler2
    modelyear["bsilver_300450",,i] <-  rn_rna_predict$bmalew3+rn_rna_predict$bmaler3+rn_rna_predict$bfemalew3+rn_rna_predict$bfemaler3
    modelyear["bsilver_450600",,i] <-  rn_rna_predict$bmalew4+rn_rna_predict$bmaler4+rn_rna_predict$bfemalew4+rn_rna_predict$bfemaler4
    modelyear["bsilver_600750",,i] <-  rn_rna_predict$bfemalew5+rn_rna_predict$bfemaler5
    modelyear["bsilver_550",,i] <-  rn_rna_predict$bfemalew6+rn_rna_predict$bfemaler6
    
    gc()
  }
  return(modelyear)
}
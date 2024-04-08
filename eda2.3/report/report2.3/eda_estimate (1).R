invisible(utils::memory.limit(64000))
ddatawd=modelwd="~/theseMathilde/OneDrive_1_23-02-2024/"

load_library=library
load_library("mgcv")
load_library("VGAM")
load_library("dplyr")
load_library("stringr")
load_library("tidyr")
load_library("dplyr")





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
  modelyear <- array(0, dim=c(36, nrow(rn_rna), length(years)))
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
    "byellow_150",
    "byellow_150300",
    "byellow_300450",
    "byellow_450600",
    "byellow_600750",
    "byellow_750",
    "nsilver_150300",
    "nsilver_300450",
    "nsilver_450600",
    "nsilver_600750",
    "nsilver_750",
    "bsilver_150300",
    "bsilver_300450",
    "bsilver_450600",
    "bsilver_600750",
    "bsilver_750")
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

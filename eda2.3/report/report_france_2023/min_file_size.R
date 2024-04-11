# setwd("E:/")
# setwd("C:/Users/jraitif/Documents/GIT/eda_model/eda2.3/report/report_france_2023/data")
setwd("D:/silver")

library(stringr)
library(dplyr)
library(abind)


file_delta <- "modelyear_deltagamma_full_sample_block_#nblock#_#year#_2023.Rdata"
file_size <- "modelyear_multinom_size_block_#nblock#_#year#_2023.Rdata"
file_silver <- "modelyear_multinom_silver_block_#nblock#_#year#_2023.Rdata"
nblocks = 115
years <- c(1985:1986,1989:1992,2014:2021)
nrep <- 1001 #nb of predictions for each idsegments (defined in EDA Bootstrap chunk)


#loop over each year first (one file par year)

#delta gamma files
for (y in 1:length(years))
{
  # y = 2
  start_time <- Sys.time()
  cat(str_c("\n Deltagamma ", years[y], " \n"))
  progress_bar <- txtProgressBar(min=0, max=nblocks, style = 3, width = 50, char="=")
    for (b in 1:nblocks)
    {
      
      # b=1
      load(file=str_replace_all(file_delta,c("#nblock#"=as.character(b),
                                                 "#year#"=as.character(years[y]))))
      
      #reformated columns
      modelyear[c("nyellow_o","nyellow_r","nyellow"),,1,] <- round(as.numeric(modelyear[c("nyellow_o","nyellow_r","nyellow"),,1,]),1)
      modelyear[c("delta","gamma","density"),,1,] <- round(as.numeric(modelyear[c("delta","gamma","density"),,1,]),5)
      
      #add one dimension to dataframe to keep original order of bootstrapping (with rep value)
      #add also a new dimname "rep"
      #remove dimension of "year", unuseful because only one year per file
      newnames <- dimnames(modelyear[,,1,])
      newnames[[1]] <- c(newnames[[1]],"rep")
      modelyear <- abind(modelyear[,,1,],matrix(rep(1:nrep,dim(modelyear)[2]),ncol=nrep, byrow = T),along=1,new.names=newnames)
      
      save(modelyear,file=str_replace_all(file_delta,c("#nblock#"=as.character(b),
                                             "#year#"=as.character(years[y]))))
      rm(modelyear)
      setTxtProgressBar(progress_bar, value = b)  
    }
  close(progress_bar)
  end_time <- Sys.time()
  cat(str_c(" Deltagamma ", years[y] ," : ",round(difftime(end_time, start_time, units = "mins"),1)," min. \n"))
}
gc()

#multinom size
for (y in 1:length(years))
{
  # y = 1
  start_time <- Sys.time()
  cat(str_c("\n Multinom size ", years[y], " \n"))
  progress_bar <- txtProgressBar(min=0, max=nblocks, style = 3, width = 50, char="=")
  for (b in 1:nblocks)
  {
    # b=1
    load(file=str_replace_all(file_size,c("#nblock#"=as.character(b),
                                           "#year#"=as.character(years[y]))))
    #discarder columns
    modelyear_size[,c("country","delta","wettedsurfacem2","wettedsurfaceotherm2","isnotdry","coeffwettedsurfaceother","w1","w2","w3","w4","w5","w6")] <- NULL
    
    #reformated columns
    modelyear_size <- modelyear_size %>%
      mutate(
        #add one column to dataframe to keep original order of bootstrapping (with rep value)
        rep = rep(1:nrep,length(unique(modelyear_size$idsegment))),
        pdeltagamma = round(pdeltagamma, 3),
        pmu_1 = round(pmu_1, 3),
        pmu_2 = round(pmu_2, 3),
        pmu_3 = round(pmu_3, 3),
        pmu_4 = round(pmu_4, 3),
        pmu_5 = round(pmu_5, 3),
        pmu_6 = round(pmu_6, 3),
        byellowr = as.integer(round(byellowr)),
        byelloww = as.integer(round(byelloww)),
        byellow = as.integer(round(byellow))
      ) 
    
    save(modelyear_size,file=str_replace_all(file_size,c("#nblock#"=as.character(b),
                                                     "#year#"=as.character(years[y]))))
    rm(modelyear_size)
    setTxtProgressBar(progress_bar, value = b)  
  }
  close(progress_bar)
  end_time <- Sys.time()
  cat(str_c(" Multinom size ", years[y] ," : ",round(difftime(end_time, start_time, units = "mins"),1)," min. \n"))
}
gc()

#multinom silver
for (y in 1:length(years))
{
  # y = 1
  start_time <- Sys.time()
  cat(str_c("\n Multinom silver ", years[y], " \n"))
  progress_bar <- txtProgressBar(min=0, max=nblocks, style = 3, width = 50, char="=")
  for (b in 1:nblocks)
  {
    # b=1
    load(file=str_replace_all(file_silver,c("#nblock#"=as.character(b),
                                          "#year#"=as.character(years[y]))))
    
    #discarder columns
    modelyear_silver[,c("country","delta","wettedsurfacem2","wettedsurfaceotherm2","isnotdry","coeffwettedsurfaceother",
                        "w2_male","w3_male","w4_male","w4_female","w5_female","w6_female",
                        "nmaler2","nmalew2","nmaler3","nmalew3","nmaler4","nmalew4",
                        "nfemaler3","nfemalew3","nfemaler4","nfemalew4","nfemaler5","nfemalew5","nfemaler6","nfemalew6",
                        "bmaler2","bmalew2","bmaler3","bmalew3","bmaler4","bmalew4",
                        "bfemaler3","bfemalew3","bfemaler4","bfemalew4","bfemaler5","bfemalew5","bfemaler6","bfemalew6")] <- NULL
    
    #reformated columns
    modelyear_silver <- modelyear_silver %>%
      mutate(
        #add one column to dataframe to keep original order of bootstrapping (with rep value)
        rep = rep(1:nrep,length(unique(modelyear_silver$idsegment))),
        pdeltagamma = round(pdeltagamma, 3),
        pf.pmu3 = round(pf.pmu3, 3),
        pf.pmu4 = round(pf.pmu4, 3),
        pf.pmu5 = round(pf.pmu5, 3),
        pf.pmu6 = round(pf.pmu6, 3),
        pm.pmu2 = round(pm.pmu2, 3),
        pm.pmu3 = round(pm.pmu3, 3),
        pm.pmu4 = round(pm.pmu4, 3),
        nmaler = round(nmaler,1),
        nmalew = round(nmalew,1),
        nmale = round(nmale,1),
        nfemaler = round(nfemaler,1),
        nfemalew = round(nfemalew,1),
        nfemale = round(nfemale,1),
        bmaler = round(bmaler,1),
        bmalew = round(bmalew,1),
        bmale = round(bmale,1),
        bfemaler = round(bfemaler),
        bfemalew = round(bfemalew),
        bfemale = round(bfemale),
        nsilver_r = round(nsilver_r,1),
        nsilver_o = round(nsilver_o,1),
        nsilver = round(nsilver,1),
        bsilver_r = round(bsilver_r,1),
        bsilver_o = round(bsilver_o,1),
        bsilver = round(bsilver,1),
        perc_male= round(perc_male,3),
        perc_female= round(perc_female,3),
        psilver= round(psilver,3),
      )
    
    save(modelyear_silver,file=paste0("../",str_replace_all(file_silver,c("#nblock#"=as.character(b),
                                                         "#year#"=as.character(years[y])))))
    rm(modelyear_silver)
    setTxtProgressBar(progress_bar, value = b)  
  }
  close(progress_bar)
  end_time <- Sys.time()
  cat(str_c(" Multinom silver ", years[y] ," : ",round(difftime(end_time, start_time, units = "mins"),1)," min. \n"))
}

      
gc()
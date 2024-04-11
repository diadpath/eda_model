
#this programs uses EDA 2.3 v2024 bootstrap result files to compute IC95
#in 2024, we worked only for France
#we have 3 different sets of files containing all the predicted values from the 3 different models (deltagamma, size model, silver model)
#each files is for a set of 1000 idsegments (ordered by idsegment name) on a specific year
#for each idsegment we produce a posterior range of 1001 values for each variable (density, abundance, etc...)
#approximately 13000 files

#the purpose of this program is to compute IC95% of each variable at different levels (EMU, Country, etc...) for each year

#input : this script needs :
  # - the list of value to IC95
  # - a mapping matrix indicating where each value is located (in which file)
  # - a period (years) to work on 
  # - the levels on which to group values (levels must be listed from smallest to greatest, ex : basin < emu < country)
  # - the number of repetition for each predictions (nrep)
  # - the number of blocks of segment per years (nblocks)
  # - a referential of idsegments with data useful fro grouping (i.e. rn_rna.Rdata)

#the script works as follow :
# 1 - list the type files needed (according to desired values)
# 2 - working year by year :
#   a - load file (1 block at a time, one block = 1000 idsegment)
#   b - gather data on specified values (beware : each prediction for each value is repeated "nrep" times)
#   c - sum the values grouping by specified levels plus the "rep" dimension (i.e. each combination of levels has "nrep" repetitions for each values)
#   d - repeat step a,b,c until all blocks are treated
#   e - compute the IC95 at the smallest level
#   f - then, if exists, compute IC95 at all other levels 
#   (e.g if three levels, first IC95 is the combination of 3 levels. 
#     Second IC95 is computed using the combination of the 2 greatest levels, summing all the data on the first level
#     Third IC95 is computed using only the last level, summing all the data of the first and second level)
#   g - save results on a Rdata files (1 file per year)
  
library(stringr)
library(dplyr)
library(abind)


#to load .Rdata object and change its name
loadRData <- function(fileName){
  #loads an RData file, and returns it
  load(fileName)
  get(ls()[ls() != "fileName"])
}

#directory where result files of Bootstrap of EDA 2.3 v2024 should be stored + rn_rna
# setwd("D:/")
setwd("C:/Users/jraitif/Documents/GIT/eda_model/eda2.3/report/report_france_2023/data/2021")

#need to load rn_rna to get emu for each idsegment
load("../rn_rna.Rdata")
#to free memory
rm(rn_rnag)
#the number of blocks process by Bootstraps
nblocks = 115 #in 2024 : 115 blocks of 1000 idsegments, last one has 304 idsegments 
#the number of rep for each prediction 
nrep = 1001 #in 2024, 1001 replicate for each predicted values

#mapping matrix of variables and rdata file name where to find them (in 2023/2024)
#whene '#' are around a word, it is a "variable" word (see below)
map_values_files <- as.data.frame(matrix(c(
  "density","modelyear_deltagamma_full_sample_block_#nblock#_#year#_2023.Rdata",
  "nyellow_o","modelyear_deltagamma_full_sample_block_#nblock#_#year#_2023.Rdata",
  "nyellow_r","modelyear_deltagamma_full_sample_block_#nblock#_#year#_2023.Rdata",
  "nyellow","modelyear_deltagamma_full_sample_block_#nblock#_#year#_2023.Rdata",
  "byellowr","modelyear_multinom_size_block_#nblock#_#year#_2023.Rdata",
  "byelloww","modelyear_multinom_size_block_#nblock#_#year#_2023.Rdata",
  "byellow","modelyear_multinom_size_block_#nblock#_#year#_2023.Rdata",
  "bsilver_o","modelyear_multinom_silver_block_#nblock#_#year#_2023.Rdata",
  "bsilver_r","modelyear_multinom_silver_block_#nblock#_#year#_2023.Rdata",
  "bsilver","modelyear_multinom_silver_block_#nblock#_#year#_2023.Rdata",
  "nsilver","modelyear_multinom_silver_block_#nblock#_#year#_2023.Rdata",
  "nmale","modelyear_multinom_silver_block_#nblock#_#year#_2023.Rdata",
  "nfemale","modelyear_multinom_silver_block_#nblock#_#year#_2023.Rdata",
  "bmale","modelyear_multinom_silver_block_#nblock#_#year#_2023.Rdata",
  "bfemale","modelyear_multinom_silver_block_#nblock#_#year#_2023.Rdata"),
  ncol=2,byrow = T,dimnames = list(c(),c("value","file"))))
  


#the period for which we will compute IC95
years_to_IC95 <- 2021#1991:1992
#the levels on which we will compute IC95
#order by smallest to greatest geographical level : river < emu < country
#level must be existent in rn_rna for each segment
levels_to_IC95 <- c("strahler","emu","country")
#specify the column we want to keep in the river segment referential
#this will be use later for IC95 on different levels
colnames_to_keep <- c("idsegment",levels_to_IC95)
ref_segment <- rn_rna[rn_rna$country=='FR',colnames_to_keep]
rm(rn_rna)

#the values on which we will compute IC95
data_to_IC95 <- c("bsilver","bsilver_o","bsilver_r","bmale","bfemale","nmale","nfemale","nsilver")

#the files where to find the values
files_data_to_IC95 <- map_values_files[map_values_files$value %in% data_to_IC95,] %>%
                      arrange(file)


gc()
#loop over each year first (one file par year)
for (y in 1:length(years_to_IC95))
{
  # y = 1
  #matrix of data (for each year, we save a separate file)
  #levels_of_IC95, idsegment, rep
  mat_data_to_IC95 <- ref_segment %>%
    select_at(levels_to_IC95) %>%
    distinct_at(levels_to_IC95) 
  mat_data_to_IC95 <- mat_data_to_IC95 %>%
    slice(rep(row_number(), nrep)) %>%
    mutate(rep=as.integer(rep(1:nrep,nrow(mat_data_to_IC95)))) %>%
    arrange_at(levels_to_IC95,rep)
  
  start_time <- Sys.time()
  cat(str_c("\n Prep data for IC95 in ", years_to_IC95[y], " \n"))
  progress_bar <- txtProgressBar(min=0, max=nblocks*length(unique(files_data_to_IC95$file)), style = 3, width = 50, char="=")
  step_bar <- 1
  # f <- "modelyear_deltagamma_full_sample_block_#nblock#_#year#_2023.Rdata"
  
  #then loop over each file names to load (corresponding to values) in files_data_to_IC95
  for (f in unique(files_data_to_IC95$file))
  {
    # f <-  files_data_to_IC95$file[1]
    #the values stored in the current file 
    t_values <- files_data_to_IC95[files_data_to_IC95$file==f,]$value
    t_mat_t_values <- as.data.frame(matrix(NA, ncol = length(t_values)+length(levels_to_IC95)+1,nrow=0,
                               dimnames = list(c(),c(levels_to_IC95,"rep",t_values))))
    
    #load files, one for each block
    #several values are in the same file
    #so we don't want to load them multiple time, but instead load all values when they are available
    for (b in 1:nblocks)
    {
      # b=1
      temp <- loadRData(file=str_replace_all(f,c("#nblock#"=as.character(b),
                                    "#year#"=as.character(years_to_IC95[y])
                                    )))
      if (length(dim(temp))>2)
      {
        #working on an array (deltagamma files)
        #in 2023 version of EDA Bootstrap
        #dims are (values, idsegment,rep)
        #only one year per file, 1001 rep
                       
        temp2 <- as.data.frame(matrix(
                             temp[c("idsegment","rep",t_values),,], 
                             ncol= length(t_values)+2, 
                             nrow=dim(temp[t_values,,])[3]*dim(temp[t_values,,])[2], 
                             byrow=TRUE,
                             dimnames=list(c(),c("idsegment","rep",t_values))
                             )) %>%
          #convert t_values columns to numerics
          mutate(across(-c(1,2,),as.numeric)) %>%
          left_join(ref_segment,by="idsegment") %>%
          # arrange(idsegment,as.integer(rep)) %>%
          group_by_at(c(levels_to_IC95,"rep")) %>%
          #sum for each rep within an EMU (and country)
          summarise_at(.vars = t_values,sum,na.rm=TRUE)
        
        #then store temporary results in t_mat_t_values
        #and add t_values to previous sum values
        #with grouping variable (levels_to_IC95,rep)
        t_mat_t_values <- rbind.data.frame(t_mat_t_values, temp2) %>%
                          group_by_at(c(levels_to_IC95,"rep")) %>%
                          #sum for each rep within an EMU (and country)
                          summarise_at(.vars = t_values,sum,na.rm=TRUE) %>%
                          mutate(rep=as.integer(rep))
        
        rm(temp2)
        
        
        # 
        # 
        # test3 <- as.data.frame(test2)
        # quantile(test3[test3$emu=='FR_Garo',]$nyellow_o,probs=c(0.025,0.5,0.975))
      } else {
        #working on data.frames  (2 dimensions, mulitnomial silver and size files)
        temp2 <- temp[,c("idsegment","rep",t_values)] %>%
                    #convert t_values columns to numerics
                    # mutate(across(-c(1,2,),as.numeric)) %>%
                    left_join(ref_segment,by="idsegment") %>%
                    # arrange(idsegment,as.integer(rep)) %>%
                    group_by_at(c(levels_to_IC95,"rep")) %>%
                    #sum for each rep within an EMU (and country)
                    summarise_at(.vars = t_values,sum,na.rm=TRUE)
        
        #then store temporary results in t_mat_t_values
        #and add t_values to previous sum values
        #with grouping variable (levels_to_IC95,rep)
        t_mat_t_values <- rbind.data.frame(t_mat_t_values, temp2) %>%
          group_by_at(c(levels_to_IC95,"rep")) %>%
          #sum for each rep within an EMU (and country)
          summarise_at(.vars = t_values,sum,na.rm=TRUE) %>%
          mutate(rep=as.integer(rep))
        
        rm(temp2)
        
        
      }
      rm(temp)
      step_bar <- step_bar +1
      setTxtProgressBar(progress_bar, value = step_bar)  
    }
    #when all block files have been loaded
    #Save results of t_values in mat_data_to_IC95
    mat_data_to_IC95 <- mat_data_to_IC95 %>%
      left_join(t_mat_t_values,by=c(levels_to_IC95,"rep"))
    rm(t_mat_t_values)
  }
  #first compute IC95 on most smallest geographical levels
  t_mat_year_IC95 <- mat_data_to_IC95 %>%
                      group_by_at(c(levels_to_IC95)) %>%
                      summarise_at(.vars = data_to_IC95,
                                     .fun=list(qlow=~quantile(.x,probs = 0.025,na.rm=T),
                                               qmed=~quantile(.x,probs = 0.5,na.rm=T),
                                               qhigh=~quantile(.x,probs = 0.975,na.rm=T)))
  #then compute on greater levels, one by one, if exists
  if (length(levels_to_IC95) > 1)
  {
    #we start at the second level of grouping
    #levels are treating sequentally. first is the smallest geographical (or any characteristic) level, last is the greatest.
    for (i in 2:(length(levels_to_IC95)))
    {
      # i=2
      #new grouping with next following group level
      #and add missing column(s) of previous levels_to_IC95 with label "All"
      temp <- mat_data_to_IC95 %>%
        group_by_at(c(levels_to_IC95[i:length(levels_to_IC95)],"rep")) %>%
        summarise_at(.vars = data_to_IC95,sum,na.rm=TRUE) %>%
        summarise_at(.vars = data_to_IC95,
                     .fun=list(qlow=~quantile(.x,probs = 0.025,na.rm=T),
                               qmed=~quantile(.x,probs = 0.5,na.rm=T),
                               qhigh=~quantile(.x,probs = 0.975,na.rm=T)))
      temp <- cbind.data.frame(as.data.frame(matrix(rep("All",nrow(temp)*(i-1)),ncol = i-1,dimnames = list(c(),c(levels_to_IC95[1:(i-1)])))),
                                mat_data_to_IC95 %>%
                                  group_by_at(c(levels_to_IC95[i:length(levels_to_IC95)],"rep")) %>%
                                  summarise_at(.vars = data_to_IC95,sum,na.rm=TRUE) %>%
                                  summarise_at(.vars = data_to_IC95,
                                               .fun=list(qlow=~quantile(.x,probs = 0.025,na.rm=T),
                                                         qmed=~quantile(.x,probs = 0.5,na.rm=T),
                                                         qhigh=~quantile(.x,probs = 0.975,na.rm=T)))
                )
      
      t_mat_year_IC95 <- rbind.data.frame(t_mat_year_IC95, temp)
      rm(temp)
    }
  }
  rm(mat_data_to_IC95)
  #and finally, save files of stat, 1 file par year
  #save for each combination of levels_to_IC95
  save(t_mat_year_IC95,file=paste0("stat_IC95_",years_to_IC95[y],"_2023.Rdata"))
  rm(t_mat_year_IC95)
  close(progress_bar)
  end_time <- Sys.time()
  cat(str_c("\n Prep data for IC95 in ", years_to_IC95[y]," : ",round(difftime(end_time, start_time, units = "mins"),1)," min. \n"))
  rm(progress_bar)
}



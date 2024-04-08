library(yaml)
library(RPostgres)
library(dplyr)
library(tidyr)
ddatawd=modelwd="~/theseMathilde/OneDrive_1_23-02-2024/"

load_library=library
load_library("mgcv")
load_library("VGAM")
load_library("dplyr")
load_library("stringr")
load_library("tidyr")
load_library("dplyr")


credentials=read_yaml(paste0(ddatawd,"../credentials_citerne.yml"))

load(file=file.path(ddatawd,"rn_rna.Rdata"))

rnloc <- rn_rna %>%
  select(idsegment, country, emu, area_sudo, seaidsegment) %>%
  rename(zone=area_sudo) 
rm("rn_rna")
gc()

load(paste0(ddatawd,"modelyear22_hil.Rdata"))


fun_modelyear_long <- function(
  var="nsilver", 
  modelyear.=modelyear,
  rnloc.=rnloc,
  ...){
  if (!var %in% dimnames(modelyear.)[[1]]) stop("var not in dataset check")
  the_years <- dimnames(modelyear.)[[3]]
  # prepare matrix
  mat <- modelyear.[var,,]
  mat <- cbind(rnloc.,mat)
  # move to long format
  matl <- mat %>% pivot_longer(cols=all_of(the_years),names_to="year",values_to="the_var")
  return(matl)
}

eda_data_long_list <- mapply(fun_modelyear_long,
                             var=c("nsilver","nyellow","nsilver_r","nsilver_o","byellow","bsilver",
                                   "delta","gamma","density","density025","density0975","sex_ratio",
                                   "nyellow_150","nyellow_150300","nyellow_300450","nyellow_450600","nyellow_600750","nyellow_750",
                                   "byellow_150","byellow_150300","byellow_300450","byellow_450600","byellow_600750","byellow_750",
                                   "nsilver_150300",
                                   "nsilver_300450",
                                   "nsilver_450600",
                                   "nsilver_600750",
                                   "nsilver_750",
                                   "bsilver_150300",
                                   "bsilver_300450",
                                   "bsilver_450600",
                                   "bsilver_600750",
                                   "bsilver_750"),				
                             SIMPLIFY = FALSE)
eda_data_long <- eda_data_long_list[["nsilver"]] %>% rename(nsilver=the_var)
eda_data_long <- cbind(eda_data_long,"nyellow"=eda_data_long_list[["nyellow"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nsilver_r"=eda_data_long_list[["nsilver_r"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nsilver_o"=eda_data_long_list[["nsilver_o"]]$the_var)
eda_data_long <- cbind(eda_data_long,"byellow"=eda_data_long_list[["byellow"]]$the_var)
eda_data_long <- cbind(eda_data_long,"bsilver"=eda_data_long_list[["bsilver"]]$the_var)
eda_data_long <- cbind(eda_data_long,"delta"=eda_data_long_list[["delta"]]$the_var)
eda_data_long <- cbind(eda_data_long,"gamma"=eda_data_long_list[["gamma"]]$the_var)
eda_data_long <- cbind(eda_data_long,"density"=eda_data_long_list[["density"]]$the_var)
eda_data_long <- cbind(eda_data_long,"density025"=eda_data_long_list[["density025"]]$the_var)
eda_data_long <- cbind(eda_data_long,"density0975"=eda_data_long_list[["density0975"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nyellow_150"=eda_data_long_list[["nyellow_150"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nyellow_150300"=eda_data_long_list[["nyellow_150300"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nyellow_300450"=eda_data_long_list[["nyellow_300450"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nyellow_450600"=eda_data_long_list[["nyellow_450600"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nyellow_600750"=eda_data_long_list[["nyellow_600750"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nyellow_750"=eda_data_long_list[["nyellow_750"]]$the_var)
eda_data_long <- cbind(eda_data_long,"byellow_150"=eda_data_long_list[["byellow_150"]]$the_var)
eda_data_long <- cbind(eda_data_long,"byellow_150300"=eda_data_long_list[["byellow_150300"]]$the_var)
eda_data_long <- cbind(eda_data_long,"byellow_300450"=eda_data_long_list[["byellow_300450"]]$the_var)
eda_data_long <- cbind(eda_data_long,"byellow_450600"=eda_data_long_list[["byellow_450600"]]$the_var)
eda_data_long <- cbind(eda_data_long,"byellow_600750"=eda_data_long_list[["byellow_600750"]]$the_var)
eda_data_long <- cbind(eda_data_long,"byellow_750"=eda_data_long_list[["byellow_750"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nsilver_150300"=eda_data_long_list[["nsilver_150300"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nsilver_300450"=eda_data_long_list[["nsilver_300450"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nsilver_450600"=eda_data_long_list[["nsilver_450600"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nsilver_600750"=eda_data_long_list[["nsilver_600750"]]$the_var)
eda_data_long <- cbind(eda_data_long,"nsilver_750"=eda_data_long_list[["nsilver_750"]]$the_var)
eda_data_long <- cbind(eda_data_long,"bsilver_150300"=eda_data_long_list[["bsilver_150300"]]$the_var)
eda_data_long <- cbind(eda_data_long,"bsilver_300450"=eda_data_long_list[["bsilver_300450"]]$the_var)
eda_data_long <- cbind(eda_data_long,"bsilver_450600"=eda_data_long_list[["bsilver_450600"]]$the_var)
eda_data_long <- cbind(eda_data_long,"bsilver_600750"=eda_data_long_list[["bsilver_600750"]]$the_var)
eda_data_long <- cbind(eda_data_long,"bsilver_750"=eda_data_long_list[["bsilver_750"]]$the_var)


eda_data_long <- data.frame(eda_data_long)

#save(eda_data_long, file = file.path(ddatawd,"eda_data_long_hilaire.Rdata"))
rm("modelyear")
rm("eda_data_long_list")
gc()
#eda_data_long[grep("PT",eda_data_long$idsegment), "bsilver"]
#load(file = file.path(ddatawd,"eda_data_long.Rdata"))




con=dbConnect(Postgres(), 		
              dbname=credentials$dbname, 		
              host=credentials$host,
              port=credentials$port, 		
              user= credentials$username, 		
              password= credentials$password)
dbExecute(con, "DROP TABLE IF EXISTS rne_annual")
dbCreateTable(con, "rne_annual",eda_data_long)
data.table::fwrite(eda_data_long, "/calcul2/hilaire.drouineau/eda_data_long.csv")
URI <- sprintf("postgresql://%s:%s@%s:%s/%s", credentials$username, stringr::str_replace(credentials$password,"%","%25"), credentials$host, credentials$port,credentials$dbname)
system(
  sprintf("psql -U %s -c \"\\copy %s (%s) from %s (FORMAT CSV, HEADER)\" %s",
          credentials$username,"rne_annual", paste(names(eda_data_long), collapse = ","),
          ("/calcul2/hilaire.drouineau/eda_data_long.csv"), URI)
)


#dbWriteTable(con, "rne_annual", eda_data_long)
dbExecute(con, "DROP TABLE IF EXISTS dbeel_rivers.rne_annual")
dbExecute(con, "ALTER TABLE rne_annual set schema dbeel_rivers")
dbExecute(con, "ALTER TABLE dbeel_rivers.rne_annual ADD CONSTRAINT c_pk_year_idsegment PRIMARY KEY(idsegment, year)") 
dbExecute(con, "COMMENT ON TABLE dbeel_rivers.rne_annual is 'Predictions delta gamma multinomial yellow multinomial silver, january 2021'")
dbExecute(con,"grant select on table dbeel_rivers.rne_annual to sudoang_w;")
file.remove("/calcul2/hilaire.drouineau/eda_data_long.csv")
dbDisconnect(con)

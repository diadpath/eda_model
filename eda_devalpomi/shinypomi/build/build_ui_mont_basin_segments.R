# Génère shinydata/ui_mont_basin_segments.Rdata (#82)
#
# Table idsegment -> sous bassin utilisée par m_find_subbasin pour retrouver le
# sous bassin à partir des ouvrages sélectionnés dans l'onglet scénario quand le
# bassin est "Tous". Mêmes requêtes que fn_dataset_model_basin_scenario, mais
# seulement les segments amont (appartenance au sous bassin).
#
# A relancer quand ui_mont_listbasins.Rdata change (ajout ou modification d'un
# sous bassin dans build_data_for_shiny_montepomi.R).
#
# Prérequis (les mêmes que pour lancer le shiny) : credentials.yml à la racine
# de eda_model, decrypt_string() et mainpass chargés par le profil R personnel,
# accès au serveur distant.

getusername <- function() {
  name <- Sys.info()[["user"]]
  return(name)
}
if (getusername() == "marion.legrand") {
  eda_model_path <- "D:/Documents/Projets git/eda_model"
} else {
  eda_model_path <- "C:/workspace/eda_model"
}
ddatawd <- file.path(eda_model_path, "eda_devalpomi/shinypomi/shinydata")

library(dplyr)
library(DBI)
library(RPostgres)
library(glue)
library(yaml)

if (!exists("mainpass")) stop("mainpass must be provided, configure R at startup")
if (!exists("decrypt_string")) stop("decrypt_string() must be loaded, configure R at startup")
cred <- read_yaml(file.path(eda_model_path, "credentials.yml"))
con <- dbConnect(
  drv = Postgres(),
  dbname = cred$dbnameeda,
  host = decrypt_string(cred$hostdistant, mainpass),
  port = cred$port,
  user = decrypt_string(cred$userdistant, mainpass),
  password = decrypt_string(cred$passworddistant, mainpass)
)

load(file.path(ddatawd, "ui_mont_listbasins.Rdata")) # ui_mont_listbasins

ui_mont_basin_segments <- bind_rows(lapply(unique(ui_mont_listbasins), function(the_sub_basin) {
  issea <- dbGetQuery(
    con,
    glue_sql("SELECT issea FROM france.rn WHERE idsegment = {the_sub_basin}", .con = con)
  )$issea
  if (length(issea) == 0) {
    warning(sprintf("Sous bassin %s absent de france.rn", the_sub_basin))
    return(NULL)
  }
  if (issea) {
    idsegment <- dbGetQuery(
      con,
      glue_sql("SELECT idsegment FROM france.rn WHERE seaidsegment = {the_sub_basin}", .con = con)
    )$idsegment
  } else {
    idsegment <- dbGetQuery(
      con,
      glue_sql("SELECT * FROM france.upstream_segments_rn({the_sub_basin})", .con = con)
    )[["_idsegment"]]
  }
  tibble(sous_bassin = the_sub_basin, idsegment = unique(idsegment))
}))
dbDisconnect(con)

save(ui_mont_basin_segments, file = file.path(ddatawd, "ui_mont_basin_segments.Rdata"))
message(sprintf("ui_mont_basin_segments.Rdata : %s sous bassins sur %s, %s lignes",
                n_distinct(ui_mont_basin_segments$sous_bassin),
                length(unique(ui_mont_listbasins)),
                nrow(ui_mont_basin_segments)))

# Basins
# 
# ce script c'est juste pour les noms de bassin


load(file.path(ddatawd, "rna.Rdata"))

# j'ai besoin de deux mehodes differentes pour selectionner les bassins

buildbasinsloire <- rna  |> 
  filter(seaidsegment == "FR214925") |>
  fun_bv() |> 
  distinct(idbverr,seaidsegment) |> 
  mutate(basin = stringi::stri_trans_totitle(idbverr)) |>
  filter(!is.na(basin)) |> 
  arrange(basin) |> select(basin, seaidsegment)

# Sur la Bretagne, je choisis issea, et medianflowp

# pour l'?dition manuelle des c?tiers
# clipr::write_clip(paste("seaidsegment=",buildbasinsautres$seaidsegment[buildbasinsautres$idbverr =="COTIERS"], "~ "))

buildbasinsautres <- rna  |> 
  filter(seaidsegment != "FR214925") |>
  fun_bv() |>
  filter(idbverr != "LOIRE") |>
  filter(issea & medianflowm3ps> 3) |> 
  distinct(idbverr,seaidsegment, name) |> 
  mutate(basin = stringi::stri_trans_totitle(idbverr)) |>
  filter(!is.na(basin)) |> 
  arrange(basin) |>
  mutate(basin = case_when(
    seaidsegment == "FR200285" ~ "Rivière de Morlaix",
      seaidsegment == "FR200308" ~ "Aber",
      seaidsegment == "FR200165" ~ "Penze",
      seaidsegment == "FR208251" ~ "Aven",
      seaidsegment == "FR200930" ~ "Arguenon",
      seaidsegment == "FR200578" ~ "La Rance",
      seaidsegment == "FR210167" ~ "Rivière d'Etel",
      seaidsegment == "FR202319" ~ "Elorn",
      seaidsegment == "FR211246" ~ "Rivière d'Auray",
    .default = basin)) |>
  select(basin, seaidsegment)

buildbasins <- bind_rows(
  buildbasinsloire,
  buildbasinsautres) |>
  arrange(basin)

listbasins <- as.list(buildbasins$seaidsegment)  
names(listbasins) <- buildbasins$basin

ui_mont_listbasins <- unlist(listbasins)
save(ui_mont_listbasins, file = file.path(ddatawd, "ui_mont_listbasins.Rdata"))


# corrections Marion
# 
ui_mont_listbasins[names(ui_mont_listbasins)=='Alagnon'] <- "FR232538"
ui_mont_listbasins[names(ui_mont_listbasins)=='Allier'] <- "FR219530"
ui_mont_listbasins[names(ui_mont_listbasins)=='Arroux'] <- "FR224978"
ui_mont_listbasins[names(ui_mont_listbasins)=='Cher'] <- "FR214861"
ui_mont_listbasins[names(ui_mont_listbasins)=='Creuse'] <- "FR218815"
ui_mont_listbasins[names(ui_mont_listbasins)=='Dore'] <- "FR229500"
ui_mont_listbasins[names(ui_mont_listbasins)=='Gartempe'] <- "FR221666"
ui_mont_listbasins[names(ui_mont_listbasins)=='Indre'] <- "FR216045"

ui_mont_listbasins[names(ui_mont_listbasins)=='Loire'] <- "FR214925"
ui_mont_listbasins[names(ui_mont_listbasins)=='Maine'] <- "FR213906"
ui_mont_listbasins[names(ui_mont_listbasins)=='Sevre Nantaise'] <- "FR215971"
ui_mont_listbasins[names(ui_mont_listbasins)=='Sioule'] <- "FR226479"
ui_mont_listbasins[names(ui_mont_listbasins)=='Vienne'] <- "FR216261"

#Ajout des nouveaux bassins
ui_mont_listbasins <- c(ui_mont_listbasins,'Loir'="FR212475", 'Mayenne'="FR213048", 'Sarthe'="FR212883")
ui_mont_listbasins <- ui_mont_listbasins[order(names(ui_mont_listbasins))]

# bretagne
ui_mont_listbasins <- unique(ui_mont_listbasins)
load( file = file.path(ddatawd, "ui_mont_listbasins.Rdata"))
ui_mont_listbasins <- ui_mont_listbasins[!duplicated(ui_mont_listbasins)]
ui_mont_listbasins <- c(ui_mont_listbasins, "Couesnon"= "FR200579")
ui_mont_listbasins <- c(ui_mont_listbasins, "Guyoult"= "FR200712")
ui_mont_listbasins <- c(ui_mont_listbasins, "Biez Jean"="FR200659")
names(ui_mont_listbasins[names(ui_mont_listbasins)=="La Rance"]) <- "Rance"
ui_mont_listbasins <- c(ui_mont_listbasins, "Frémur"="FR200870")
ui_mont_listbasins[names(ui_mont_listbasins)=="Arguenon"] <- "FR200930"
ui_mont_listbasins <- c(ui_mont_listbasins, "Guébriand"="FR200901")
ui_mont_listbasins <- c(ui_mont_listbasins, "Frémur d'Hénanbihen"="FR200609")
ui_mont_listbasins <- c(ui_mont_listbasins, "Islet"="FR200479")
ui_mont_listbasins <- c(ui_mont_listbasins, "Flora"="FR200780")
ui_mont_listbasins <- c(ui_mont_listbasins, "Gouessant"="FR201161")
ui_mont_listbasins <- c(ui_mont_listbasins, "Urne"="FR201154")
ui_mont_listbasins <- c(ui_mont_listbasins, "Gouët"="FR201074")
ui_mont_listbasins <- c(ui_mont_listbasins, "Ic"="FR200607")
ui_mont_listbasins <- c(ui_mont_listbasins, "Corzic"="FR200277")
ui_mont_listbasins <- c(ui_mont_listbasins, "Correc"="FR200065")
ui_mont_listbasins <- c(ui_mont_listbasins, "Quinic"="FR200043")
ui_mont_listbasins <- c(ui_mont_listbasins, "Leff"="FR200120")
ui_mont_listbasins[names(ui_mont_listbasins)=="Trieux"] <- "FR200115"
ui_mont_listbasins[names(ui_mont_listbasins)=="Jaudy"] <- "FR200009"
ui_mont_listbasins[names(ui_mont_listbasins)=="Léguer"] <- "FR200090"
ui_mont_listbasins <- c(ui_mont_listbasins, "Kerdu"="FR200154")
ui_mont_listbasins <- c(ui_mont_listbasins, "Roscoat"="FR200182")
ui_mont_listbasins <- c(ui_mont_listbasins, "Yar"="FR200196")
ui_mont_listbasins <- c(ui_mont_listbasins, "Douron"="FR200161")
ui_mont_listbasins <- c(ui_mont_listbasins, "Dourduff"="FR200283")
ui_mont_listbasins[names(ui_mont_listbasins)=="Rivière de Morlaix"] <- "FR200285"
ui_mont_listbasins[names(ui_mont_listbasins)=="Penzé"] <- "FR200165"
ui_mont_listbasins <- c(ui_mont_listbasins, "Horn"="FR200109")
ui_mont_listbasins <- c(ui_mont_listbasins, "Guillec"="FR200108")
ui_mont_listbasins <- c(ui_mont_listbasins, "Flèche"="FR200180")
ui_mont_listbasins <- c(ui_mont_listbasins, "Quillimadec"="FR200144")
ui_mont_listbasins <- c(ui_mont_listbasins, "Aber Wrac'h"="FR200206")
ui_mont_listbasins <- c(ui_mont_listbasins, "Aber Benoit"="FR200308")
ui_mont_listbasins <- c(ui_mont_listbasins, "Aber Ildut"="FR200758")
ui_mont_listbasins <- c(ui_mont_listbasins, "Penfeld"="FR201433")
ui_mont_listbasins[names(ui_mont_listbasins)=="Elorn"] <- "FR201491"
ui_mont_listbasins <- c(ui_mont_listbasins, "Mignonne"="FR201847")
ui_mont_listbasins <- c(ui_mont_listbasins, "Camfrout"="FR202187")
ui_mont_listbasins <- c(ui_mont_listbasins, "Faou"="FR202448")
ui_mont_listbasins <- c(ui_mont_listbasins, "Aulne"="FR202458")
ui_mont_listbasins <- c(ui_mont_listbasins, "Kerloc'h"="FR202617")
ui_mont_listbasins[names(ui_mont_listbasins)=="Aber"] <- "FR202874"
ui_mont_listbasins <- c(ui_mont_listbasins, "Kerharo"="FR203687")
ui_mont_listbasins <- c(ui_mont_listbasins, "Lapic"="FR204063")
ui_mont_listbasins <- c(ui_mont_listbasins, "Ris"="FR204610")
ui_mont_listbasins <- c(ui_mont_listbasins, "Stalas"="FR204580")
ui_mont_listbasins <- c(ui_mont_listbasins, "Loc'h"="FR204980")
ui_mont_listbasins <- c(ui_mont_listbasins, "Goyen"="FR205095")
ui_mont_listbasins <- c(ui_mont_listbasins, "Virgule"="FR206038")
ui_mont_listbasins <- c(ui_mont_listbasins, "Rivière de Pont-l'Abbé"="FR207701")
ui_mont_listbasins[names(ui_mont_listbasins)=="Odet"] <- "FR207224"
ui_mont_listbasins <- c(ui_mont_listbasins, "Saint-Laurent"="FR206923")
ui_mont_listbasins <- c(ui_mont_listbasins, "Moros"="FR207361")
ui_mont_listbasins <- c(ui_mont_listbasins, "Minaouet"="FR207641")
ui_mont_listbasins[names(ui_mont_listbasins)=="Aven"] <- "FR208251"
ui_mont_listbasins <- c(ui_mont_listbasins, "Belon"="FR208296")
ui_mont_listbasins <- c(ui_mont_listbasins, "Scorff"="FR209261")
ui_mont_listbasins[names(ui_mont_listbasins)=="Blavet"] <- "FR209262"
#ui_mont_listbasins[names(ui_mont_listbasins)=="Ria d'Etel"] <- "FR210167"
ui_mont_listbasins[names(ui_mont_listbasins)=="Rivière d'Auray"] <- "FR211246"
ui_mont_listbasins <- c(ui_mont_listbasins, "Vincin-Marle"="FR210744")
ui_mont_listbasins <- c(ui_mont_listbasins, "Liziec-Plessis"="FR210913")
ui_mont_listbasins <- c(ui_mont_listbasins, "Rivière de Pénerf"="FR212026")
ui_mont_listbasins <- c(ui_mont_listbasins, "Saint-Eloy"="FR211965")
ui_mont_listbasins[names(ui_mont_listbasins)=="Vilaine"] <- "FR212340"
ui_mont_listbasins <- c(ui_mont_listbasins, "Oust"="FR210736")


save(ui_mont_listbasins, file = file.path(ddatawd, "ui_mont_listbasins.Rdata"))


# Segments de chaque sous-bassin (#82)
# Table idsegment -> sous bassin utilisée pour retrouver le sous bassin à partir
# des ouvrages sélectionnés dans l'onglet scénario quand le bassin est "Tous"
# (voir m_find_subbasin). Mêmes requêtes que fn_dataset_model_basin_scenario,
# mais seulement les segments amont (appartenance au sous bassin).

con <- DBI::dbConnect(
  drv = RPostgres::Postgres(),
  dbname = getOption("eda.dbname"),
  host = getOption("eda.host"),
  port = getOption("eda.port"),
  user = getOption("eda.user"),
  password = getOption("eda.password")
)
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
DBI::dbDisconnect(con)
save(ui_mont_basin_segments, file = file.path(ddatawd, "ui_mont_basin_segments.Rdata"))

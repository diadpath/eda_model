getUsername <- function(){
	name <- Sys.info()[["user"]]
	return(name)
}
params <- list(server = "distant")
library("stringr")
library("RPostgres")
library("DBI")
if (getUsername() == 'marion.legrand') {
  setwd("D:/Documents/Projets git/eda_model/")
  ddatawd <- "D:/Documents/Projets git/eda_model/eda_devalpomi/data/"
  shinydatawd <- "D:/Documents/Projets git/eda_model/eda_devalpomi/shinypomi/shinydata/"
  rel_path <- "D:/Documents/Projets git/eda_model/"
  imgwd <-  str_c(rel_path,"eda_devalpomi\\build\\figure\\")
  

} else {
  
  setwd("C:/workspace/eda_model/")
  ddatawd <- "C:/workspace/eda_model/eda_devalpomi/data/"
  shinydatawd <- "C:/workspace/eda_model/eda_devalpomi/shinypomi/shinydata/"
  rel_path <- "C:\\workspace\\eda_model\\"
  imgwd <-  str_c(rel_path,"eda_devalpomi/figure/")

}


cred <- read_yaml("credentials.yml")

if (params$server == "localhost") {
  options(
    eda.dbname = cred$dbnameeda,
    eda.host = cred$hostlocal,
    eda.password = cread$passwordlocal,
    eda.user = cred$userlocal,
    eda.port = cred$port
  )
} else {
  if (!exists("mainpass")) stop("mainpass must be provided, configure R at startup")
  chosen_host <- decrypt_string(cred$hostdistant, mainpass)
  
  test_server <- function(host) {
    status <- system2("ping", 
                      args = host, 
                      stdout = FALSE, 
                      stderr = FALSE)
    return(status == 0)
  }
  
  
  if (test_server(chosen_host)) {
    options(
      eda.dbname = cred$dbnameeda,
      eda.host = chosen_host,
      eda.password = decrypt_string(cred$passworddistant, mainpass),
      eda.user = decrypt_string(cred$userdistant, mainpass),
      eda.port = cred$port
    )
  } else {
    stop(paste("No ping to server :", chosen_host))
  } 
} 

con <- dbConnect(Postgres(),
                 dbname = getOption("eda.dbname"),
                 host = getOption("eda.host"),
                 port = getOption("eda.port"),
                 user = getOption("eda.user"),
                 password = getOption("eda.password")
)


library("sf")
# library("maptools") deprecated
library("ggmap")
library("RPostgres")
library("mapview")
library("rmapshaper")
library("glue")

library("getPass")
library("dplyr")
library("lubridate")
library("tidyr")

# library("maptools") deprecated


setGeneric("loaddb",def=function(object,...) standardGeneric("loaddb"))
setGeneric("loaddb2",def=function(object,...) standardGeneric("loaddb2"))
setGeneric("loadrdata",def=function(object,...) standardGeneric("loadrdata"))
setGeneric("import_column",def=function(object,...) standardGeneric("import_column"))
setGeneric("import_columns",def=function(object,...) standardGeneric("import_columns"))
setGeneric("pretty_table",def=function(object,...) standardGeneric("pretty_table"))
setGeneric("insert_into",def=function(object,...) standardGeneric("insert_into"))
setGeneric("display",def=function(object,...) standardGeneric("display"))
setGeneric("cumulated_dam_impact",def=function(object,...) standardGeneric("cumulated_dam_impact"))
setGeneric("cumulated_dam_impact2",def=function(object,...) standardGeneric("cumulated_dam_impact2"))
setGeneric("distance_sea",def=function(object,...) standardGeneric("distance_sea"))
setGeneric("distance_sea_fromnodes",def=function(object,...) standardGeneric("distance_sea_fromnodes"))
setGeneric("distance_source",def=function(object,...) standardGeneric("distance_source"))
setGeneric("pass_joined_column",def=function(object,...) standardGeneric("pass_joined_column"))
setGeneric("loaddb_all",def=function(object,...) standardGeneric("loaddb_all"))
setGeneric("loaddb_width",def=function(object,...) standardGeneric("loaddb_width"))
setGeneric("upstream_area",def=function(object,...) standardGeneric("upstream_area"))
setGeneric("upstream_segments",def=function(object,...) standardGeneric("upstream_segments"))
setGeneric("stream_order",def=function(object,...) standardGeneric("stream_order"))
setGeneric("bassin_area",def=function(object,...) standardGeneric("bassin_area"))
setGeneric("viewvector",def=function(object,...) standardGeneric("viewvector"))
setGeneric("calculatedensities",def=function(object,...) standardGeneric("calculatedensities"))
setGeneric("distance_upstream_between_stations",def=function(object,...) standardGeneric("distance_upstream_between_stations"))
setGeneric("map",def=function(object,...) standardGeneric("map"))
setGeneric("loadshp",def=function(object,...) standardGeneric("loadshp"))
setGeneric("decale",def=function(object,...) standardGeneric("decale"))
setGeneric("exportshape",def=function(object,...) standardGeneric("exportshape"))
setGeneric("segment_mortality",def=function(object,...) standardGeneric("segment_mortality"))
setGeneric("result_for_a_drain",def=function(object,...) standardGeneric("result_for_a_drain"))
setGeneric("turbine_mortality",def=function(object,...) standardGeneric("turbine_mortality"))
setGeneric("save_to_maria",def=function(object,...) standardGeneric("save_to_maria"))
setGeneric("silvering_stages",def=function(object,...) standardGeneric("silvering_stages"))
setGeneric("plot_categorical",def=function(object,...) standardGeneric("plot_categorical"))
setGeneric("loaddbflow",def=function(object,...) standardGeneric("loaddbflow"))


source(file.path(rel_path,"S4/BaseEda.R"))

#connection functions for sql (but look at glue_sql for replacement now)
source(file.path(rel_path,"eda2.4/R/fn_sql_0.r"))
# function to read sql code
source(file.path(rel_path,"eda2.4/R/fn_sql_readsql.R"))
source(file.path(rel_path,"S4/BaseEdaRios.R"))
source(file.path(rel_path,"S4/BaseEdaRiosRiversegments.R"))
source(file.path(rel_path,"S4/BaseEdaDams.R"))
source(file.path(rel_path,"S4/BaseEdaRiosRiversegmentsDam.R"))
source(file.path(rel_path,"S4/BaseEdaRiosRiversegmentsDbeel.R"))
source(file.path(rel_path,"S4/BaseEdaRiosRiversegmentsDbeelSilver.R"))
source(file.path(rel_path,"S4/BaseEdaRiosRiversegmentsDamTurb.R"))
# note BaseEdaRiosRiversegmentsDamTurb utilise ddatawd

# Migration flow --------------------------------------
tmigration_flow <- readRDS(file = str_c("C:/workspace/EDAdata/report2.3/data/migration_flow_temp.Rds"))
#tmigration_flow <- readRDS("C:/workspace/EDA/report2.3/data/migration_flow_temp.Rds")
#tmigration_flow <- tmigration_flow [tmigration_flow$loc%in%c("Vilaine","Elorn","Touques"),]
mf <- pivot_longer(tmigration_flow, cols = starts_with("q"), names_to = "Q", names_prefix = "q_1004_", values_to = "Percentage")
mf$Q <- as.numeric(mf$Q)
dput(mf) # export to shiny
## test graph in shiny
ggplot(mf, aes(Q, Percentage, fill = loc)) +
  geom_line(aes(color = loc)) +
  geom_point(aes(color = loc)) +
  geom_col(alpha = 0.5, data = subset(mf, loc == "Vilaine")) +
  theme_bw()

# GT6 basin shapefile --------------------------------------
# A priori plus besoin.... A envisager si de futurs développements souhaitent charger des bassins
# différents
# gt6 ne permettra pas de charger, pour utiliser ci dessous il faudra refaire les polygones à l'aide de 
# /eda_rivers/eda2.3/sql/create_gt6_basins.sql

# if( !exists("pois")) pois <- getPass(msg="main password")
# # No run --------------------------------------------------------
# con <- dbConnect(RPostgres::Postgres(),
#     dbname="eda2.3",
#     host=decrypt_string(hostdistant,pois),
#     port=5432,
#     user= decrypt_string(userdistant,pois),
#     password= decrypt_string(passworddistant,pois)
# 	)
# # zone for whole area
# gt6_basin <- read_sf(con, query=paste("select id, geom FROM dbeel_rivers.gt6_basin"))
# gt6_basin <- gt6_basin[-c(5,6),]
# # plot(st_voronoi(st_geometry(st_cast(gt6_basin, "POINT")))) marche pas
# zonew <-ms_simplify(zonew,keep=0.01,keep_shapes=TRUE)

# format(object.size(gt6_basin),units="MB") #7.6
# gt6_basin <- st_transform(st_simplify(gt6_basin), 4326) 
# gt6_basin <- ms_simplify(gt6_basin, keep=0.01,keep_shapes=TRUE) #7.6
# plot(gt6_basin)
# save(gt6_basin, file = file.path("C:/workspace/eda_model/eda_devalpomi/shinypomi/shinydata","gt6_basin.Rdata"))
# #load(file = file.path("C:/workspace/Shiny_results/GT2_data","gt6_basin.Rdata"))
# dbDisconnect(con)



#turb_rios@tablemortalitydam$prop_preserve <- rep(0.1, nrow(turb_rios@tablemortalitydam))
#load("C:/workspace/p/data/devalpomi/data/allba.Rdata")
#
# A priori les données sont chargées par loaddb rn_rna_rne_rns
#other_sat1 <- ba@data # historical data
#other_sat1$idsegment <- str_c('FR',other_sat1$id_drain)
#other_sat1$seaidsegment <- str_c('FR',other_sat1$id_drainmer)
#other_sat2 <- dbGetQuery(con, "SELECT rn.idsegment, rn.seaidsegment, pi.name as basin 
#        FROM dbeel_rivers.rn
#        JOIN  eda_gerem.pilot_basins pi ON pi.seaidsegment=rn.seaidsegment
#        WHERE name in ('Loire','Loire-Vendée','Bretagne','Loire-Bretagne');")
#sum(duplicated(other_sat$idsegment))
#table(other_sat1$idsegment %in% other_sat2$idsegment) # all true
#table(other_sat2$idsegment %in% other_sat1$idsegment) # FALSE 32022 ??? charente ?
#other_sat <- inner_join(other_sat2, other_sat1 |> select(-seaidsegment), by="idsegment") |> 
#    select(idsegment, seaidsegment, idbvia, prod_obs, prod_mod_hist, basin)

# prod_obs, prod_mod_hist
# this is for the migration scenario

# other_silver <- dbGetQuery(con, "SELECT rn.idsegment, rn.seaidsegment, pi.name as basin, nsilver, nsilver_pmax_tr, nsilver_wd 
#         FROM dbeel_rivers.rne
#         JOIN dbeel_rivers.rn ON rn.idsegment=rne.idsegment
#         JOIN  eda_gerem.pilot_basins pi ON pi.seaidsegment=rn.seaidsegment;")
# dbDisconnect(con)
# #WHERE seaidsegment in ('PT56183','SP224290','SP128132','FR118671','SP109916','SP118297','PT31034');")
# save(other_silver, file = str_c(shinydatawd, "othersilver.Rdata"))
# # note : no need to load data from salmon, they are loaded from rns in loaddb
# load(file = str_c(shinydatawd, "othersilver.Rdata"))
# load(file = str_c(ddatawd, "turb_rios_lb_chunk_turbine_mortality.Rdata")) # this is turb_rios not turb_rios_lb
# turb_rios@tablehppdbeel <- turb_rios@tablehppdbeel[!is.na(turb_rios@tablehppdbeel$idsegment), ]
# # turb_rios
# if (any(duplicated(turb_rios@tablehppdbeel$ob_id))) stop("there is an error")

# con=dbConnect(RPostgres::Postgres(),
#    dbname="eda2.3",
#    host="localhost",
#    port=5432,
#    user= userlocal,
#    password= passwordlocal)
# basins <- dbGetQuery(con, "SELECT * FROM eda_gerem.pilot_basins")
# save(basins, file = str_c("C:/workspace/eda_model/eda_devalpomi/shinypomi/shinydata", "basins.Rdata"))
# 2023 ADAPTATION A DES NOUVEAUX BV
# Loire Vendée comprends la Loire, Loire c'est juste la Loire, Bretagne c'est le reste, pour l'instant
# il y a un idsegment de la Bretagne qui est sur le bv de la Loire.

#dbExecute(con, "ALTER TABLE eda_gerem.pilot_basins add column project TEXT default 'SUDOANG'")
#dbExecute(con, "ALTER TABLE eda_gerem.pilot_basins drop constraint pilot_basins_pkey;")
#dbExecute(con, "ALTER TABLE eda_gerem.pilot_basins add constraint pilot_basins_pkey PRIMARY KEY (seaidsegment,name);")
#dbGetQuery(con, "SELECT seaidsegment, count(*) as N FROM france.rn join france.rna on rna.idsegment = rn.idsegment WHERE
#emu in ('FR_Loir') group by seaidsegment");
#dbExecute(con, "INSERT INTO eda_gerem.pilot_basins SELECT
# 'FR214925' as seaidsegment,
# 'Loire' as name ,
# 'DEVALPOMI' as project") #1 

#dbExecute(con, "INSERT INTO eda_gerem.pilot_basins 
#         SELECT distinct on (seaidsegment) seaidsegment, 'Loire-Vendée' as name ,
#        'DEVALPOMI' as project FROM france.rn 
#         JOIN france.rna on rna.idsegment = rn.idsegment
#         WHERE emu in ('FR_Loir') and seaidsegment != 'FR214925'",
#        ) # 52
#dbExecute(con, "INSERT INTO eda_gerem.pilot_basins 
#                SELECT distinct on (seaidsegment) seaidsegment, 'Bretagne' as name ,
#                'DEVALPOMI' as project FROM france.rn 
#                JOIN france.rna on rna.idsegment = rn.idsegment
#                WHERE emu in ('FR_Bret') and seaidsegment != 'FR214925'"
#        ) # 266
#dbExecute(con, "INSERT INTO eda_gerem.pilot_basins 
#                SELECT 'FR214925', 'Loire-Vendée' as name ,
#                'DEVALPOMI' as project "
#        ) # 1
#dbExecute(con, "INSERT INTO eda_gerem.pilot_basins 
#                SELECT distinct on (seaidsegment) seaidsegment, 'Loire-Bretagne' as name ,
#                'DEVALPOMI' as project FROM france.rn 
#                JOIN france.rna on rna.idsegment = rn.idsegment
#                WHERE emu in ('FR_Bret','FR_Loir') "
#        ) # 319
# correction des segments sur la Seine
#dbExecute(con,
#"WITH wrongidsegment AS (
#SELECT DISTINCT p.seaidsegment FROM france.rn_rna r join 
#eda_gerem.pilot_basins p ON  r.seaidsegment=p.seaidsegment
#WHERE p.name='Loire-Bretagne'
#AND emu='FR_Sein')
#
#DELETE FROM eda_gerem.pilot_basins WHERE seaidsegment IN 
#(SELECT seaidsegment FROM wrongidsegment);")
# basins |> group_by(name)|>tally()
# A tibble: 11 x 2
#name               n
#<chr>          <int>
#    1 Adour              1
#2 Bretagne         266
#3 Guadalquivir       1
#4 Guadiaro           1
#5 Loire              1
#6 Loire-Bretagne   319
#7 Loire-Vendée      53
#8 Minho              1
#9 Mondego            1
#10 Oria              1
#11 Ter               1

# we save this because it will be changed and restored

# -----------------end not run---------------------------------

# -------------------------- RELAUNCH FROM HERE ----------------------------------------


load(file = str_c("C:/workspace/eda_model/eda_devalpomi/shinypomi/shinydata/", "basins.Rdata"))
load(file = str_c("C:/workspace/eda_model/eda_devalpomi/shinypomi/shinydata/", "othersilver.Rdata"))
load(file = str_c("C:/workspace/eda_model/eda_devalpomi/data/","turb_rios_lb_chunk_turbine_mortality.Rdata")) # this is turb_rios not turb_rios_lb
turb_rios@tablehppdbeel <- turb_rios@tablehppdbeel[!is.na(turb_rios@tablehppdbeel$idsegment),]
current_nsilver <- turb_rios@data$nsilver 
prod_mod_actu0 <-  turb_rios@data$prod_mod_actu 	
turb_rios0 <- turb_rios
tmigration_flow <- readRDS(file = str_c("C:/workspace/EDAdata/report2.3/data/migration_flow_temp.Rds"))
tmigration_flow <- tmigration_flow[tmigration_flow$loc %in% c("Vilaine","Elorn","Touques","Loire"),]
smigration_flow <- data.frame(
  "loc" = "Constant (salmo)", 
  "q_0305_10" = 1 / 9, 
  "q_0305_20" = 1 / 9, 
  "q_0305_30" = 1 / 9, 
  "q_0305_40" = 1 / 9,
  "q_0305_50" = 1 / 9, 
  "q_0305_60" = 1 / 9, 
  "q_0305_70" = 1 / 9, 
  "q_0305_80" = 1 / 9, 
  "q_0305_90" = 1 / 9
)

  
if (!exists("mainpass")) stop("mainpass must be provided, configure R at startup")
cred <- read_yaml("credentials.yml")
options(
  eda.dbname = cred$dbnameeda,
  eda.host = decrypt_string(cred$hostdistant, mainpass),
  eda.password = decrypt_string(cred$passworddistant, mainpass),
  eda.user = decrypt_string(cred$userdistant, mainpass),
  eda.port = cred$port
)

con <- dbConnect(Postgres(),
                 dbname = getOption("eda.dbname"),
                 host = getOption("eda.host"),
                 port = getOption("eda.port"),
                 user = getOption("eda.user"),
                 password = getOption("eda.password")
)

shiny_deval_list <- list()
first_run <- TRUE #
# Currently I've only done Adour

for (species. in c("eel", "sat")) {
  shiny_deval_list[[species.]] <- list()
  cat("species :", species., "\n")
  for (basin. in c("Loire-Bretagne")) { #  ...,"Loire-Vendée","Bretagne","Loire-Bretagne")
    first_run_species_basin <- TRUE
    seaidsegment. <- subset(basins, name == basin.)$seaidsegment
    shiny_deval_list[[species.]][[basin.]] <- list()
    cat("...basin :",basin.,"\n")
    shiny_deval_list[[species.]][[basin.]][["seaidsegment"]] <- seaidsegment.
    # les bassins français ont un débit réservé de 10 % du module
    if (basin. %in% c("Adour","Loire","Loire-Vendée","Bretagne","Loire-Bretagne")) {
      turb_rios0@tablemortalitydam$prop_preserve <- rep(0.1, nrow(turb_rios0@tablemortalitydam))
    } else {
      turb_rios0@tablemortalitydam$prop_preserve <- rep(0, nrow(turb_rios0@tablemortalitydam))
    }
	cat("loading bv layer \n")
     query <-
      glue_sql(
        "SELECT idsegment, st_simplify(geom, 1000) as geom FROM dbeel_rivers.rn_rna
					WHERE seaidsegment IN ({seaidsegment*})",
        .con = con
      )
    bv_layer <- read_sf(con, query = query)
    bv_layer <- st_transform(bv_layer,4326)
    bv_layer <- rmapshaper::ms_simplify(bv_layer, keep = 0.01)
    # saveRDS(bv_layer, file= file.path("C:/workspace/Shiny_results/GT2_data",str_c(basin.,".rds")))
    shiny_deval_list[[species.]][[basin.]][["bv_layer"]] <- bv_layer
    
    if (species. == "eel") repartition.. <- c("Current", "Transport", "Pristine")
    if (species. == "sat") repartition.. <- c("Current", "Pristine")
    
    for (repartition. in repartition..) {
      cat("......repartition :",repartition.,"\n")
      shiny_deval_list[[species.]][[basin.]][[repartition.]] <- list()
      if (repartition. == "Current") {
        if (species. == "eel") {
        # do nothing			 
        } else {
        # prod_mod_actu in the method	
          turb_rios0@data$prod_mod_actu <- prod_mod_actu0 	
        }
      } else if (repartition. == "Transport") {
        if (species. == "eel") {
          new_silver <- other_silver |> filter(basin == basin.) |> inner_join(turb_rios0@data |> select(idsegment))
          indexns = match(new_silver$idsegment, turb_rios0@data$idsegment)
          
          if (any(is.na(indexns))) stop("Missing values in new_silver")
          turb_rios0@data$nsilver[indexns] <-  new_silver |>  pull(nsilver_pmax_tr)
        } else if (species. == "sat") {
          # using prod_mod_obs loaded by loaddb
          # the data have been saved to rns using the test_shiny_server_sat.qmd
          stop("Should not be used")
        }
      } else if (repartition. == "Pristine") {
        if (species. == "eel") {
          # This will replace "nsilver" column by pristine "nsilver_wd" estimates
          new_nilver <- other_silver |> 
            filter(basin == basin.) |> 
            inner_join(turb_rios0@data |> select(idsegment))
          indexns = match(new_nilver$idsegment, turb_rios0@data$idsegment)
          if (any(is.na(indexns))) stop("Missing values in new_silver")
          turb_rios0@data$nsilver[indexns] <- new_silver	|> pull(nsilver_wd)
        } else {
          turb_rios0@data$prod_mod_actu <- turb_rios0@data$prod_mod_hist
        }
      } else {
        warning("Undefined value ")
      }
      if (species. == "eel") migration.. <- c("Loire",
                                              "Elorn",
                                              "Touques",
                                              "Vilaine") else
        migration.. <- "Constant (salmo)"
      for (migration. in migration..) {	
        cat(".........migration :",migration.,"\n")
        shiny_deval_list[[species.]][[basin.]][[repartition.]][[migration.]] <- list()
        for (model_missing. in c(FALSE, TRUE)) {
          cat("............model missing :",model_missing.,"\n")
          # this will test missing values for basins, using default...
          # TODO check how to collect default values for all basins
          shiny_deval_list[[species.]][[basin.]][[repartition.]][[migration.]][[as.character(model_missing.)]] <- list()
          if (model_missing. == FALSE) {
            default_mortality. = NULL
          } else {
            # on applique les mortalités par défaut de Loire bretagne
            load(file = str_c(ddatawd,"default_mortality_",species.,"_FR_Bret_FR_Loir",".Rdata"))
            default_mortality. <- default_mortality
            # les mortalités par défaut en LB sont supérieures à celles de l'Adour (eel)
#          mortality_q_1004_10 mortality_q_1004_20 mortality_q_1004_30 mortality_q_1004_40 
#          0.17966209          0.20984987          0.22409584          0.22035590 
#          mortality_q_1004_50 mortality_q_1004_60 mortality_q_1004_70 mortality_q_1004_80 
#          0.21244325          0.19857112          0.18182151          0.15917093 
#          mortality_q_1004_90 mortality_q_1004_95 mortality_q_1004_99 
#          0.12651339          0.10619762          0.07286619 
            
#          default_mortality. <- c(
#              mortality_q_1004_10 = 0.12, 
#              mortality_q_1004_20 = 0.13, 
#              mortality_q_1004_30 = 0.13, 
#              mortality_q_1004_40 = 0.13, 
#              mortality_q_1004_50 = 0.12,
#              mortality_q_1004_60 = 0.11,
#              mortality_q_1004_70 = 0.10,
#              mortality_q_1004_80 = 0.08,
#              mortality_q_1004_90 = 0.06,
#              mortality_q_1004_95 = 0.05,
#              mortality_q_1004_99 = 0.04)
          }
          # Main calculation !!!
          turb_rios <- segment_mortality(
            object = turb_rios0,
            seaidsegment = seaidsegment.,
            migrationflow = switch(species.,
              "eel" = tmigration_flow[tmigration_flow$loc == migration., ],
              "sat" = smigration_flow[smigration_flow$loc == migration., ]
            ),
            default_mortality = default_mortality.,
            year = 2023,
            species = species.
          )
          # list_sauv as saved by S4 method in BaseEdaRiosRiversegmentsDam
          load(str_c(ddatawd, "/list_sauv", "FR_Bret_FR_Loir_", species., ".Rdata"))
          
          # this dataset is created by segment_mortality
          if (first_run) {
            # I just need to save this once !
            first_run <- FALSE
            # here I add constant parts
            query <- glue_sql("SELECT op_id, the_geom FROM montepomi.view_dbeel_hpp ", .con = con)
            hpp_layer <- read_sf(con, query = query)
            hpp_layer <- st_transform(hpp_layer, 4326)
            shiny_deval_list[["hpp_layer"]] <- hpp_layer
          } # end if first run.
          
          if (first_run_species_basin) {
            first_run_species_basin <- FALSE
            shiny_deval_list[[species.]][[basin.]][["datadam"]] <- turb_rios@datadam
            #shiny_deval_list[[species.]][[basin.]][["tableflow"]] <- turb_rios@tableflow ## not used
            #shiny_deval_list[[species.]][[basin.]][["tableturbinedbeel"]] <- turb_rios@tableturbinedbeel # not used
            shiny_deval_list[[species.]][[basin.]][["tablehppdbeel"]] <- turb_rios@tablehppdbeel
          }
          # Here I add changing parts
          shiny_deval_list[[species.]][[basin.]][[repartition.]][[migration.]][[as.character(model_missing.)]][["tablemortalityturbine"]] <-
              turb_rios@tablemortalityturbine	
          shiny_deval_list[[species.]][[basin.]][[repartition.]][[migration.]][[as.character(model_missing.)]][["tablemortalitydam"]] <-
              turb_rios@tablemortalitydam
          shiny_deval_list[[species.]][[basin.]][[repartition.]][[migration.]][[as.character(model_missing.)]][["default_mortality"]] <-
              default_mortality.
          shiny_deval_list[[species.]][[basin.]][[repartition.]][[migration.]][[as.character(model_missing.)]][["data"]] <-
              turb_rios@data
          shiny_deval_list[[species.]][[basin.]][[repartition.]][[migration.]][[as.character(model_missing.)]][["main_results"]] <-
              list_sauv
        } # end loop model missing ---------
        
      } # end for migration loop ---------
      
      turb_rios0@data$nsilver <- 	current_nsilver
      turb_rios0@data$prod_mod_actu <- 	prod_mod_actu0
      
    } # end for repartition. loop ----------------
    
  } # end for basin. loop ----------------
  
}# end for species. loop ----------------
save(shiny_deval_list, file = str_c("C:/workspace/eda_model/eda_devalpomi/shinypomi/shinydata/", "shiny_deval_list.Rdata"))
#dbDisconnect(con)

load(file = str_c("C:/workspace/eda_model/eda_devalpomi/shinypomi/shinydata/", "shiny_deval_list1.Rdata"))
for (species. in c("eel", "sat")) {
  for (basin. in "Loire-Bretagne") { # ("Loire","Loire-Vendée","Bretagne",
    bv_layer <- shiny_deval_list[[species.]][[basin.]][["bv_layer"]]
    bv_layer <- rmapshaper::ms_simplify(bv_layer, keep = 0.01)
    # saveRDS(bv_layer, file= file.path("C:/workspace/Shiny_results/GT2_data",str_c(basin.,".rds")))
    shiny_deval_list[[species.]][[basin.]][["bv_layer"]] <- bv_layer
  }
} # there is almost no gain in size. The load time is linked to  the number of segments
save(shiny_deval_list, 
     file = str_c("C:/workspace/eda_model/eda_devalpomi/shinypomi/shinydata/", "shiny_deval_list.Rdata"))

# Bv_layer is created during the loading of map method
# nrow(shiny_deval_list$eel$`Loire-Bretagne`$bv_layer) # 50209 i think it's the vendee basins...
# index <- shiny_deval_list$eel$`Loire-Bretagne`$bv_layer$idsegment %in% shiny_deval_list$eel$`Loire-Bretagne`$Current$Vilaine$`FALSE`$data$idsegment
# shiny_deval_list$eel$`Loire-Bretagne`$bv_layer <- shiny_deval_list$eel$`Loire-Bretagne`$bv_layer[index, ]
# index <- shiny_deval_list$sat$`Loire-Bretagne`$bv_layer$idsegment %in% shiny_deval_list$sat$`Loire-Bretagne`$Current$"Constant (salmo)"$`FALSE`$data$idsegment
# shiny_deval_list$sat$`Loire-Bretagne`$bv_layer <- shiny_deval_list$sat$`Loire-Bretagne`$bv_layer[index, ]
# sum(index) # 34196
# save(shiny_deval_list, 
#      file = str_c("C:/workspace/eda_model/eda_devalpomi/shinypomi/shinydata/", "shiny_deval_list_min.Rdata"))


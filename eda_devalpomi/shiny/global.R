
getusername <- function() {
  name <- Sys.info()[["user"]]
  return(name)
}
if (getusername() == "marion.legrand") {
  eda_model_path <- "D:/Documents/Workspace_eclipse/eda_model"
  montepomi_path <- "D:/Documents/Workspace_eclipse/montepomi"
  
} else {
  eda_model_path <- "C:/workspace/eda_model"
  montepomi_path <- "C:/workspace/montepomi"
}
shiny_path <- file.path(eda_model_path, "eda_devalpomi/shiny")
ddatawd <- file.path(eda_model_path, "eda_devalpomi/shiny/data")
setwd(shiny_path)

# ---------------------
# load packages
# ---------------------


library(shiny)
#options(shiny.trace=TRUE)
library(bslib)
library(shinyjs)
library(shinyFiles)
library(DT)

library(sf) # st_join
library(leaflet)
library(leaflet.extras)
library(leafem)
library(leafpop)
library(mapview)
library(bsicons)

library(dplyr)
library(tidyr)
library(lubridate)
library(plotly)
library(histoslider)
library(rlang)

library(ggplot2)
library(ggdark) # devtools::install_github("nsgrantham/ggdark")

library(stringi) # stri_trans_general 
library(stringr)


#library(chiflights22)
#library(shinythemes) 
#library(shinyWidgets) 
#library(shinycssloaders)
#library(rhandsontable)
#library(plotly)
#library(tidyverse)
#library(shinyalert)
#library(xlsx)
#library(leaflet.extras2)
#library(XML)
#library(RCurl)
# mapviewOptions(fgb = FALSE) # this allows leafm but slows down 
#library(RPostgreSQL)
#library(png)
#library(purrr)
#library(shinyBS)
#library(wesanderson)
#library(emayili)
#library(curl)
#library(pool)

 


options(shiny.fullstacktrace = TRUE)

# colors ---------------------


bleu_EV <- "#00218f"
turquoise_EV <- "#00C9C4"
orange_EV <- "#ff7557"
jaune_EV <- "#ffb428"
bleu_EVf <- "#001350"
jaune_EVf <- "#AD7000"
orange_EVf <- "#b2513c"
bleu_clair_EV <- "#33b5ff"
turquoise_EVf <- "#007873"

PRIMARY <- bleu_EV
SECONDARY <- jaune_EV
SUCCESS <- turquoise_EV
DANGER <- orange_EV
WARNING <- orange_EVf

SLIDER_HEIGHT <- 150

# R scripts ---------------------



# devalpomi
source("functions/d_mapview.R")
source("functions/d_table.R")
source("functions/d_plotly.R")
source("functions/d_filter.R")
source("functions/d_summarize_devalpomi.R")
source("functions/tooltip_content.R")
source("functions/helper_model_functions.R")
# montepomi
# here I'm reusing the function from m_mapview_dam
# because the id order will be similar to the one in the mapview
source("functions/m_mapview.R")
source("functions/m_mapview_dam.R")
# modules server 

source("ui/ui_mont1.R")
source("ui/ui_mont2.R")
source("ui/ui_mont3.R")
# additional UI (not in modules)

# chargement des méthodes montepomi / devalpomi (pour les cumulated_dam_impact2)
ddatawd <- file.path(eda_model_path,"eda_devalpomi/shiny/data")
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


#connection functions for sql (but look at glue_sql for replacement now)
source(file.path(eda_model_path,"S4/BaseEda.R"))
source(file.path(eda_model_path,"eda2.4/R/fn_sql_0.r"))
# function to read sql code
source(file.path(eda_model_path,"eda2.4/R/fn_sql_readsql.R"))
source(file.path(eda_model_path,"S4/BaseEdaRios.R"))
source(file.path(eda_model_path,"S4/BaseEdaRiosRiversegments.R"))
source(file.path(eda_model_path,"S4/BaseEdaDams.R"))
source(file.path(eda_model_path,"S4/BaseEdaRiosRiversegmentsDam.R"))
source(file.path(eda_model_path,"S4/BaseEdaRiosRiversegmentsDbeel.R"))
source(file.path(eda_model_path,"S4/BaseEdaRiosRiversegmentsDbeelSilver.R"))
source(file.path(eda_model_path,"S4/BaseEdaRiosRiversegmentsDamTurb.R"))


# TODO generate basins


source("ui/sidebar_acc.R")
if (! exists("shiny_deval_list")) load("data/shiny_deval_list.Rdata") # shiny_deval_list


# data ---------------------


# These are scenario for migration flow (mf), using a calcareous river with constant flow, 
# one of intermediate size and a large river (where the eel migrate at high flow)
# the Q 10 ...99 are quantile flows
mf <- structure(list(
        loc = c(rep("Elorn", 11), rep("Touques",11),
            rep("Vilaine",11),    rep("Constant (salmo)", 11)), 
        Q = rep(c(10, 20, 30, 40, 50, 60, 
                70, 80, 90, 95, 99),4), 
        Percentage = c(0.00430443958139162, 
            0.00604734932716778, 0.0143397750535371, 0.0330837169441116, 
            0.0717291278873158, 0.13653549320256, 0.205510846281183, 0.221218818805633, 
            0.166668494927207, 0.0949111731920005, 0.045650764797893, 0.0472768512202986, 
            0.0599200062539462, 0.117970851980464, 0.187925740464757, 0.217588441154148, 
            0.175545840710954, 0.10482612534716, 0.0517480566922542, 0.0231500017781991, 
            0.00989813408458688, 0.00414995031323107, 0.00153382436453426, 
            0.00216936170739087, 0.00521279872676893, 0.0124084989066049, 
            0.0288863484835555, 0.0638951299985637, 0.126642305991572, 0.204086689576227, 
            0.239975744609087, 0.196546722127855, 0.118642575507842,
            rep(1/11,11))), row.names = c(NA, 
        -44L), class = c("tbl_df", "tbl", "data.frame"))

calculation_code_table <- structure(list(`type calculation` = c("Full", "Suplementary assumptions", 
            "Missing equipment flow per turbine", "Missing number of blades (Kaplan)", 
            "Missing equipement flow", "Missing diameter Kaplan (N Q)", "Missing diameter Kaplan (Q)", 
            "Missing height", "Missing diameter Francis", "Mortality calculation used", 
            "Smolt Kaplan", "Smolt & eel Francis", "Smolt Pelton and VLH", 
            "Eel Kaplan (QND)", "Eel Kaplan (QN)", "Eel Kaplan (ND)", "Eel Pelton and VLH", "Average kaplan", "Average francis",
            "Average all", "grid"), code = c("1", "2", "2_1", "2_2", "2_3", 
            "2_4", "2_5", "2_6", "2_7", "3", "3_1", "3_2", "3_3", "3_4", 
            "3_5", "3_7", "3_8", "4_1", "4_2", "4_3", "5"), description = c("All data required to calculate mortalities are there", 
            "See category below", "Assumption the turbines have equal flow and turbine flow missing is replaced by hpp max turbine flow", 
            "If the number of blades is not there suppose it's 4", "Devalpomi, auto consumption mean equiment flow, other dams (connected to grid) 75% of the module. (Not used currently)", 
            "Calculation of turbine diameter (From Rotation speed and Q) Gomes and Larinier, 2008", 
            "Calculation of turbine diameter (From Q)  Gomes and Larinier, 2008", 
            "Dam_height (not present in HPP table => collected at dam level)", 
            "Diameter francis (See Briand et al., 2015)", NA, "3_1 Bosc_Larinier_2000", 
            "3_2 Larinier_Dartiguelongue_1989 or \"Larinier_Travade_2002\"", 
            "3_3 Default for Pelton or VLH", "3_4 =  QND  Eel mortalities Gomes and larinier 2008", 
            "3_5 =  QN  Eel mortalities Gomes and larinier 2008", "3_7 =  ND  Eel mortalities Gomes and larinier 2008", 
            "3_8 =  Taux de mortalite pour les Pelton ou Ichtyocompatibles",      
            "4_1 = We don't have enough turbines characteristics but we know it's a kaplan, we use the average value of kaplan turbine mortality",
            "4_2 = We don't have enough turbines characteristics but we know it's a francis, we use the average value of francis turbine mortality",
            "4_3 = The type of turbine is not known, we use the average mortality of all types of turbines." ,
            "A grid protects the intake")), row.names = c(NA, -21L), class = c("tbl_df", 
        "tbl", "data.frame"))

# montepomi dataset 
# TODO calculate values dynamically
vals <- list(
  "surface_actuelle"="1000ha",
  "surface_pristine" = "20000ha",
  "pourcent_surface"="26%",
  "Njuv_actuel"= 10000,
  "Njuv_pristine"= 20000,
  "pourcent_juv"="50%",
  "pourcent_passe"="2%")
# TODO see how to load this dynamically at initialisation




load(file = file.path(eda_model_path, "eda_devalpomi", "data", "dataset.Rdata"))
load(file = file.path(ddatawd, "dam_rios.Rdata"))
load(file = file.path(ddatawd,"dam_rios_shp.Rdata")) # TODO check if can be simplified
load(file = file.path(ddatawd, "result_per_dam.Rdata")) # for rank 1 2 3 individual effect of the most important dams
load(file.path(ddatawd, "rn.Rdata")) # rn
load(file = file.path(ddatawd, "rrp.Rdata")) # predictions of height

# chargement de tous les ouvrages



resinit <- fn_dataset_model_basin_scenario(
  .sub_basin = NULL, # TODO possibly limit the subbasins here later
  .tab_scenario = NULL,
  .var = params$var,
  .dam_rios = dam_rios,
  .rrp = rrp
)
rivers <- resinit$dataset
# results for plot
dam_riosr <- resinit$dam_rioss
dam_riosr@datadam <-  left_join(resinit$dam_rioss@datadam,
                                result_per_dam |> select(ob_id,rank_dist,perc_flow,rank, delta),
                                join_by(ob_id)) |> rename(size = delta)
# see in create_dam_layer, currently only selected is_latest_period in datadam
dam_layer <- create_dam_layer(
  dam_rios_sub. = dam_riosr,
  dam_rios_shp. = dam_rios_shp,
  size = TRUE)

# TODO check if this is correct, or I could do something better
dam_data <- dam_layer |>
  sf::st_drop_geometry() |>
  select( -hpred, -googlemapscoods, -source_h_chute)
# Path to save folder


folder_save_root <- file.path(ddatawd, "shinydata")
dir.create(folder_save_root, showWarnings = FALSE)


# for spinners color to match global color
options(spinner.color="#92d050") # "#2eb9ce"

## icon por maps
#mapIcon <- makeIcon("www/images/mapIcon.png", iconWidth = 24, iconHeight =32)

load(file.path(ddatawd, "ui_mont_listbasins.Rdata"))

CHOICES <- list(
  espece = c(        
    "Anguille Europeenne" = "eel",
    "Saumon Atlantique" = "sat",
    "Grand Alose" = "ala",
    "Lamproie Marine" = "lpm"
  ),
  bassin = c("Tous" ="",ui_mont_listbasins), # list de bassins nommés, voir build/build_data_for_shiny_montepomi.R
  migration = c(        
    "Vilaine",
    "Elorn",
    "Touques",     
    "Constant (salmo)"
  ),
  repartition = c(
    "Current",
    "Pristine",
    "Transport"
  ),
  ouvrages_potentiels =
    c("FALSE","TRUE")
)


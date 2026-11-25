

# ---------------------
# load packages
# ---------------------


library(shiny)
#options(shiny.trace=TRUE)
library(bslib)
library(shinyjs)
library(shinyFiles)
library(shinybusy)
library(DT)

library(sf) # st_join
library(leaflet)
library(leaflet.extras)

library(mapview)
library(leafpop) # popupTable
library(bsicons)

library(dplyr)
library(tidyr)
library(lubridate)
library(plotly)
library(histoslider)
library(rlang)

library(ggplot2)
library(ggdark) # pak::pak("nsgrantham/ggdark") devtools::install_github("nsgrantham/ggdark")

library(stringi) # stri_trans_general 
library(stringr)
# Necessary for fn_dataset_model_basin_scenario
library(DBI)
library(RPostgres)
library(glue)
# Bayesian preditions
library(cmdstanr) # C:\Users\cedric.briand\AppData\Local\R\win-library\
library(brms)             # Bayesian modeling through Stan
library(tidybayes)        # Manipulate Stan objects in a tidy way
# Markdown report
library(rmarkdown)
library(yaml)


#library(leafem)
#library(leafpop)
#library(chiflights22)
#library(shinythemes) 
# 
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

# functions

# loading all files in functions/
lff <- list.files("R",pattern="*.R$", full.names=TRUE, 
                  ignore.case=TRUE)
sapply(lff,source,.GlobalEnv)

# modules server 



# Basins (and sidebar)
# require prior loading of both ui_mont_listbasins and CHOICES
# ui_mont_listbasins is a named vector Aber="FR200308", Alagnon="FR232538"...
load(file.path(ddatawd, "ui_mont_listbasins.Rdata"))
# grands ensembles Loire, Bretagne, Cotiers vendeens (#96), from the seaidsegment
# of eda_gerem.pilot_basins
load(file.path(ddatawd, "basins.Rdata")) # basins
GRANDS_ENSEMBLES <- d_grands_ensembles(basins)
# grands ensembles not usable in montepomi (all except the Loire)
DEVAL_ONLY_BASINS <- d_deval_only_basins(GRANDS_ENSEMBLES, ui_mont_listbasins)
MSG_DEVAL_ONLY_BASIN <- sprintf(
  "Grands ensembles %s : disponibles seulement dans devalpomi, choisir un sous-bassin pour montepomi",
  paste(d_basin_label(DEVAL_ONLY_BASINS, d_basin_choices(GRANDS_ENSEMBLES, ui_mont_listbasins)))
)
CHOICES <- list(
  espece = c(
    "Saumon Atlantique" = "sat",
    "Anguille Europeenne" = "eel",
    "Grande Alose" = "ala",
    "Lamproie Marine" = "lpm"
  ),
  # "Tous", then grands ensembles and sub basins (optgroups in the menu, #96), the sub
  # basins come from build/build_data_for_shiny_montepomi.R
  bassin = d_basin_choices(GRANDS_ENSEMBLES, ui_mont_listbasins),
  migration = c(
    "Touques",
    "Loire",
    "Elorn",
    "Vilaine",
    "Constant (salmo)" # Touques > Vilaine = increasing flows 
  ),
  repartition = c(
    "Current",
    "Pristine",
    "Transport"
  ),
  ouvrages_potentiels =
    c("FALSE","TRUE")
)
# loaded before the sidebar, which needs the valid devalpomi combinations
if (! exists("shiny_deval_list")) load("shinydata/shiny_deval_list.Rdata") # shiny_deval_list
# repartition and migration available in devalpomi for each species (#93)
DEVAL_CHOICES <- d_valid_choices(shiny_deval_list, choices = CHOICES)
# segments of the devalpomi area with their outlet to the sea, used to find the
# segments of the grands ensembles (#96), identical in all the scenarios
DEVAL_SEGMENTS <- local({
  sp <- names(DEVAL_CHOICES)[1]
  ldeval <- shiny_deval_list[[sp]][["Loire-Bretagne"]][[DEVAL_CHOICES[[sp]]$repartition[1]]][[DEVAL_CHOICES[[sp]]$migration[1]]][["FALSE"]]
  ldeval$data[, c("idsegment", "seaidsegment")]
})
source("ui/sidebar_acc.R")

lui <- list.files("ui",pattern="*.R$", full.names=TRUE,
                  ignore.case=TRUE)
sapply(lui,source,.GlobalEnv)


# devalpomi
ouvrages <- d_filter_select_input(input =list(
  selectize_espece = CHOICES[["espece"]][1],
  # selectize_secteur = CHOICES[["secteur"]][1],
  selectize_repartition = CHOICES[["repartition"]][1],
  selectize_migration = CHOICES[["migration"]][1],
  selectize_ouvrages_potentiels = CHOICES[["ouvrages_potentiels"]][1]),
  ldeval_origin = shiny_deval_list)$tablemortalitydam


# chargement des methodes montepomi / devalpomi (pour les cumulated_dam_impact2)
options(warn = -1)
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

options(warn = 0)




# data ---------------------


# These are scenario for migration flow (mf), using a calcareous river with constant flow, 
# one of intermediate size and a large river (where the eel migrate at high flow)
# the Q 10 ...99 are quantile flows
mf <- structure(list(
  loc = c("Elorn", "Elorn", "Elorn", "Elorn", "Elorn", 
          "Elorn", "Elorn", "Elorn", "Elorn", "Elorn", "Elorn", "Loire", 
          "Loire", "Loire", "Loire", "Loire", "Loire", "Loire", "Loire", 
          "Loire", "Loire", "Loire", "Touques", "Touques", "Touques", "Touques", 
          "Touques", "Touques", "Touques", "Touques", "Touques", "Touques", 
          "Touques", "Vilaine", "Vilaine", "Vilaine", "Vilaine", "Vilaine", 
          "Vilaine", "Vilaine", "Vilaine", "Vilaine", "Vilaine", "Vilaine",
          "Constant (salmo)", "Constant (salmo)", "Constant (salmo)",
          "Constant (salmo)", "Constant (salmo)", "Constant (salmo)",
          "Constant (salmo)", "Constant (salmo)", "Constant (salmo)",
          "Constant (salmo)", "Constant (salmo)"),
  Q = c(10, 20, 30, 40, 50, 60, 70, 80, 90, 95, 99, 10, 20, 
        30, 40, 50, 60, 70, 80, 90, 95, 99, 10, 20, 30, 40, 50, 60, 70, 
        80, 90, 95, 99, 10, 20, 30, 40, 50, 60, 70, 80, 90, 95, 99,
        10, 20, 30, 40, 50, 60, 70, 80, 90, 95, 99), 
  Percentage = c(0.00401679558916841, 0.00575419178303277, 
                 0.0138084422617154, 0.0322581773941308, 0.070852813182783, 
                 0.136548669238365, 0.207340015216444, 0.223477974173181, 
                 0.167202584451299, 0.0940836260162527, 0.0446567106936282, 
                 0.0104717029890711, 0.014766741171517, 0.0343517635590582, 
                 0.0747453706865428, 0.141372998197267, 0.20817038926888, 
                 0.216032130504444, 0.156260501224406, 0.0859879465204347, 
                 0.0403380643674391, 0.0175023915109413, 0.0455205604715679, 
                 0.0589719868096651, 0.117641227511524, 0.18940527749664, 
                 0.22020364302662, 0.176873449763634, 0.10451058132504, 0.0509366317561398, 
                 0.0224972657397308, 0.00950205679705299, 0.00393731930238448, 
                 0.00141194060915135, 0.00203556775689049, 0.0049478122605122, 
                 0.0119174832792904, 0.0280858140648726, 0.0629210076746021, 
                 0.126268010008392, 0.205417245966196, 0.242170819237541, 
                 0.197180540472179, 0.117643758670372, 1/9, 1/9, 1/9, 1/9,
                 1/9, 1/9, 1/9, 1/9, 1/9, 1/9, 1/9)), 
  row.names = c(NA, -55L), 
  class = c("tbl_df", "tbl", "data.frame"))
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

load(file = file.path(ddatawd, "dam_rios.Rdata"))
load(file = file.path(ddatawd,"dam_rios_shp.Rdata")) # TODO check if can be simplified
#this one is generated in individual_dam_effect.qmd
load(file = file.path(ddatawd, "result_per_dam_sp.Rdata")) # for rank 1 2 3 individual effect of the most important dams
# TODO other species
load(file.path(ddatawd, "rn.Rdata")) # rn
load(file = file.path(ddatawd, "rrp.Rdata")) # predictions of height
# idsegment of each sub basin, to find the sub basin from the dams selected in scenario
# generated in build/build_ui_mont_basin_segments.R
# river, distance to the sea and order of the dams in the scenario table (#81)
load(file.path(ddatawd, "rna.Rdata")) # rna
dam_river_order <- m_build_dam_river_order(dam_rios, dam_rios_shp, rna, ui_mont_listbasins)
if (file.exists(file.path(ddatawd, "ui_mont_basin_segments.Rdata"))) {
  load(file = file.path(ddatawd, "ui_mont_basin_segments.Rdata")) # ui_mont_basin_segments
} else {
  warning("ui_mont_basin_segments.Rdata missing, run build/build_ui_mont_basin_segments.R")
  ui_mont_basin_segments <- NULL
}
# There is just one model habitat
model_habitat <- readRDS(file.path(ddatawd, "model_beta_bayesmprior3slope3.rds"))
# chargement de tous les ouvrages



# Path to save folder


folder_save_root <- file.path(ddatawd, "userdata")
dir.create(folder_save_root, showWarnings = FALSE)


# for spinners color to match global color
options(spinner.color="#92d050") # "#2eb9ce"

## icon por maps
#mapIcon <- makeIcon("www/images/mapIcon.png", iconWidth = 24, iconHeight =32)

# connection options
# 


serveur_postgres <- "distant" # you can change this to "localhost"
# the yaml is located at the root of the eda_model
cred <- read_yaml("../../credentials.yml")



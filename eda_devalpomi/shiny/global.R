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


#source("appParts.R")
#source("startupMessage.R")
# devalpomi
source("functions/d_mapview.R")
source("functions/d_table.R")
source("functions/d_plotly.R")
source("functions/d_filter.R")
source("functions/d_summarize_devalpomi.R")
source("functions/tooltip_content.R")
# montepomi
# here I'm reusing the function from m_mapview_dam
# because the id order will be similar to the one in the mapview
source("functions/m_mapview.R")
source("functions/m_mapview_dam.R")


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

# montepomi dataset #TODO load dynamically at launch


load(file = file.path(ddatawd, "newpred.Rdata"))
load(file = file.path(ddatawd,"resinit.Rdata"))
load(file = file.path(ddatawd,"dam_rios_shp.Rdata")) 
rivers <- resinit$dataset
layer <- create_dam_layer(
    dam_rios_sub. = resinit$dam_rioss,
    dam_rios_shp. = dam_rios_shp
)
dam_data <- layer |>
    sf::st_drop_geometry() |>
    select( -hpred, -googlemapscoods, -source_h_chute)


# newpredallzero, newpredinit resinit
load(file.path(ddatawd, "rn.Rdata")) # rn


# for spinners color to match global color
options(spinner.color="#92d050") # "#2eb9ce"

## icon por maps
#mapIcon <- makeIcon("www/images/mapIcon.png", iconWidth = 24, iconHeight =32)

# ---------------------
# load packages
# ---------------------

library(shiny)
#options(shiny.trace=TRUE)
library(shiny)
library(bslib)
library(dplyr)
library(lubridate)
library(plotly)
library(chiflights22)
library(histoslider)
library(rlang)
#library(shinyjs)
#library(shinythemes) 
#library(leaflet)
#library(ggplot2)
#library(shinyWidgets) 
#library(shinycssloaders)
#library(rhandsontable)
#library(plotly)
#library(sf)
#library(tidyverse)
#library(shinyalert)
#library(xlsx)
#library(DT)
#library(stringi)
#library(leaflet.extras)
#library(leaflet.extras2)
#library(XML)
#library(RCurl)
#library(leafem)
#library(tidyr)
#library(RPostgreSQL)
#library(png)
#library(purrr)
#library(shinyBS)
#library(wesanderson)
#library(emayili)
#library(curl)
#library(pool)

# ---------------------
# TODO colors sudoang (probably remove but keep for the moment)
# ---------------------

bluesudo <- "#00B8CD"
bluesudolight <- "#67DBE6"
orangesudo <- "#DB6118"
orangesudolight <-"#EDA479"
navysudo <- "#164193"
navysudo_scale <- c("#6B8BC9","#4974C9","#164093","#28406E","#072560")
greensudo <- "#95C300"


# ---------------------
# R scripts
# ---------------------

source("appParts.R")
source("startupMessage.R")
source("functions/gt2m_map.R")
source("functions/gt2m_table.R")
source("functions/gt2mplotly.R")



js_code <- "
		shinyjs.browseURL = function(url) {
		window.open(url,'_blank');
		}
		"

gt4_envir <- new.env()


# ---------------------
# data 
# ---------------------


# These are scenario for migration flow (mf), using a calcareous river with constant flow, 
# one of intermediate size and a large river (where the eel migrate at high flow)
# the Q 10 ...99 are quantile flows
mf <- structure(list(loc = c("Elorn", "Elorn", "Elorn", "Elorn", "Elorn", 
						"Elorn", "Elorn", "Elorn", "Elorn", "Elorn", "Elorn", "Touques", 
						"Touques", "Touques", "Touques", "Touques", "Touques", "Touques", 
						"Touques", "Touques", "Touques", "Touques", "Vilaine", "Vilaine", 
						"Vilaine", "Vilaine", "Vilaine", "Vilaine", "Vilaine", "Vilaine", 
						"Vilaine", "Vilaine", "Vilaine"), Q = c(10, 20, 30, 40, 50, 60, 
						70, 80, 90, 95, 99, 10, 20, 30, 40, 50, 60, 70, 80, 90, 95, 99, 
						10, 20, 30, 40, 50, 60, 70, 80, 90, 95, 99), Percentage = c(0.00430443958139162, 
						0.00604734932716778, 0.0143397750535371, 0.0330837169441116, 
						0.0717291278873158, 0.13653549320256, 0.205510846281183, 0.221218818805633, 
						0.166668494927207, 0.0949111731920005, 0.045650764797893, 0.0472768512202986, 
						0.0599200062539462, 0.117970851980464, 0.187925740464757, 0.217588441154148, 
						0.175545840710954, 0.10482612534716, 0.0517480566922542, 0.0231500017781991, 
						0.00989813408458688, 0.00414995031323107, 0.00153382436453426, 
						0.00216936170739087, 0.00521279872676893, 0.0124084989066049, 
						0.0288863484835555, 0.0638951299985637, 0.126642305991572, 0.204086689576227, 
						0.239975744609087, 0.196546722127855, 0.118642575507842)), row.names = c(NA, 
				-33L), class = c("tbl_df", "tbl", "data.frame"))
			


# for spinners color to match global color
options(spinner.color="#92d050") # "#2eb9ce"

# icon por maps
mapIcon <- makeIcon("www/images/mapIcon.png", iconWidth = 24, iconHeight =32)

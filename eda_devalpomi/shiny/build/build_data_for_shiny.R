# Migration flow --------------------------------------
tmigration_flow <- readRDS("C:/workspace/EDAdata/report2.3/data/migration_flow_temp.Rds")
tmigration_flow <- tmigration_flow [tmigration_flow$loc%in%c("Vilaine","Elorn","Touques"),]
mf <- pivot_longer(tmigration_flow, cols=starts_with("q"),names_to="Q",names_prefix="q_1004_", values_to="Percentage")
mf$Q <- as.numeric(mf$Q)
dput(mf) # export to shiny
# test graph in shiny
ggplot(mf, aes(Q, Percentage, fill=loc)) +
    geom_line(aes(color = loc)) + geom_point(aes(color=loc)) +
    geom_col( alpha=0.5, data= subset(mf, loc=="Touques"))+
    theme_bw()

# GT6 basin shapefile --------------------------------------

library("sf")
library("maptools")
library("ggmap")
library("RPostgreSQL")
library("mapview")
library("rmapshaper")
con=dbConnect(PostgreSQL(),
    dbname="eda2.3",
    host="localhost",
    port=5432,
    user= userlocal,
    password= passwordlocal)
# zone for whole area
gt6_basin <- read_sf(con,query=paste("select * FROM dbeel_rivers.gt6_basin"))
gt6_basin <- gt6_basin[-c(5,6),]
# plot(st_voronoi(st_geometry(st_cast(gt6_basin, "POINT")))) marche pas
zonew <-ms_simplify(zonew,keep=0.01,keep_shapes=TRUE)

format(object.size(gt6_basin),units="MB") #7.6
gt6_basin <- st_transform(st_simplify(gt6_basin), 4326) 
gt6_basin <- ms_simplify(gt6_basin, keep=0.01,keep_shapes=TRUE) #7.6
plot(gt6_basin)
save(gt6_basin, file = file.path("C:/workspace/Shiny_results/GT2_data","gt6_basin.Rdata"))
#load(file = file.path("C:/workspace/Shiny_results/GT2_data","gt6_basin.Rdata"))
dbDisconnect(con)

# Calculations for different options and store them in a list ----------------------


#turb_rios@tablemortalitydam$prop_preserve <- rep(0.1, nrow(turb_rios@tablemortalitydam))


# this is for the migration scenario
con=dbConnect(PostgreSQL(),
    dbname="eda2.3",
    host="localhost",
    port=5432,
    user= userlocal,
    password= passwordlocal)
other_silver <- dbGetQuery(con, "SELECT rn.idsegment, rn.seaidsegment, pi.name as basin, nsilver, nsilver_pmax_tr, nsilver_wd 
        FROM dbeel_rivers.rne
        JOIN dbeel_rivers.rn ON rn.idsegment=rne.idsegment
        JOIN  eda_gerem.pilot_basins pi ON pi.seaidsegment=rn.seaidsegment;")
dbDisconnect(con)
#WHERE seaidsegment in ('PT56183','SP224290','SP128132','FR118671','SP109916','SP118297','PT31034');")
save(other_silver, file=str_c(ddatawd, "othersilver.Rdata"))

load(file=str_c(ddatawd, "othersilver.Rdata"))
load( file=str_c(ddatawd,"turb_rios.Rdata"))
tmigration_flow <- readRDS("C:/workspace/EDAdata/report2.3/data/migration_flow_temp.Rds")

con=dbConnect(PostgreSQL(),
    dbname="eda2.3",
    host="localhost",
    port=5432,
    user= userlocal,
    password= passwordlocal)
basins <- dbGetQuery(con, "SELECT * FROM eda_gerem.pilot_basins")
current_nsilver <- turb_rios@data$nsilver # saved before
# this is all dams in sudoe 

# basin.<-'Adour'
# this will create a list of all combinations





gt2list <- list()
first_run <- TRUE
# Currently I've only done Adour
for (basin. in "Adour"){
  seaidsegment. <- subset(basins, name==basin.)$seaidsegment
  gt2list[[basin.]] <- list()
  cat("basin :",basin.,"\n")
  gt2list[[basin.]][["seaidsegment"]] <- seaidsegment.
  if (basin. == 'Adour') {
    turb_rios@tablemortalitydam$prop_preserve <- rep(0.1, nrow(turb_rios@tablemortalitydam))
  } else {
    turb_rios@tablemortalitydam$prop_preserve <- rep(0, nrow(turb_rios@tablemortalitydam))
  }
  query <- glue_sql( "SELECT idsegment, geom FROM dbeel_rivers.rn_rna where seaidsegment={seaidsegment.}", .con=con)
  bv_layer <-  read_sf(con, query=query)
  bv_layer <- st_transform(bv_layer,4326)
  #saveRDS(bv_layer, file= file.path("C:/workspace/Shiny_results/GT2_data",str_c(basin.,".rds")))
  gt2list[[basin.]][["bv_layer"]] <- bv_layer
  for (repartition. in c("Current", "Transport","Pristine")){
    cat("...repartition :",repartition.,"\n")
    gt2list[[basin.]][[repartition.]] <- list()
    if (repartition. == "Current"){
      # do nothing			 
    } else if (repartition. == "Transport"){
      # This will replace "nsilver" column by transport "nsilver_pmax_tr" estimates
      # TODO recalculate mortalities in turb_rios, according to size structure change
      new_silver <- other_silver %>% filter(basin==basin.) %>% pull(nsilver_pmax_tr)
      indexns = match(other_silver$idsegment, turb_rios@data$idsegment)
      if (any(is.na(indexns))) stop("Missing values in new_silver")
      turb_rios@data$nsilver[indexns] <- new_silver			
    } else if (repartition. == "Pristine"){
      # This will replace "nsilver" column by pristine "nsilver_wd" estimates
      new_nilver <- other_silver %>% filter(basin==basin.) %>% pull(nsilver_wd)
      indexns = match(other_silver$idsegment, turb_rios@data$idsegment)
      if (any(is.na(indexns))) stop("Missing values in new_silver")
      turb_rios@data$nsilver[indexns] <- new_silver			
    } else {
      warning("Undefined value ")
    }
    
    for (migration. in c("Vilaine","Elorn","Touques")){	
      cat("......migration :",migration.,"\n")
      gt2list[[basin.]][[repartition.]][[migration.]] <- list()
      for (model_missing. in c(FALSE, TRUE)){
        cat("......model missing :",model_missing.,"\n")
        # this will test missing values for basins, using default...
        # TODO check how to collect default values for all basins
        gt2list[[basin.]][[repartition.]][[migration.]][[as.character(model_missing.)]] <- list()
        if (model_missing.==FALSE){
          default_mortality.=NULL
        } else {
          default_mortality. <- c(
              mortality_q_1004_10 = 0.12, 
              mortality_q_1004_20 = 0.13, 
              mortality_q_1004_30 = 0.13, 
              mortality_q_1004_40 = 0.13, 
              mortality_q_1004_50 = 0.12,
              mortality_q_1004_60 = 0.11,
              mortality_q_1004_70 = 0.10,
              mortality_q_1004_80 = 0.08,
              mortality_q_1004_90 = 0.06,
              mortality_q_1004_95 = 0.05,
              mortality_q_1004_99 = 0.04)
        }
        # Main calculation !!!
        turb_adour <- segment_mortality(
            object =turb_rios, 
            seaidsegment = seaidsegment.,
            migrationflow=tmigration_flow[tmigration_flow$loc==migration.,],
            default_mortality = default_mortality.)	
        load(file=str_c(ddatawd,"/list_sauv",seaidsegment,".Rdata")) # list_sauv
        # this dataset is created by segment_mortality
        if (first_run){
          first_run <- FALSE
          # here I add constant parts
          gt2list[["datadam"]] <- turb_adour@datadam
          gt2list[["tableflow"]] <- turb_adour@tableflow
          gt2list[["tableturbinedbeel"]] <- turb_adour@tableturbinedbeel
          gt2list[["tablehppdbeel"]] <- turb_adour@tablehppdbeel	
          query <- glue_sql ("SELECT op_id, the_geom FROM sudoang.view_dbeel_hpp ", .con= con)
          hpp_layer <- read_sf(con, query=query)
          hpp_layer <- st_transform(hpp_layer, 4326)
          gt2list[["hpp_layer"]] <- hpp_layer
          # TODO add datadam tableflow tableturbinedbeel tablehppdbeel default_mortality.
        } # end loop model_missing.
        # Here I add changing parts
        gt2list[[basin.]][[repartition.]][[migration.]][[as.character(model_missing.)]][["tablemortalityturbine"]] <-
            turb_adour@tablemortalityturbine	
        gt2list[[basin.]][[repartition.]][[migration.]][[as.character(model_missing.)]][["tablemortalitydam"]] <-
            turb_adour@tablemortalitydam
        gt2list[[basin.]][[repartition.]][[migration.]][[as.character(model_missing.)]][["default_mortality"]] <-
            default_mortality.
        gt2list[[basin.]][[repartition.]][[migration.]][[as.character(model_missing.)]][["data"]] <-
            turb_adour@data
        gt2list[[basin.]][[repartition.]][[migration.]][[as.character(model_missing.)]][["main_results"]] <-
            list_sauv
      } # end loop migration ---------
      
    } # end for model missing loop ---------
    
    turb_rios@data$nsilver <- 	current_nsilver
    
    
  } # end for repartition. loop ----------------
  
} # end for basin. loop ----------------
save(gt2list, file = str_c(ddatawd, "gt2list.Rdata"))
save(gt2list, file = file.path("C:/workspace/Shiny_results/GT2_data","gt2list.Rdata"))
dbDisconnect(con)
# constant
# datadam tableflow tableturbinedbeel tablehppdbeel 





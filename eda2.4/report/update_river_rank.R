---
  title: "build_rna_sweden"
format: html
editor: visual
author: "Torbjörn and Cédric"
---
  
  ## Build rna
  
  Try to use the class from EDA rivers

```{r init}
require("RPostgres", quietly = TRUE)
require("sqldf", quietly = TRUE)
library("sp", quietly = TRUE)
library("rgdal", quietly = TRUE)
library("sf", quietly = TRUE)
rivernetwork <- "RIOS"
source("../../S4/init.r")
```

# loading from the database

```{r load}
#|eval: TRUE
#|results: hide
# loading all emus    
rios_dist <- new('BaseEdaRiosRiversegments', 
                 baseODBC = "baseODBCrios", 
                 schema = "dbeel_rivers", 		
                 table = "rn", 
                 prkey = "idsegment",
                 zonegeo = 'Sweden')
system.time(rios_dist  <- loaddb(rios_dist))


```

## Find path and calculate distance to sea

```{r distance_to_the_sea}
#|eval: TRUE
#|results: hide
stopifnot(is.logical(rios_dist@data$issea))
if (any(is.na(rios_dist@data$path[rios_dist@data$issea]))) {
  stop("Some path at the sea are not set")
}  
system.time(rios_dist <- distance_sea(rios_dist)) # 2278
datarios <- rios_dist@data

con <- DBI::dbConnect(drv=RPostgres::Postgres(), 
                      dbname=  getOption("sqldf.RPostgreSQL.dbname"),
                      host=  getOption("sqldf.RPostgreSQL.host"),
                      user=  getOption("sqldf.RPostgreSQL.user"),
                      port=  getOption("sqldf.RPostgreSQL.port"),
                      password=  getOption("sqldf.RPostgreSQL.password"))
table <- DBI::Id(
  schema = "sweden",
  table="temp_rna_distance"
)
temp_rna_distance <- datarios[,c("idsegment","path","distanceseam")]
DBI::dbExecute(con, "DROP TABLE IF EXISTS sweden.temp_rna_distance")
DBI::dbWriteTable(con, name= table,  temp_rna_distance)
DBI::dbExecute(con, "UPDATE sweden.rn set path=temp_rna_distance.path::ltree FROM
sweden.temp_rna_distance WHERE temp_rna_distance.idsegment=rn.idsegment;") # this line updates rn-table with path
DBI::dbExecute(con, "UPDATE sweden.rna set distanceseam=temp_rna_distance.distanceseam FROM
sweden.temp_rna_distance WHERE temp_rna_distance.idsegment=rna.idsegment;")
DBI::dbExecute(con, "")

```

# Calculate stream order(Warning!!! this chunk takes time!)

```{r calculate_stream_order}
#|eval: TRUE
#|results: hide
rios_dist_temp<-stream_order(rios_dist,silent=TRUE)

datarios <- rios_dist_temp@data

con <- DBI::dbConnect(drv=RPostgres::Postgres(), 
                      dbname=  getOption("sqldf.RPostgreSQL.dbname"),
                      host=  getOption("sqldf.RPostgreSQL.host"),
                      user=  getOption("sqldf.RPostgreSQL.user"),
                      port=  getOption("sqldf.RPostgreSQL.port"),
                      password=  getOption("sqldf.RPostgreSQL.password"))
table <- DBI::Id(
  schema = "sweden",
  table="temp_stream_order"
)
temp_stream_order <- datarios[,c("idsegment","shreeve","strahler")]
DBI::dbExecute(con, "DROP TABLE IF EXISTS sweden.temp_stream_order")
DBI::dbWriteTable(con, name= table,  temp_stream_order)
DBI::dbExecute(con, "UPDATE sweden.rna set strahler=sweden.temp_stream_order.strahler, shreeve=sweden.temp_stream_order.shreeve FROM 
               sweden.temp_stream_order WHERE sweden.rna.idsegment=sweden.temp_stream_order.idsegment;")
DBI::dbExecute(con, "")


```